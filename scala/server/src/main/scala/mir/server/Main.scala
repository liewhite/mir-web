package mir.server

import mir.core.Millis
import mir.data.Catalog
import mir.server.admin.{AdminCmd, AdminReply, AdminSocket}
import mir.server.auth.SessionTokens
import mir.server.game.{GameServer, Maps}
import mir.server.http.{AssetVersion, BoardApi, HttpServer, WsCompression}
import mir.server.store.*
import mir.server.tools.{Migration, Smoke, TestSeed}
import zio.{durationInt, Exit, Runtime, Scope, Unsafe, ZEnvironment, ZIO, ZLayer}
import zio.http.Server

import java.nio.file.{Files, Paths}

/** 一个打开的数据库和上面的账号、角色、物品编号。 */
final class Store(val db: Db):
  val accounts = Accounts(db)
  val chars    = Characters(db)
  val uids     = UidBlocks(db, chars)
  val board    = BoardStore(db)
  val frozen   = Snapshots(db)
  val guilds   = GuildStore(db)
  val bounties = BountyStore(db)
  val exchange = ExchangeStore(db)

object Store:
  def open(cfg: ServerConfig): ZIO[Scope, Throwable, Store] =
    ZIO.acquireRelease(ZIO.attemptBlocking(Store(Db.open(cfg.dbFile))))(s => ZIO.succeed(s.db.close()))

/**
 * 起服务：游戏线程 + HTTP。返回实际监听的端口（PORT=0 时随机，测试用）。
 * 离开 Scope（停服）的顺序（#1290）：先停游戏（在线角色存档、存停服快照，再叫每个连接带「重启」关闭码断开），
 * 等连接关完（最多 1 秒），再停 HTTP，最后关库。先停 HTTP 的话连接先断、人先按掉线下线，快照里就没有他们身上的限时状态。
 */
object Boot:
  /** Netty 停机不等默认的 2 秒「安静期」：连接都已经关了，多等只会拉长重启时间（#1290） */
  private val netty = zio.http.netty.NettyConfig.defaultWithFastShutdown
  /**
   * 停 HTTP 时等还没回完的请求最多多久（zio-http 默认 10 秒）。到这一步游戏已停、快照已存，剩下的只是素材下载这类请求，
   * 断了客户端会自己重下；机器卡的时候（#1359）它们回得慢，等满 10 秒会让停服拖过 systemd 的 30 秒被强杀。
   */
  private val GracefulHttpStop = 3.seconds

  /** 停服各段用时：t0 是开始停游戏的时刻（没开始停就是开服半途失败在收尾，不打） */
  private def stopLog(t0: java.util.concurrent.atomic.AtomicLong, what: String): ZIO[Any, Nothing, Unit] =
    ZIO.succeed(Option(t0.get).filter(_ != 0L).foreach { s =>
      java.lang.System.err.println(s"停服：$what（从开始停服算 ${(java.lang.System.nanoTime() - s) / 1_000_000} 毫秒）")
    })

  def start(cfg: ServerConfig): ZIO[Scope, Throwable, Int] =
    for
      _       <- ServeLock.acquire(cfg.dataDir) // 先于开库：已有服务端在跑就到此为止（#1292）
      // 素材版本要扫一遍素材目录（约 1 秒），和开库、开游戏同时做，不拉长重启时间（#1391）
      assetVer <- ZIO.attemptBlocking(AssetVersion.of(cfg.assetsDir)).timed.forkScoped
      tokens  <- ZIO.attempt(SessionTokens(cfg.sessionSecret))
      json    <- ZIO.attemptBlocking(Files.readString(cfg.gameJson))
      catalog <- ZIO.fromEither(Catalog.decode(json)).mapError(e => Exception(s"${cfg.gameJson} 解码失败：$e"))
      _       <- ZIO.attemptBlocking(mir.server.game.TableFiles.startup(cfg.tablesDir, catalog)).flatMap(_.fold(ZIO.logWarning(_), ZIO.logInfo(_)))
      store   <- Store.open(cfg)
      // 一次性数据迁移（#1859）：要用装上的数值表，所以在装表之后、开游戏之前；出错就开服失败（试启动先拦下）
      _       <- ZIO.attemptBlocking(DataMigrations.runPending(store.db)).flatMap(lines => ZIO.foreachDiscard(lines)(ZIO.logInfo(_)))
      // 停服各段用时（#1359：查停服为什么拖到被强杀）；收尾倒着执行，这一条在网络停完、关库之前跑
      stopT0   = java.util.concurrent.atomic.AtomicLong(0L)
      _       <- ZIO.addFinalizer(stopLog(stopT0, "网络已停，关库"))
      clock    = () => Millis(java.lang.System.currentTimeMillis())
      social   = mir.social.Social(store.guilds, store.guilds.all())
      rooms    = mir.world.TrialRooms(mir.rules.TrialRules.rooms(catalog.data))
      bounty   = mir.social.BountyBoard(store.chars.levelOf, store.bounties, store.bounties.load())
      exchange = mir.social.ExchangeBoard(store.exchange, store.exchange.all(), store.exchange.maxId())
      maps     = Maps(catalog, cfg.assetsDir, store.uids, clock, social, rooms, social, bounty, exchange)
      game     = GameServer(catalog, maps, store.chars, store.uids, Some(Backups(store.db, cfg.backupDir)), clock,
                   idleTimeoutMs = cfg.liveness.idleTimeoutMs, social = social, bounty = bounty, exchange = exchange,
                   freezer = store.frozen,
                   release = mir.protocol.Release.of(json))
      stopGame <- ZIO.acquireRelease(ZIO.succeed(GameServer.run(game)))(stop => ZIO.attemptBlocking(stop()).orDie)
      _       <- AdminSocket.serve(cfg.adminSocket, game.adminAndWait)
      boardApi = BoardApi(store.board, store.chars, cfg.boardAdmins, cfg.boardQr)
      (took, version) <- assetVer.join
      _       <- ZIO.logInfo(s"素材版本 ${version.dirs.size} 个目录，游戏数据 ${version.dirs.getOrElse("data", "-")}（算了 ${took.toMillis} 毫秒）")
      http     = HttpServer(store.accounts, tokens, game, boardApi, cfg.assetsDir, version, cfg.webDir, cfg.liveness.pingEveryMs)
      httpCfg  = Server.Config.default.binding(cfg.host, cfg.port).gracefulShutdownTimeout(GracefulHttpStop)
      env     <- ((ZLayer.succeed(httpCfg) ++ ZLayer.succeed(netty)) >>> WsCompression.server).build
      server   = env.get[Server]
      // 环境里只有 Scope 时 zio 2.1.27 的 ZEnvironment.prune 会误报缺 Any（测试里环境不空所以不出错），给它空环境
      _       <- server.install(http.routes).provideEnvironment(ZEnvironment.empty)
      // 收尾是倒着执行的：这一条在 HTTP 停之前跑。停游戏的函数只停一次，上面那条到时什么也不做
      _       <- ZIO.addFinalizer(
                   ZIO.succeed(stopT0.set(java.lang.System.nanoTime())) *> ZIO.attemptBlocking(stopGame()).orDie *>
                     stopLog(stopT0, "游戏已停、快照已存，等连接断开") *> http.drained(1.second) *>
                     stopLog(stopT0, "连接已断，停 HTTP"))
      port    <- server.port
      _       <- ZIO.logInfo(s"mir176 listening on ${cfg.host}:$port, assets=${cfg.assetsDir}, web=${cfg.webDir}, data=${cfg.dataDir}")
    yield port

/**
 * 入口：
 *   serve                              起服务（必须明说：误敲不带参数的命令不该在线上再起一个，#1292）
 *   account add <账号>                 开号，密码从标准输入读一行
 *   account passwd <账号>              改密码，同上
 *   account list                       列出账号和角色数
 *   migrate <账号> <save.json> [角色名]  把旧单机版存档导成这个账号下的一个角色
 *   announce [内容]                    给正在跑的服务发全服公告（#1243）；不给内容就读标准输入
 *   bosses                             问正在跑的服务各 boss 现在活着还是几点刷（#1277）
 *   tables <目录>                     让正在跑的服务不重启换上目录里的数值表（#1452，整份校验过才换；用 deploy/jvm/tables.sh）
 *   check                              打开 DATA_DIR 的库（会升级表结构），检查全部角色存档都解得开（#1288，部署试启动对副本库用）
 *   smoke <网址>                       冒烟检查：注册一次性账号、建角色、进图（#1288，只对试启动的副本跑，见 tools.Smoke）
 *   seed <说明.json>                  测试服造号：建（重建）测试账号和角色（#1706，要 MIR_STAGING=1，见 tools.TestSeed）
 *   migrations                         列出这一版认得的一次性数据迁移名（一行一个；deploy.sh 记进版本目录，回滚时查旧版认不认库里跑过的，#1873）
 */
object Main:
  def main(args: Array[String]): Unit =
    val code = run(args.toList, ServerConfig.fromEnv(), () => readPassword())
    if code != 0 then sys.exit(code)

  /** 执行一条命令，返回退出码。readPw：读一行密码（测试里换掉）；readAll：读完标准输入（公告内容）。 */
  def run(
      args: List[String],
      cfg: ServerConfig,
      readPw: () => Option[String],
      readAll: () => String = () => String(java.lang.System.in.readAllBytes(), java.nio.charset.StandardCharsets.UTF_8)
  ): Int = args match
    case List("serve")       => serve(cfg)
    case "account" :: rest   => withStore(cfg)(account(_, rest, readPw))
    case List("migrate", acc, file)       => withStore(cfg)(migrate(_, acc, file, None))
    case List("migrate", acc, file, name) => withStore(cfg)(migrate(_, acc, file, Some(name)))
    case "announce" :: words =>
      val text = if words.isEmpty then readAll() else words.mkString(" ")
      report(AdminCmd.announce(text).flatMap(admin(cfg, _)))
    case List("bosses") => report(admin(cfg, AdminCmd.Bosses()))
    case List("tables", dir) =>
      val path = java.nio.file.Paths.get(dir).toAbsolutePath.normalize
      report(mir.server.game.TableFiles.read(path).left.map(_.mkString("\n")).flatMap(fs => admin(cfg, AdminCmd.ReloadTables(path.toString, fs))))
    case List("check")  => withStore(cfg)(_.chars.checkAll().map(n => s"$n 个角色存档都解得开").left.map(bad => s"${bad.size} 个角色存档解不开：\n${bad.mkString("\n")}"))
    case List("smoke", url) => report(Smoke.run(url))
    case List("seed", file) => seed(cfg, file)
    case List("migrations") =>
      DataMigrations.all.foreach(m => println(m.name))
      0
    case _ =>
      java.lang.System.err.println("用法：serve | account add|passwd <账号> | account list | migrate <账号> <save.json> [角色名] | announce [内容] | bosses | tables <目录> | check | smoke <网址> | seed <说明.json> | migrations")
      2

  /** 发给正在跑的服务一条管理指令。 */
  private def admin(cfg: ServerConfig, cmd: AdminCmd): Either[String, String] =
    AdminSocket.request(cfg.adminSocket, cmd).flatMap {
      case AdminReply.Done(out)   => Right(out)
      case AdminReply.Failed(why) => Left(why)
    }

  /** 一直跑到进程收到 SIGTERM（systemctl stop）：钩子里中断服务，走完 Scope 的收尾（在线角色存档、关库）再退出。 */
  private def serve(cfg: ServerConfig): Int =
    Unsafe.unsafe { implicit u =>
      val fiber = Runtime.default.unsafe.fork(ZIO.scoped(Boot.start(cfg) *> ZIO.never))
      java.lang.Runtime.getRuntime.addShutdownHook(Thread(() => Runtime.default.unsafe.run(fiber.interrupt): Unit))
      Runtime.default.unsafe.run(fiber.join) match
        case Exit.Failure(c) if !c.isInterruptedOnly =>
          java.lang.System.err.println(c.failureOption.collect { case h: ServeLock.Held => h.getMessage }.getOrElse(c.prettyPrint))
          1
        case _ => 0
    }

  /** 测试服造号：要游戏数据和数值表（查物品、技能、地图），和开服一样装上 TABLES_DIR 的表。 */
  private def seed(cfg: ServerConfig, file: String): Int =
    val loaded = for
      spec    <- scala.util.Try(Files.readString(Paths.get(file))).toEither.left.map(e => s"读不了 $file：${e.getMessage}")
      json    <- scala.util.Try(Files.readString(cfg.gameJson)).toEither.left.map(e => s"读不了 ${cfg.gameJson}：${e.getMessage}")
      catalog <- Catalog.decode(json).left.map(e => s"${cfg.gameJson} 解码失败：$e")
      _       <- mir.server.game.TableFiles.startup(cfg.tablesDir, catalog)
    yield (spec, catalog)
    // 造号前先跑完开服才跑的数据迁移（#1859）：测试服是先造号再开服，不然开服时会把按新规则造的号再迁一遍
    loaded.fold(e => report(Left(e)), (spec, catalog) => withStore(cfg) { store =>
      DataMigrations.runPending(store.db).foreach(println)
      TestSeed.run(store, catalog, spec, sys.env)
    })

  private def withStore(cfg: ServerConfig)(f: Store => Either[String, String]): Int =
    val store = Store(Db.open(cfg.dbFile))
    try report(f(store))
    finally store.db.close()

  /** 成功打印到标准输出、退出码 0；失败打印到标准错误、退出码 1。 */
  private def report(result: Either[String, String]): Int = result match
    case Right(out) =>
      println(out)
      0
    case Left(err) =>
      java.lang.System.err.println(err)
      1

  /** 终端里不回显；管道里读标准输入一行。 */
  private def readPassword(): Option[String] =
    Option(java.lang.System.console()).map(c => String(c.readPassword("密码："))).orElse(Option(scala.io.StdIn.readLine()))

  private def account(store: Store, args: List[String], readPw: () => Option[String]): Either[String, String] =
    def pw = readPw().map(_.trim).filter(_.nonEmpty).toRight("没有读到密码（从标准输入给一行）")
    args match
      case List("add", name)    => pw.flatMap(store.accounts.add(name, _).left.map(_.message)).map(a => s"已开号 ${a.name}")
      case List("passwd", name) => pw.flatMap(store.accounts.setPassword(name, _)).map(a => s"已改密码 ${a.name}")
      case List("list") => Right(store.accounts.list().map((a, n) => s"${a.name}\t$n 个角色").mkString("\n"))
      case _            => Left("用法：account add|passwd <账号> | account list")

  private def migrate(store: Store, accountName: String, file: String, name: Option[String]): Either[String, String] =
    for
      acc  <- store.accounts.find(accountName).toRight(s"没有账号 $accountName")
      json <- scala.util.Try(Files.readString(Paths.get(file))).toEither.left.map(e => s"读不了 $file：${e.getMessage}")
      data <- Migration.fromTsSave(json, store.uids, name)
      sc   <- store.chars.create(acc.id, data)
    yield s"已导入角色「${sc.data.name}」（${sc.data.job.label} ${sc.data.level} 级）到账号 ${acc.name}"
