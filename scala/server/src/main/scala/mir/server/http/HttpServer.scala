package mir.server.http

import mir.protocol.{ClientCmd, SessionCmd}
import mir.server.{Account, LinkId}
import mir.server.auth.{RateLimiter, SessionTokens}
import mir.server.game.{GameServer, LinkEvent}
import mir.server.store.Accounts
import zio.*
import zio.http.*
import zio.json.*
import zio.stream.{ZPipeline, ZStream}

import java.nio.file.{Files, Path}
import java.util.concurrent.atomic.{AtomicBoolean, AtomicInteger, AtomicLong}

/**
 * HTTP 与 WebSocket：
 * - `POST api/login {account,password}` 设会话 cookie（失败 401，同一 IP 10 分钟失败 10 次后 429）；`GET api/me`；`POST api/logout`。
 * - `POST api/register {account,password}`：自助注册（完全开放，#1197），成功就已登录（设 cookie）；格式不对 400、重名 409，
 *   正文 `{error}` 是给玩家看的中文；同一 IP 1 小时试 10 次后 429。
 * - `GET ws`：登录了才升级；一帧一条 JSON（客户端发 ClientCmd，服务端发 ServerMsg）。解不开的指令回 Refused 并记日志
 *   「看不懂的指令」（多半是页面和服务端版本不一致；每账号每分钟最多记 5 条）。
 * - `POST api/client-error {message,stack?,char?,version?}`：登录了才收，玩家浏览器里的报错打进日志（见 `ClientError`）；
 *   成功 204，每账号每小时 30 条、每 IP 每小时 60 条（超了 429，不记），请求体超过 16KB 413。
 * - `api/board…`：留言板（#1280，见 `BoardApi`），看不用登录，发帖、回复、删除要登录。
 * - `GET api/rank`：排行榜（#1555，页面 rank.html），不用登录，只回 `RankBoard` 每 60 秒算好的那份（第一次算完前 503）；别的方法 405。
 * - `assets/…`：素材，登录后才能取（登录画面本身要用的几个文件除外，见 `LoginScreenAssets`）。`assets/version.json` 回服务端开服时算的
 *   各目录的素材版本和本构建的提交 `{"build":"…","dirs":{"data":"…","img/hum":"…"}}`（不缓存，build 见 `AssetVersion.json`）；其余素材地址带 `?v=` 且等于所在目录当前版本的长期缓存，
 *   否则每次拿 ETag 问（见 `AssetVersion`，#1391、#1420）。
 *   其余路径是客户端页面（WEB_DIR），不用登录；首页里的脚本地址带上本构建的提交（见 `IndexPage`，#1486）。
 * - 都带 ETag（304），文本类大于 1KB 的 gzip。WebSocket 能协商 permessage-deflate 压缩（见 `WsCompression`）。
 */
final class HttpServer(
    accounts: Accounts,
    tokens: SessionTokens,
    game: GameServer,
    board: BoardApi,
    rank: mir.server.rank.RankBoard,
    assetsDir: Path,
    assetVersion: AssetVersion,
    webDir: Path,
    pingEveryMs: Long
):
  private val loginLimiter    = RateLimiter.login()
  private val registerLimiter = RateLimiter.register()
  private val reportByAccount = RateLimiter.clientErrorsPerAccount()
  private val reportByIp      = RateLimiter.clientErrorsPerIp()
  private val badCmdLimiter   = RateLimiter.badCommands()
  private val linkIds = AtomicLong(0)
  /** 还开着的 WebSocket 连接数（停服时等它们把关闭帧发完，#1290） */
  private val openSockets = AtomicInteger(0)

  /** 停服用：等全部 WebSocket 连接关完（游戏已经叫它们带「重启」关闭码断开），最多等 within。 */
  def drained(within: Duration): UIO[Unit] =
    ZIO.succeed(openSockets.get).repeat(Schedule.spaced(20.millis) && Schedule.recurWhile(_ > 0)).unit.timeout(within).unit

  val routes: Routes[Any, Nothing] =
    Routes(Method.ANY / trailing -> handler((_: zio.http.Path, req: Request) => dispatch(req)))

  private def dispatch(req: Request): UIO[Response] =
    val p = req.path.encode
    val m = req.method
    val result: Task[Response] = (m, p) match
      case (Method.POST, "/api/login")    => login(req)
      case (Method.POST, "/api/register") => register(req)
      case (Method.POST, "/api/client-error") =>
        account(req).flatMap(_.fold(ZIO.succeed(unauthorized))(clientError(req, _)))
      case (Method.POST, "/api/logout") => ZIO.succeed(json(Status.Ok, """{"ok":true}""").addHeader("set-cookie", s"${SessionTokens.Cookie}=; HttpOnly; SameSite=Lax; Path=/; Max-Age=0"))
      case (Method.GET, "/healthz")     => ZIO.succeed(json(Status.Ok, """{"ok":true}"""))
      case (Method.GET, "/api/me") =>
        account(req).map(_.fold(unauthorized)(a => json(Status.Ok, Map("account" -> a.name).toJson)))
      case (Method.GET, "/ws") => account(req).flatMap(_.fold(ZIO.succeed(unauthorized))(webSocket(_, clientIp(req))))
      case (Method.GET, "/api/rank") => ZIO.succeed(rankReply)
      case _ if p == "/api/board" || p.startsWith("/api/board/") =>
        account(req).flatMap(board.route(req, req.path.segments.drop(2).toList, _))
      case (Method.GET | Method.HEAD, _) if p == "/assets" || p.startsWith("/assets/") =>
        val rel = req.path.segments.drop(1)
        if session(req).isEmpty && !LoginScreenAssets.allows(rel) then ZIO.succeed(unauthorized)
        else if rel == Chunk("version.json") then ZIO.succeed(json(Status.Ok, assetVersion.json(mir.core.Build.commit)))
        else
          val cache = if req.queryParam("v").exists(assetVersion.of(rel).contains) then AssetVersion.Immutable else AssetVersion.Revalidate
          StaticFiles.serve(req, assetsDir, rel, cache)
      case (Method.GET | Method.HEAD, _) =>
        val rel = if req.path.segments.isEmpty then Chunk("index.html") else req.path.segments
        if rel == Chunk(IndexPage.File) then IndexPage.serve(req, webDir, mir.core.Build.commit)
        else StaticFiles.serve(req, webDir, rel, "private, no-cache")
      case _ => ZIO.succeed(json(Status.MethodNotAllowed, """{"error":"method"}"""))
    result.catchAllCause { c =>
      ZIO.logErrorCause(s"$m $p 出错", c).as(json(Status.InternalServerError, """{"error":"internal"}"""))
    }

  // ---------------- 登录 ----------------

  /** 登录和注册的请求体 */
  private final case class Credentials(account: String, password: String)
  private given JsonDecoder[Credentials] = DeriveJsonDecoder.gen

  private def login(req: Request): Task[Response] =
    limited(req, loginLimiter) { (ip, now, c) =>
      ZIO.attemptBlocking(accounts.authenticate(c.account, c.password)).map {
        case None =>
          loginLimiter.hit(ip, now)
          json(Status.Unauthorized, """{"error":"bad account or password"}""")
        case Some(acc) => signedIn(req, acc, now)
      }
    }

  /** 注册：每次尝试都记一次限频（不管成不成），成功直接登录。 */
  private def register(req: Request): Task[Response] =
    limited(req, registerLimiter) { (ip, now, c) =>
      registerLimiter.hit(ip, now)
      ZIO.attemptBlocking(accounts.add(c.account.trim, c.password)).flatMap {
        case Right(acc) => ZIO.logInfo(s"注册账号 ${acc.name}（$ip）").as(signedIn(req, acc, now))
        case Left(r) =>
          val status = r match
            case Accounts.Rejected.Taken(_)                                => Status.Conflict
            case Accounts.Rejected.BadName | Accounts.Rejected.BadPassword => Status.BadRequest
          ZIO.succeed(json(status, Map("error" -> r.message).toJson))
      }
    }

  /** 先看这个 IP 有没有被限频、请求体对不对，再办事。 */
  private def limited(req: Request, limiter: RateLimiter)(f: (String, Long, Credentials) => Task[Response]): Task[Response] =
    val ip  = clientIp(req)
    val now = java.lang.System.currentTimeMillis()
    if limiter.blocked(ip, now) then ZIO.succeed(json(Status.TooManyRequests, """{"error":"too many attempts"}"""))
    else
      req.body.asString.flatMap { body =>
        body.fromJson[Credentials] match
          case Left(_)  => ZIO.succeed(json(Status.BadRequest, """{"error":"bad request"}"""))
          case Right(c) => f(ip, now, c)
      }

  /** 登录成功：发会话 cookie。 */
  private def signedIn(req: Request, acc: Account, now: Long): Response =
    val secure = if req.rawHeader("x-forwarded-proto").contains("https") then "; Secure" else ""
    val cookie = s"${SessionTokens.Cookie}=${tokens.issue(acc.id, now)}; HttpOnly; SameSite=Lax; Path=/; Max-Age=${SessionTokens.Days * 86400}$secure"
    json(Status.Ok, Map("account" -> acc.name).toJson).addHeader("set-cookie", cookie)

  private def session(req: Request) =
    req.cookie(SessionTokens.Cookie).flatMap(c => tokens.verify(c.content, java.lang.System.currentTimeMillis()))

  /** 登录了且账号还在。 */
  private def account(req: Request): Task[Option[Account]] =
    session(req).fold(ZIO.none)(id => ZIO.attemptBlocking(accounts.get(id)))

  private def clientIp(req: Request): String =
    req.rawHeader("x-forwarded-for").map(_.split(',').head.trim)
      .orElse(req.remoteAddress.map(_.getHostAddress))
      .getOrElse("")

  // ---------------- 排行榜 ----------------

  /** 只回缓存里现成的字：不看参数、不看 cookie、不碰库；浏览器和代理可缓存 30 秒 */
  private def rankReply: Response = rank.current match
    case Some(body) =>
      Response(status = Status.Ok, body = Body.fromString(body))
        .addHeader("content-type", "application/json; charset=utf-8")
        .addHeader("cache-control", "public, max-age=30")
        .addHeader("x-content-type-options", "nosniff")
    case None       => json(Status.ServiceUnavailable, Map("error" -> "正在统计，稍等再刷").toJson)

  // ---------------- 客户端报错 ----------------

  private def clientError(req: Request, acc: Account): Task[Response] =
    val ip   = clientIp(req)
    val key  = acc.id.value.toString
    val now  = java.lang.System.currentTimeMillis()
    val tooBig = req.rawHeader("content-length").flatMap(_.toLongOption).exists(_ > ClientError.MaxBody)
    if tooBig then ZIO.succeed(json(Status.RequestEntityTooLarge, """{"error":"too large"}"""))
    else if reportByAccount.blocked(key, now) || reportByIp.blocked(ip, now) then
      ZIO.succeed(json(Status.TooManyRequests, """{"error":"too many reports"}"""))
    else
      req.body.asString.map { body =>
        if body.length > ClientError.MaxBody then json(Status.RequestEntityTooLarge, """{"error":"too large"}""")
        else
          body.fromJson[ClientError] match
            case Left(_) => json(Status.BadRequest, """{"error":"bad request"}""")
            case Right(e) =>
              reportByAccount.hit(key, now)
              reportByIp.hit(ip, now)
              java.lang.System.err.println(ClientError.render(e, acc.name, req.rawHeader("user-agent").getOrElse("")))
              Response(status = Status.NoContent)
      }

  // ---------------- WebSocket ----------------

  private def webSocket(acc: Account, remote: String): UIO[Response] =
    val link   = WsLink(LinkId(linkIds.incrementAndGet()), acc, remote)
    val closed = AtomicBoolean(false)
    def close  = ZIO.succeed(if closed.compareAndSet(false, true) then game.post(LinkEvent.Closed(link)))
    Handler.webSocket { channel =>
      ZIO.scoped {
        for
          _ <- ZIO.acquireRelease(ZIO.succeed(openSockets.incrementAndGet()))(_ => ZIO.succeed(openSockets.decrementAndGet()))
          _ <- link.pump(channel).ignore.forkScoped
          // 协议层 ping（#1238）：浏览器自动回 pong，后台标签页也照回；pong 交给游戏线程刷新「最后听到」的时刻
          _ <- ZIO.succeed(link.ping()).repeat(Schedule.spaced(pingEveryMs.millis)).delay(pingEveryMs.millis).forkScoped
          _ <- channel.receiveAll {
                 case ChannelEvent.UserEventTriggered(ChannelEvent.UserEvent.HandshakeComplete) =>
                   ZIO.succeed(game.post(LinkEvent.Opened(link)))
                 case ChannelEvent.Read(WebSocketFrame.Text(text)) =>
                   text.fromJson[ClientCmd] match
                     case Right(cmd) => ZIO.succeed(game.post(LinkEvent.Received(link, cmd)))
                     case Left(e)    => ZIO.succeed(badCommand(link, e, text))
                 case ChannelEvent.Read(WebSocketFrame.Pong) =>
                   ZIO.succeed(game.post(LinkEvent.Alive(link)))
                 case ChannelEvent.Unregistered => close
                 case _                         => ZIO.unit
               }.ensuring(close)
        yield ()
      }
    }.withConfig(WsCompression.socketConfig.forwardPongFrames(true)).toResponse

  /** 解不开的指令：回给客户端，并记日志（限频，版本不一致时客户端每走一步都会来一条）。 */
  private def badCommand(link: WsLink, error: String, text: String): Unit =
    val now = java.lang.System.currentTimeMillis()
    val key = link.account.id.value.toString
    if badCmdLimiter.take(key, now) then
      java.lang.System.err.println(
        s"看不懂的指令 账号 ${link.account.name}：${ClientError.oneLine(error, 200)} ｜ ${ClientError.oneLine(text, 200)}"
      )
    link.send(mir.protocol.ServerMsg.Refused(s"看不懂的指令：$error"))

  // ---------------- 小工具 ----------------

  private def json(status: Status, body: String): Response = JsonReply(status, body)

  private def unauthorized = JsonReply.unauthorized

/**
 * 不登录也给的素材：原版登录画面要用的图和声音（#1197）——
 * 素材版本号、ChrSel 图库第 0 块（石门背景 22、开门 23-32）、prguse 第 0 块（登录框 60、按钮 53/61/62/64）、开门声 100。
 * 图集是整块下载的（SpriteStore），所以放开的是这两块的全部页。
 */
object LoginScreenAssets:
  private val Blocks = Set("chrsel", "prguse")
  private val Page   = "0_[0-9]+\\.png".r

  def allows(rel: Chunk[String]): Boolean = rel.toList match
    case List("version.json")                           => true
    case List("sound", "100.m4a")                       => true
    case List("img", lib, file) if Blocks.contains(lib) => file == "0.json" || Page.matches(file)
    case _                                              => false

/**
 * 游戏首页（#1486）：把 index.html 里的脚本地址 `js/main.js` 换成 `js/main.js?v=<本构建提交>`。换版后脚本地址就变，
 * 不守 no-cache 的内置浏览器（微信电脑版）也拿不到旧脚本；页面自己为新版刷新时又给网址加了每次不同的参数（客户端 Main.reload），
 * 首页本身也是新取的。首页仍是 private, no-cache，ETag 带上提交（换版即变）。
 */
object IndexPage:
  val File = "index.html"
  private val Script = "src=\"js/main.js\""

  def render(html: String, commit: String): String = html.replace(Script, s"src=\"js/main.js?v=$commit\"")

  def serve(req: Request, webDir: Path, commit: String): Task[Response] =
    val file = webDir.resolve(File)
    ZIO.attemptBlocking(Option.when(Files.isRegularFile(file))((Files.readString(file), Files.getLastModifiedTime(file).toMillis))).map {
      case None => StaticFiles.notFound
      case Some((html, mtime)) =>
        val etag = s"\"$commit-${java.lang.Long.toString(mtime, 36)}\""
        val base = Response(status = Status.Ok)
          .addHeader("content-type", "text/html; charset=utf-8")
          .addHeader("etag", etag)
          .addHeader("cache-control", "private, no-cache")
          .addHeader("x-content-type-options", "nosniff")
        if req.rawHeader("if-none-match").contains(etag) then base.status(Status.NotModified)
        else
          val bytes = render(html, commit).getBytes(java.nio.charset.StandardCharsets.UTF_8)
          val r     = base.addHeader("content-length", bytes.length.toString)
          if req.method == Method.HEAD then r else r.copy(body = Body.fromArray(bytes))
    }

/** 静态文件：ETag、304、gzip、缓存头。 */
object StaticFiles:
  private val types = Map(
    "html" -> "text/html; charset=utf-8", "css" -> "text/css; charset=utf-8", "js" -> "text/javascript; charset=utf-8",
    "map" -> "application/json", "json" -> "application/json", "png" -> "image/png", "jpg" -> "image/jpeg",
    "webp" -> "image/webp", "bin" -> "application/octet-stream", "wav" -> "audio/wav", "m4a" -> "audio/mp4",
    "mp3" -> "audio/mpeg", "ico" -> "image/x-icon", "webmanifest" -> "application/manifest+json", "wasm" -> "application/wasm"
  )
  private val compressible = Set("html", "css", "js", "map", "json", "bin", "webmanifest")

  /** contentType 不给就按扩展名定。 */
  def serve(req: Request, root: Path, segments: Chunk[String], cache: String, contentType: Option[String] = None): Task[Response] =
    val safe = segments.nonEmpty && segments.forall(s => s.nonEmpty && s != "." && s != ".." && !s.contains('/') && !s.contains('\\'))
    if !safe then ZIO.succeed(notFound)
    else
      val file = segments.foldLeft(root)(_.resolve(_))
      ZIO.attemptBlocking(Option.when(Files.isRegularFile(file))((Files.size(file), Files.getLastModifiedTime(file).toMillis))).map {
        case None => notFound
        case Some((size, mtime)) =>
          val ext  = file.getFileName.toString.split('.').lastOption.getOrElse("").toLowerCase
          val etag = s"\"${java.lang.Long.toString(size, 36)}-${java.lang.Long.toString(mtime, 36)}\""
          val base = Response(status = Status.Ok)
            .addHeader("content-type", contentType.getOrElse(types.getOrElse(ext, "application/octet-stream")))
            .addHeader("etag", etag)
            .addHeader("cache-control", cache)
            .addHeader("x-content-type-options", "nosniff")
          if req.rawHeader("if-none-match").contains(etag) then base.status(Status.NotModified)
          else
            val gzip = compressible(ext) && size > 1024 && req.rawHeader("accept-encoding").exists(_.contains("gzip"))
            val head = req.method == Method.HEAD
            if gzip then
              val r = base.addHeader("content-encoding", "gzip").addHeader("vary", "accept-encoding")
              if head then r else r.copy(body = Body.fromStreamChunked(ZStream.fromPath(file).via(ZPipeline.gzip())))
            else
              val r = base.addHeader("content-length", size.toString)
              if head then r else r.copy(body = Body.fromStreamChunked(ZStream.fromPath(file)))
      }

  val notFound =
    Response(status = Status.NotFound, body = Body.fromString("""{"error":"not found"}""")).addHeader("content-type", "application/json")
