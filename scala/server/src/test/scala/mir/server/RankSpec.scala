package mir.server

import mir.core.*
import mir.data.Catalog
import mir.model.*
import mir.server.rank.Ranking
import mir.server.rank.Ranking.Standing
import mir.server.store.{BossKill, BossKills, BossTally, Db}
import mir.world.{CharacterData, Chronicle}
import zio.*
import zio.json.*
import zio.json.ast.Json
import zio.test.*

import java.nio.file.{Files, Paths}

/** 排行榜（#1555）：怎么排、boss 榜只数真 boss 和库里的角色、归属记录；接口不登录能看、只给允许的字段、只读。 */
object RankSpec extends ZIOSpecDefault:
  private val assets = Paths.get(sys.props.getOrElse("mir.assets", "../public/assets"))
  private lazy val catalog =
    Catalog.decode(Files.readString(assets.resolve("data/game.json"))).fold(e => throw AssertionError(e), identity)

  private val boss    = MonsterName("祖玛教主")
  private val notBoss = MonsterName("虎卫")

  private def st(name: String, job: Job, level: Int, exp: Long = 0, gold: Long = 0, pk: Int = 0, sex: Sex = Sex.Male) =
    Standing(name, job, sex, level, exp, gold, pk)

  /** JSON 里出现过的全部键名（含嵌套） */
  private def keys(j: Json): Set[String] = j match
    case Json.Obj(fs) => fs.map(_._1).toSet ++ fs.flatMap((_, v) => keys(v))
    case Json.Arr(xs) => xs.flatMap(keys).toSet
    case _            => Set.empty

  def spec = suite("排行榜")(
    test("等级榜同级按经验排、分职业；财富、PK 榜只列有的；等级段 10 级一段") {
      val all = List(
        st("甲", Job.Warrior, 40, exp = 10, gold = 500), st("乙", Job.Warrior, 40, exp = 99, gold = 9_000_000),
        st("丙", Job.Wizard, 52, pk = 250, sex = Sex.Female), st("丁", Job.Taoist, 3, pk = 120), st("戊", Job.Taoist, 12)
      )
      val b = Ranking.compute(all, Nil, _ => true, online = 2, now = 123L)
      assertTrue(
        b.level.map(_.name) == List("丙", "乙", "甲", "戊", "丁"),
        b.warrior.map(_.name) == List("乙", "甲"), b.wizard.map(_.name) == List("丙"), b.taoist.map(_.name) == List("戊", "丁"),
        b.level.head.sex == "女", b.level.head.job == "法师",
        b.gold.map(r => (r.name, r.value)) == List("乙" -> 9_000_000L, "甲" -> 500L),
        b.pk.map(r => (r.name, r.value, r.mark)) == List(("丙", 250L, "红名"), ("丁", 120L, "黄名")),
        b.overview.online == 2, b.overview.total == 5,
        (b.overview.warriors, b.overview.wizards, b.overview.taoists) == (2, 1, 2),
        b.overview.bands.map(x => (x.from, x.to, x.count)) == List((1, 9, 1), (10, 19, 1), (20, 29, 0), (30, 39, 0), (40, 49, 2), (50, 59, 1)),
        b.updatedAt == 123L
      )
    },
    test("榜长：总榜 50、职业 20、别的 20") {
      val all = (1 to 80).toList.map(i => st(s"人$i", Job.Warrior, i, gold = i.toLong, pk = i))
      val b   = Ranking.compute(all, Nil, _ => true, 0, 0L)
      assertTrue(b.level.size == 50, b.warrior.size == 20, b.gold.size == 20, b.pk.size == 20, b.level.head.name == "人80")
    },
    test("boss 榜：只数 boss 名单里的、只认库里的角色（人机不算），按次数排") {
      val all = List(st("甲", Job.Warrior, 40), st("乙", Job.Taoist, 45))
      val tallies = List(
        BossTally("甲", boss, 2), BossTally("乙", boss, 1), BossTally("乙", MonsterName("沃玛教主"), 2),
        BossTally("甲", notBoss, 9), BossTally("某人机", boss, 30)
      )
      val b = Ranking.compute(all, tallies, Set(boss, MonsterName("沃玛教主")), 0, 0L)
      assertTrue(b.boss.map(r => (r.name, r.value)) == List("乙" -> 3L, "甲" -> 2L), b.overview.bossKills == 5)
    },
    test("只有有归属的 boss 死亡才记一次") {
      val at = Cell(1, 1)
      assertTrue(
        BossKill.of(Chronicle.BossSlain(boss, at, Some("甲"), None, None), 5L) == Some(BossKill(boss, "甲", 5L)),
        BossKill.of(Chronicle.BossSlain(boss, at, None, Some("甲"), None), 5L).isEmpty,
        BossKill.of(Chronicle.BossSpawned(boss, at), 5L).isEmpty
      )
    },
    test("归属记录：按时间段汇总每人每种") {
      val db = Db.open(Files.createTempDirectory("mir-rank-test").resolve("mir.db"))
      val k  = BossKills(db)
      List(BossKill(boss, "甲", 100), BossKill(boss, "甲", 200), BossKill(notBoss, "甲", 300), BossKill(boss, "乙", 50)).foreach(k.record)
      val got = k.tally(100).toSet
      db.close()
      assertTrue(got == Set(BossTally("甲", boss, 2), BossTally("甲", notBoss, 1)))
    },
    test("接口：不登录能看，只给角色名、等级、职业、性别、金币、PK 值、boss 次数和总数；带参数一样、写不进去") {
      val dir = Files.createTempDirectory("mir-rank-http")
      val web = Files.createDirectories(dir.resolve("web"))
      Files.writeString(web.resolve("index.html"), "<!doctype html><title>mir</title>")
      val cfg = ServerConfig("127.0.0.1", 0, assets, web, dir.resolve("data"), "test-secret-0123456789")
      val store = Store(Db.open(cfg.dbFile))
      val acc   = store.accounts.add("alice", "secret1").toOption.get
      val data  = CharacterData.newbie(catalog, "阿狸", Job.Warrior, Sex.Male, store.uids)
      store.chars.create(acc.id, data.copy(level = 30, gold = Gold(12345), pkPoints = 210)).toOption.get
      store.kills.record(BossKill(boss, "阿狸", java.lang.System.currentTimeMillis()))
      store.db.close()
      ZIO.scoped(Boot.start(cfg).flatMap { port =>
        val http = Http(port)
        // 开服时马上算一次（后台），等它算完
        ZIO.attemptBlocking(http.get("/api/rank")).repeatUntil(_.statusCode == 200).timeoutFail(AssertionError("排行榜没算出来"))(10.seconds)
          .flatMap(first => ZIO.attemptBlocking {
            val withArgs = http.get("/api/rank?limit=99999&name=x", "Cookie" -> "mir_session=bogus")
            val post     = http.post("/api/rank", "{}")
            val j        = first.body.fromJson[Json].toOption.get
            (first, withArgs, post, j)
          })
          .map { (first, withArgs, post, j) =>
            val body = first.body
            assertTrue(
              keys(j).subsetOf(Set(
                "updatedAt", "bossDays", "overview", "online", "total", "warriors", "wizards", "taoists", "bands", "from", "to", "count",
                "bossKills", "level", "warrior", "wizard", "taoist", "gold", "pk", "boss", "name", "job", "sex", "value", "mark"
              )),
              body.contains("\"阿狸\""), !body.contains("alice"),
              body.contains("\"value\":12345"), body.contains("\"value\":210"), body.contains("\"mark\":\"红名\""),
              body.contains("\"boss\":[{\"name\":\"阿狸\""),
              first.headers.firstValue("set-cookie").isEmpty,
              withArgs.statusCode == 200, withArgs.body == body,
              post.statusCode == 405
            )
          }
      })
    }
  ) @@ TestAspect.sequential
