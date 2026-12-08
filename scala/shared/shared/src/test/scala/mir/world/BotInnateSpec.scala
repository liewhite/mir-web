package mir.world

import mir.core.*
import mir.data.*
import mir.model.*
import mir.rules.{ManorRules, Rng}
import mir.terrain.Terrain
import mir.testkit.TestFiles
import mir.tuning.{BotRankTable, BotSeat, BotSpot, BotSpotTable, BotStatTable, Builtin, Tables, Tuning}
import zio.test.*

/** 人机固有属性（#1663）：bot-stats.tsv 配了的档刷出来属性按表加（按职业细分、全档和单职业相加），没配的不变；换表后在场的跟着变；写错整份不要。 */
object BotInnateSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)
  private lazy val manorDef = catalog.map(ManorRules.venues.head.map).get

  private val Head = "名号\t职业\t属性\t值"

  private def files(rows: String*): Map[String, String] =
    Builtin.files.updated(BotStatTable.File, (Head +: rows).mkString("", "\n", "\n"))

  /** 只放一组护卫（战法道三人）的山庄，表里人机固有属性换成 rows */
  private def tables(rows: String*): Tables =
    val t = Tables.decode(files(rows*)).fold(e => throw new AssertionError(e.mkString("；")), identity)
    t.updated(BotSpotTable)(BotSpotTable(Vector(BotSpot(manorDef.id, "卧龙山庄", "护卫", mir.tuning.SpotBeat.Hold(Cell(100, 100)), 12, 1, 10, None))))

  private def open(): World =
    World(catalog, manorDef, Terrain.open(manorDef.width, manorDef.height), Rng.seeded(1), UidSource.counter(1_000_000), Millis(0))

  private def bots(w: World): Map[Job, Bot] = w.characters.collect { case b: Bot => b.job -> b }.toMap

  private def problems(fs: Map[String, String]): List[String] =
    Tables.decode(fs).fold(identity, t => Tables.check(t, catalog))

  def spec = suite("人机固有属性（#1663）")(
    test("内置表没写任何行：人机和以前一样只靠等级和装备") {
      assertTrue(Tables.builtin.botStats.rows.isEmpty, Tables.check(Tables.builtin, catalog).isEmpty)
    },
    test("配了的档：血蓝上限直接加、刷出满血满蓝；攻击防御等跟装备一样加；全档和单职业的相加；别的职业、别的档不变") {
      val plain = Tuning.withTables(tables())(bots(open()))
      val buffed = Tuning.withTables(tables(
        "护卫\t\t血量\t500", "护卫\t\t攻击\t0-30", "护卫\t战士\t血量\t200", "护卫\t道士\t魔法躲避\t3",
        "护卫\t法师\t魔法值\t100", "护卫\t\t准确\t5", "庄主\t\t血量\t9999"
      ))(bots(open()))
      val (w0, w1) = (plain(Job.Warrior).stats, buffed(Job.Warrior).stats)
      val (z0, z1) = (plain(Job.Wizard).stats, buffed(Job.Wizard).stats)
      val (t0, t1) = (plain(Job.Taoist).stats, buffed(Job.Taoist).stats)
      assertTrue(
        w1.maxHp == w0.maxHp + 700, z1.maxHp == z0.maxHp + 500, t1.maxHp == t0.maxHp + 500,
        z1.maxMp == z0.maxMp + 100, w1.maxMp == w0.maxMp,
        buffed.values.forall(b => b.hp == b.stats.maxHp && b.mp == b.stats.maxMp),
        w1.dc.hi > w0.dc.hi, w1.dc.lo == w0.dc.lo,
        w1.hit == w0.hit + 5, t1.magicAvoid == t0.magicAvoid + 3, w1.magicAvoid == w0.magicAvoid,
        w1.ac == w0.ac, w1.agility == w0.agility
      )
    },
    test("换表：在场的人机马上按新表重算（上限变小血跟着截），删掉行就回到原样") {
      val w     = Tuning.withTables(tables())(open())
      val war   = bots(w)(Job.Warrior)
      val base  = war.stats.maxHp
      val up    = Tuning.withTables(tables("护卫\t\t血量\t1000")) { w.retune(); war.stats.maxHp }
      war.hp = war.stats.maxHp
      val back  = Tuning.withTables(tables()) { w.retune(); (war.stats.maxHp, war.hp) }
      assertTrue(up == base + 1000, back == (base, base))
    },
    test("写错整份不要：名号、职业、这档没有的职业、属性、值的写法、重复") {
      def has(word: String, rows: String*) = problems(files(rows*)).exists(e => e.contains(BotStatTable.File) && e.contains(word))
      assertTrue(
        has("门卫", "门卫\t\t血量\t1"),
        has("刺客", "护卫\t刺客\t血量\t1"),
        // 这档没有的职业：内置各档都是三个职业，把护卫改成只有战士再查
        BotStatTable.check(BotStatTable(Map(("护卫", Some(Job.Wizard)) -> mir.data.Innate(hp = 1))),
          BotRankTable(Tables.builtin.botRanks.rows.map(r => if r.key == "护卫" then r.copy(seats = List(BotSeat(List(Job.Warrior)))) else r)))
          .exists(_.contains("没有法师")),
        has("体重", "护卫\t\t体重\t1"),
        has("下限-上限", "护卫\t\t攻击\t30"),
        has("整数", "护卫\t\t血量\t-5"),
        has("整数", "护卫\t\t准确\t300"),
        has("中毒恢复", "护卫\t\t中毒恢复\t1"),
        has("2 行", "护卫\t\t血量\t1", "护卫\t\t血量\t2"),
        problems(files("护卫\t\t血量\t1", "护卫\t战士\t血量\t2", "护卫\t\t攻速\t-2")).isEmpty
      )
    }
  )
