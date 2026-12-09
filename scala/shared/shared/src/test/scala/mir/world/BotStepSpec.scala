package mir.world

import mir.core.*
import mir.data.*
import mir.model.*
import mir.rules.{Pk, Rng}
import mir.terrain.Terrain
import mir.testkit.TestFiles
import mir.tuning.{BotRankTable, BotRuleParams, Builtin, Tables, Tuning}
import zio.test.*

/**
 * 走位打分（#1853，用户 12-09 16:26 定阶段 3）：站在敌人火墙上挪出来、走过去的路绕开火墙；safetyPct 0（标准列，#1562 不退步不躲火墙）的照旧；
 * castLog 开着时记「人机走位」日志。被近战追着砍时挪开（遛人）在 BotKiteSpec，「站到别处能放的最好一招」在 CastScoreSpec。
 * 试炼祖玛档的法师照档表是标准风格（wizardSafetyPct 0），测「会躲」时把它的风格换成卧龙山庄（wizardSafetyPct 400）。
 */
object BotStepSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog = Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)
  private val field = MapDef(MapId("T"), "T", "测试", Set.empty, 100, 100)
  private val good  = Builtin.files

  /** 表文件 file 里第一列是 key 的那一行，列名 col 那一格改成 v */
  private def setCell(files: Map[String, String], file: String, key: String, col: String, v: String): Map[String, String] =
    val lines = files(file).split("\n", -1)
    val head  = lines.find(l => !l.startsWith("#") && l.trim.nonEmpty).get.split("\t", -1)
    val i     = head.indexOf(col)
    files.updated(file, lines.map { l =>
      val c = l.split("\t", -1)
      if c.head == key then c.updated(i, v).mkString("\t") else l
    }.mkString("\n"))

  private def tables(files: Map[String, String]): Tables =
    Tables.load(files, catalog).fold(e => throw new AssertionError(e.mkString("；")), identity)

  /** 试炼祖玛档换成卧龙山庄风格（法师道士 safetyPct 400），castLog 开着 */
  private val dodgy: Tables =
    tables(setCell(setCell(good, BotRankTable.File, "试炼祖玛", "风格", "卧龙山庄"), BotRuleParams.File, "castLog", "值", "1"))
  /** 照档表（标准风格，safetyPct 0），castLog 开着 */
  private val plain: Tables = tables(setCell(good, BotRuleParams.File, "castLog", "值", "1"))

  private def world(seed: Long = 7): World =
    World(catalog, field, Terrain.open(100, 100), Rng.seeded(seed), UidSource.counter(1_000_000), Millis(0))

  private def bots(w: World): Vector[Bot] = w.characters.collect { case b: Bot => b }

  /** 一个不还手、血很厚的玩家法师（离得远、不当近战威胁） */
  private def target(w: World, at: Cell): Player =
    val d = CharacterData.newbie(catalog, "靶子", Job.Wizard, Sex.Male, UidSource.counter(777_000))
    val p = w.player(w.join(d.copy(place = Place(w.mapId, at)))).get
    p.stats = p.stats.copy(maxHp = 10_000_000)
    p.hp = 10_000_000
    p.settings = p.settings.copy(autoHunt = false)
    p.arrivedAt = Millis(-Pk.ArrivalGraceMs)
    p

  /** 推进 ms 毫秒，每 50 毫秒记一次 b 站的格子，连同这期间 b 的「人机走位」日志 */
  private def watch(w: World, b: Bot, ms: Long): (Vector[Cell], Vector[Chronicle.BotStep]) =
    (0L until ms by 50L).foldLeft((Vector.empty[Cell], Vector.empty[Chronicle.BotStep])) { case ((cs, logs), _) =>
      w.tick(w.now + 50)
      val out = w.flush()
      (cs :+ b.cell, logs ++ out.chronicle.collect { case s: Chronicle.BotStep if s.name == b.charName => s })
    }

  /** 法师人机刷在 at、对着 (50,50) 的靶子，先跑 2.5 秒开好盾、锁定 */
  private def wizardAt(t: Tables, at: Cell): (World, Player, Bot) =
    val w = world()
    val p = target(w, Cell(50, 50))
    w.bots.challenge("试炼祖玛", Job.Wizard, 40, at)
    val b = bots(w).head
    (0 until 50).foreach { _ => w.tick(w.now + 50); w.flush(): Unit }
    (w, p, b)

  def spec = suite("人机走位打分（#1853）")(
    test("站在敌人的火墙上：safetyPct 400 的法师挪出火（日志记「绕火」），仍在施法距离内、接着放招；标准风格（safetyPct 0）照 #1562 不挪") {
      def run(t: Tables) = Tuning.withTables(t) {
        val (w, p, b) = wizardAt(t, Cell(55, 50))
        val under = b.cell
        w.conditions.addField(under, FieldEffect.Fire(p.id, 30), 20_000): Unit
        val (cells, logs) = watch(w, b, 2000)
        (under, cells, logs, b.cell.chebyshev(p.cell))
      }
      val (under, moved, logs, dist) = run(dodgy)
      val (under0, stayed, _, _)      = run(plain)
      assertTrue(
        moved.last != under, logs.exists(_.picked.startsWith("绕火")), dist <= mir.rules.SpellRules.CastRange,
        stayed.forall(_ == under0)
      ) ?? logs.map(l => s"${l.at} ${l.picked} | ${l.options}").mkString("\n")
    },
    test("走过去的路上有敌人的火墙：safetyPct 400 的从火墙一头绕过去、一步也不踩火，走进施法距离；标准风格照直从火里走") {
      // 靶子在 (50,50)，人机刷在 (62,50)，走到 8 格内要过 x = 58；火墙竖在 x = 58、59 的 y 45～55（两格厚：跑一步跨两格，只有落脚的格子才挨烧），两头空着
      val wall = for x <- Set(58, 59); y <- 45 to 55 yield Cell(x, y)
      def run(t: Tables) = Tuning.withTables(t) {
        val w = world()
        val p = target(w, Cell(50, 50))
        wall.foreach(c => w.conditions.addField(c, FieldEffect.Fire(p.id, 30), 60_000): Unit)
        w.bots.challenge("试炼祖玛", Job.Wizard, 40, Cell(62, 50))
        val b = bots(w).head
        val (cells, _) = watch(w, b, 8000)
        (cells, b.cell.chebyshev(p.cell))
      }
      val (around, near) = run(dodgy)
      val (through, _)   = run(plain)
      assertTrue(!around.exists(wall), near <= mir.rules.SpellRules.CastRange, through.exists(wall)) ?? s"$around"
    },
    test("身边没威胁、没火墙，此刻放得出招时不比挪步（不记走位日志），站着放招") {
      Tuning.withTables(dodgy) {
        val (w, _, b) = wizardAt(dodgy, Cell(55, 50))
        val from          = b.cell
        val (cells, logs) = watch(w, b, 3000)
        assertTrue(cells.forall(_ == from), logs.forall(_.options.startsWith("原地"))) ?? logs.map(_.options).mkString("\n")
      }
    }
  )
