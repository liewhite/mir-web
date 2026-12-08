package mir.world

import mir.core.*
import mir.data.*
import mir.model.*
import mir.rules.{BotSquads, Pk, Rng}
import mir.terrain.Terrain
import mir.testkit.TestFiles
import mir.tuning.{BotParams, BotRankTable, Builtin, Tables, Tuning}
import zio.test.*

/**
 * 人机用上官服新技能（#1772，用户 12-08 定）：新技能照学习等级学；战士逐日、道士无极真气和噬血、法师灭天火/寒冰掌/火墙都放得出来。
 */
object BotNewSkillsSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog = Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)
  private val field = MapDef(MapId("T"), "T", "测试", Set.empty, 100, 100)
  private val good  = Builtin.files
  private val Rank  = "试炼赤月"

  /** 在打法表「标准」右边加一列风格 name（同 BotStyleSpec） */
  private def addStyle(files: Map[String, String], name: String, cells: (String, String)*): Map[String, String] =
    val m = cells.toMap
    files.updated(BotParams.File, files(BotParams.File).split("\n", -1).map { line =>
      val c = line.split("\t", -1)
      if line.startsWith("#") || line.trim.isEmpty then line
      else if c.head == "键" then (c.take(2) ++ Array(name) ++ c.drop(2)).mkString("\t")
      else (c.take(2) ++ Array(m.getOrElse(c.head, "")) ++ c.drop(2)).mkString("\t")
    }.mkString("\n"))

  /** 人机档表里 rank 那一行的 col 列改成 v */
  private def setRank(files: Map[String, String], rank: String, col: String, v: String): Map[String, String] =
    val lines = files(BotRankTable.File).split("\n", -1)
    val head  = lines.find(l => !l.startsWith("#") && l.trim.nonEmpty).get.split("\t", -1)
    val i     = head.indexOf(col)
    files.updated(BotRankTable.File, lines.map { l =>
      val c = l.split("\t", -1)
      if c.head == rank then c.updated(i, v).mkString("\t") else l
    }.mkString("\n"))

  private def tables(files: Map[String, String]): Tables =
    Tables.load(files, catalog).fold(e => throw new AssertionError(e.mkString("；")), identity)

  private def world(seed: Long): World =
    val w = World(catalog, field, Terrain.open(100, 100), Rng.seeded(seed), UidSource.counter(1_000_000), Millis(0))
    w.monsters.filter(_.master.isEmpty).foreach(w.remove)
    w

  private def dummy(w: World, at: Cell, level: Int): Player =
    val d = CharacterData.newbie(catalog, "木桩", Job.Warrior, Sex.Male, UidSource.counter(4242))
    val p = w.player(w.join(d.copy(place = Place(w.mapId, at), level = level))).get
    p.stats = p.stats.copy(maxHp = 100_000)
    p.hp = 100_000
    p.arrivedAt = Millis(-Pk.ArrivalGraceMs)
    p

  /** 一场的结果：放成过哪些技能（看冷却表）、隔着格子打中过木桩没有、木桩脚下铺过火没有、身上挂过无极真气没有、木桩被减速过没有 */
  private final case class Bout(cast: Set[Skill], farHit: Boolean, fireUnder: Boolean, scUp: Boolean, slowed: Boolean)

  /** level 级的 job 人机（Rank 档，风格看 files）守在 at，foeLevel 级的木桩在 (50,50)，打 ms 毫秒 */
  private def bout(files: Map[String, String], job: Job, level: Int, at: Cell, ms: Long = 15_000, foeLevel: Int = 45): Bout =
    Tuning.withTables(tables(files)) {
      val w = world(7)
      val p = dummy(w, Cell(50, 50), foeLevel)
      w.bots.muster(Rank, at, Watch(12, 15), Some(level), Some(List(job)))
      val b = w.characters.collect { case b: Bot => b }.head
      (0L until ms by 50L).foldLeft(Bout(Set.empty, false, false, false, false)) { (r, _) =>
        val last = p.hp
        if p.hp < 1000 then p.hp = p.maxHp
        w.tick(w.now + 50)
        w.flush(): Unit
        Bout(
          r.cast ++ b.cooldown.keySet.flatMap(Skill.of),
          r.farHit || (p.hp < last && b.cell.chebyshev(p.cell) > 1),
          r.fireUnder || w.activeFields.exists(_.cell == p.cell),
          r.scUp || b.statuses.has(StatusKind.ScUp),
          r.slowed || p.statuses.has(StatusKind.Slowed)
        )
      }
    }

  /** level 级 job 人机学会的技能和等级 */
  private def learned(job: Job, level: Int): Map[Skill, Int] =
    Tuning.withTables(Tables.builtin) {
      BotSquads.learned(job, level, 3, catalog.skill).toMap
    }

  def spec = suite("人机用上官服新技能（#1772）")(
    test("学习等级：不到一级等级学不了，够了几档练到几级") {
      val t = SkillTiers(36, 39, 42)
      assertTrue(
        t.reachable(35).isEmpty, t.reachable(36).contains(1), t.reachable(39).contains(2), t.reachable(41).contains(2), t.reachable(60).contains(3)
      )
    },
    test("新技能照人机等级学（逐日、噬血 47 级，寒冰掌、无极真气 36 级，灭天火 38 级）；老技能和火墙不看等级") {
      val w40 = learned(Job.Warrior, 40)
      val w50 = learned(Job.Warrior, 50)
      val m37 = learned(Job.Wizard, 37)
      val m45 = learned(Job.Wizard, 45)
      val t40 = learned(Job.Taoist, 40)
      val t60 = learned(Job.Taoist, 60)
      val m20 = learned(Job.Wizard, 20)
      assertTrue(
        !w40.contains(Skill.SunSword), w50.get(Skill.SunSword).contains(2), w40.get(Skill.FireSword).contains(3),
        m37.get(Skill.FrostPalm).contains(1), !m37.contains(Skill.HeavenFire), m45.get(Skill.HeavenFire).contains(3),
        m20.get(Skill.FireWall).contains(3), m20.get(Skill.IceStorm).contains(3), !m20.contains(Skill.FrostPalm),
        t40.get(Skill.UltEnhancer).contains(2), !t40.contains(Skill.BloodBite), t60.get(Skill.BloodBite).contains(3)
      )
    },
    test("刷出来的人机照等级学会新技能") {
      def spawned(level: Int): Map[SkillId, Int] =
        Tuning.withTables(Tables.builtin) {
          val w = world(3)
          w.bots.muster(Rank, Cell(50, 50), Watch(12, 15), Some(level), Some(List(Job.Warrior)))
          w.characters.collect { case b: Bot => b }.head.skills.map(s => s.id -> s.level).toMap
        }
      assertTrue(!spawned(40).contains(Skill.SunSword.id), spawned(55).get(Skill.SunSword.id).contains(3))
    },
    test("战士（标准）：逐日冷却好了就蓄上，隔着格子从线上打中目标") {
      val r = bout(good, Job.Warrior, 55, Cell(56, 50))
      assertTrue(r.cast(Skill.SunSword), r.farHit)
    },
    test("道士（标准）：自己挂上无极真气；噬血、火符都放（噬血冷却时放火符）") {
      val r = bout(good, Job.Taoist, 55, Cell(56, 50))
      assertTrue(r.cast(Skill.UltEnhancer), r.scUp, r.cast(Skill.BloodBite), r.cast(Skill.SoulFireBall))
    },
    test("道士 40 级学不到噬血：照旧放火符") {
      val r = bout(good, Job.Taoist, 40, Cell(56, 50))
      assertTrue(!r.cast(Skill.BloodBite), r.cast(Skill.SoulFireBall), r.cast(Skill.UltEnhancer))
    },
    test("法师：灭天火、寒冰掌放得出，对方减速了就放冰咆哮；目标贴到 fireWallNear 格内就在他脚下铺火墙") {
      val files = setRank(addStyle(good, "新法师", "wizardMoves" -> "魔法盾 灭天火 寒冰掌 火墙 冰咆哮"), Rank, "风格", "新法师")
      val far   = bout(files, Job.Wizard, 55, Cell(56, 50))
      // 木桩比法师等级高：3 级寒冰掌推不动他，一直贴在 2 格内
      val near  = bout(files, Job.Wizard, 55, Cell(52, 50), foeLevel = 60)
      assertTrue(far.cast(Skill.HeavenFire), far.cast(Skill.FrostPalm), far.cast(Skill.IceStorm), far.slowed, !far.fireUnder, near.fireUnder, near.cast(Skill.FireWall))
    }
  )
