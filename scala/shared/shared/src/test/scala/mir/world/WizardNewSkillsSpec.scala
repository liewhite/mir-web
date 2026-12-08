package mir.world

import mir.core.*
import mir.data.*
import mir.model.*
import mir.protocol.*
import mir.rules.{AutoRules, Pk, Rng, SkillCost, SpellRules}
import mir.terrain.Terrain
import mir.testkit.TestFiles
import mir.tuning.{Builtin, SkillParams, Tables, Tuning, Versus}
import zio.test.*

/** 官服新技能·法师（#1765）：寒冰掌、灭天火、流星火雨，照 GxxM2 服务端（MagHbFireBall、MagMakeFireDay、MagMeteoriteRain）。 */
object WizardNewSkillsSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  private val testMap = MapDef(MapId("T"), "T", "测试", Set.empty, 60, 60)

  private final class Sim(val w: World):
    var effects = Vector.empty[(String, Int)]
    var sounds  = Vector.empty[Int]
    var me: Option[ActorId] = None
    def flush(): Unit =
      val out = w.flush()
      me.foreach { id =>
        val got = out.messages.getOrElse(id, Vector.empty)
        effects ++= got.collect { case ServerMsg.Effect(e) => (e.lib, e.start) }
        sounds ++= got.collect { case ServerMsg.Sound(n, _) => n }
      }
    def run(ms: Int): Unit = (0 until ms by 50).foreach { _ =>
      w.tick(w.now + 50)
      flush()
    }
    def cast(p: Player, skill: Skill, target: Option[Actor], cell: Cell = Cell(30, 30)): Unit =
      w.handle(p.id, GameCmd.Cast(skill.id, target.map(_.id), target.fold(cell)(_.cell)))
      flush()

  private def sim(seed: Long = 1): Sim =
    Sim(World(catalog, testMap, Terrain.open(testMap.width, testMap.height), Rng.seeded(seed), UidSource.counter(1_000_000), Millis(0), Company.Alone))

  /** 学会这些技能（3 级）、血蓝很多、魔法 100-100 的法师 */
  private def wizard(s: Sim, skills: List[Skill], at: Cell = Cell(30, 30), level: Int = 50, name: String = "甲", job: Job = Job.Wizard): Player =
    val d  = CharacterData.newbie(catalog, name, job, Sex.Male, UidSource.counter(name.hashCode.abs.toLong * 1000))
    val id = s.w.join(d.copy(place = Place(s.w.mapId, at), level = level))
    val p  = s.w.player(id).get
    p.skills ++= skills.map(k => LearnedSkill(k.id, Skill.MaxLevel, 0, None))
    s.w.vitals.recalc(p)
    p.stats = p.stats.copy(maxHp = 100_000, maxMp = 100_000, mc = Span(100, 100), luck = 0)
    p.hp = 100_000
    p.mp = 100_000
    p.arrivedAt = Millis(-Pk.ArrivalGraceMs)
    if s.me.isEmpty then s.me = Some(id)
    s.flush()
    p

  /** 打不死、不还手的鸡（魔防 0，等级 5） */
  private def chicken(s: Sim, at: Cell): Monster =
    val m = s.w.spawner.spawnMonster(catalog.monster(MonsterName("鸡")).get, None, at, 0).get
    s.w.vitals.setMaxHp(m, 1_000_000)
    m.hp = 1_000_000
    m

  private def lost(m: Monster): Int = 1_000_000 - m.hp

  /** 内置技能参数表把 key 改成 value */
  private def skillsWith(edits: (String, String)*): Tables =
    Tables.decode(Builtin.files.updated(SkillParams.File, Builtin.files(SkillParams.File).split("\n", -1).map { l =>
      val c = l.split("\t", -1)
      edits.collectFirst { case (k, v) if c.head == k => c.updated(1, v).mkString("\t") }.getOrElse(l)
    }.mkString("\n"))).fold(e => throw AssertionError(e.mkString("；")), identity)

  private def skill(k: Skill): SkillDef = catalog.skill(k.id).get

  def spec = suite("法师新技能（#1765）")(
    test("表里的数照 GxxM2 默认：寒冰掌 500 毫秒打中、灭天火 300 毫秒并烧蓝、流星火雨 5×5 砸两下；冷却灭天火 3 秒、流星火雨 10 秒") {
      assertTrue(
        SpellRules.FrostPalmDelayMs == 500, SpellRules.HeavenFireDelayMs == 300, SpellRules.HeavenFireDrainPct == 100,
        SpellRules.MeteorRadius == 2, SpellRules.meteorHitsMs == Vector(800, 1200),
        SkillCost.cooldownMs(Skill.HeavenFire, skill(Skill.HeavenFire), 0) == Some(3000),
        SkillCost.cooldownMs(Skill.MeteorRain, skill(Skill.MeteorRain), 0) == Some(10_000),
        SkillCost.cooldownMs(Skill.FrostPalm, skill(Skill.FrostPalm), 0) == Some(math.max(SpellRules.SpellIntervalMinMs, math.max(SpellRules.SpellIntervalMs, 600))),
        // 打不死系：灭天火、流星火雨 ×1.5，寒冰掌不加
        Tuning.current.spellVs("灭天火", Versus.Undead, 100) == 150, Tuning.current.spellVs("流星火雨", Versus.Undead, 100) == 150,
        Tuning.current.spellVs("寒冰掌", Versus.Undead, 100) == 100, Tuning.current.spellVs("灭天火", Versus.Common, 100) == 100,
        // 流星火雨的声音照 GxxM2（M58-0 / M58-3），另两个照通用 10000 + 编号×10
        Sounds.magic(Skill.MeteorRain.id, Sounds.SpellPhase.Start) == 10580, Sounds.magic(Skill.MeteorRain.id, Sounds.SpellPhase.Burst) == 10583,
        Sounds.magic(Skill.HeavenFire.id, Sounds.SpellPhase.Start) == 10450
      )
    },
    test("三个都是攻击技能：持续施法、自动打怪能用，能放成功（技能表都登记了处理器）") {
      assertTrue(
        Set(Skill.FrostPalm, Skill.HeavenFire, Skill.MeteorRain).subsetOf(AutoRules.Sustained),
        Skill.FrostPalm.aim == SkillAim.Enemy, Skill.HeavenFire.aim == SkillAim.Enemy, Skill.MeteorRain.aim == SkillAim.Enemy
      )
    },
    suite("寒冰掌")(
      test("单体：冰掌飞 500 毫秒才打中，不管远近；起手、飞行、炸开的特效照 GxxM2（magic2 400 / 410 起 / 570）；耗蓝") {
        val s = sim()
        val p = wizard(s, List(Skill.FrostPalm))
        val m = chicken(s, Cell(36, 30))
        s.cast(p, Skill.FrostPalm, Some(m))
        s.run(400)
        val early = lost(m)
        s.run(200)
        assertTrue(
          early == 0, lost(m) > 0,
          s.effects.contains("magic2" -> 400), s.effects.contains("magic2" -> (410 + Cell(30, 30).dir16(Cell(36, 30)) * 10)),
          s.effects.contains("magic2" -> 570),
          100_000 - p.mp == SkillCost.mana(skill(Skill.FrostPalm), Skill.MaxLevel)
        )
      },
      test("推开：只推比自己等级低的，3 级才推得动、每次最多 1 格；2 级、同级都不推") {
        def pushes(caster: Int, target: Int, level: Int): Set[Option[Int]] =
          (1 to 300).map(seed => SpellRules.frostPalmPush(caster, target, level)(using Rng.seeded(seed.toLong))).toSet
        assertTrue(
          pushes(50, 5, 3) == Set(None, Some(1)),
          pushes(50, 5, 2) == Set(None), pushes(50, 50, 3) == Set(None), pushes(50, 60, 3) == Set(None)
        )
      },
      test("推开时在打中那一刻朝背离施法者的方向退 1 格") {
        val moved = (1 to 30).flatMap { seed =>
          val s = sim(seed.toLong)
          val p = wizard(s, List(Skill.FrostPalm))
          val m = chicken(s, Cell(33, 30))
          m.busyUntil = Millis(60_000) // 别让鸡自己走动
          s.cast(p, Skill.FrostPalm, Some(m))
          s.run(SpellRules.FrostPalmDelayMs + 50)
          Some(m.cell).filter(_ != Cell(33, 30))
        }
        assertTrue(moved.nonEmpty, moved.forall(_ == Cell(34, 30)))
      }
    ),
    suite("灭天火")(
      test("单体：300 毫秒后打中；目标身上炸开的特效 magic2 140；没选目标放不出") {
        val s = sim()
        val p = wizard(s, List(Skill.HeavenFire))
        val m = chicken(s, Cell(34, 30))
        s.cast(p, Skill.HeavenFire, Some(m))
        val early = lost(m)
        s.run(400)
        val hit = lost(m)
        s.run(4000)
        s.cast(p, Skill.HeavenFire, None, Cell(34, 30))
        s.run(500)
        assertTrue(early == 0, hit > 0, lost(m) == hit, s.effects.contains("magic2" -> 130), s.effects.contains("magic2" -> 140))
      },
      test("打中玩家另烧掉他的魔法值（按扣魔防前的威力，至少不比掉的血少）；烧蓝比例写 0 就不烧") {
        def burn(t: Tables): (Int, Int) = Tuning.withTables(t) {
          val s = sim()
          val p = wizard(s, List(Skill.HeavenFire))
          p.attackMode = AttackMode.All
          val q = wizard(s, Nil, at = Cell(33, 30), level = 1, name = "乙", job = Job.Warrior)
          s.cast(p, Skill.HeavenFire, Some(q))
          s.run(400)
          (100_000 - q.hp, 100_000 - q.mp)
        }
        val (hp, mp)   = burn(Tuning.current)
        val (hp0, mp0) = burn(skillsWith("heavenFireDrainPct" -> "0"))
        assertTrue(hp > 0, mp >= hp, hp0 > 0, mp0 <= 0)
      }
    ),
    suite("流星火雨")(
      test("砸目标周围 5×5：800、1200 毫秒各砸一下、两下一样重，3 格外不挨；特效 magic6 630 起手、640 火雨落在目标格，落下有声音") {
        val s      = sim()
        val p      = wizard(s, List(Skill.MeteorRain))
        val center = chicken(s, Cell(36, 30))
        val edge   = chicken(s, Cell(38, 32))
        val out    = chicken(s, Cell(39, 30))
        s.cast(p, Skill.MeteorRain, Some(center))
        s.run(750)
        val before = lost(center)
        s.run(100)
        val first = lost(center)
        s.run(400)
        val both = lost(center)
        assertTrue(
          before == 0, first > 0, both == first * 2, lost(edge) == both, lost(out) == 0,
          s.effects.contains("magic6" -> 630), s.effects.contains("magic6" -> 640),
          s.sounds.count(_ == Sounds.meteorFall) == 2,
          p.cooldown.get(Skill.MeteorRain.id).exists(_ >= Millis(9000))
        )
      },
      test("没选目标就砸点的格子；超过施法范围放不出") {
        val s = sim()
        val p = wizard(s, List(Skill.MeteorRain))
        val m = chicken(s, Cell(35, 31))
        s.cast(p, Skill.MeteorRain, None, Cell(35, 30))
        s.run(1300)
        val hit = lost(m)
        s.run(11_000)
        val far = chicken(s, Cell(30 + SpellRules.CastRange + 1, 30))
        s.cast(p, Skill.MeteorRain, None, far.cell)
        s.run(1300)
        assertTrue(hit > 0, lost(far) == 0)
      }
    )
  )
