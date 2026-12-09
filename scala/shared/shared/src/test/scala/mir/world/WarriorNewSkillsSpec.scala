package mir.world

import mir.core.*
import mir.data.*
import mir.model.*
import mir.protocol.*
import mir.rules.{Pk, Rng, SkillCost, SpellRules, SwordRules}
import mir.terrain.{Approach, MeleeReach, Reach, Striking, Terrain}
import mir.testkit.TestFiles
import mir.tuning.{Builtin, SkillParams, Tables, Tuning}
import zio.test.*

/** 官服新技能·战士（#1764）：狮子吼、逐日剑法，照 GxxM2 服务端（MagGroupMb、SkillSWordAttack）和官服资料。 */
object WarriorNewSkillsSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  private val testMap = MapDef(MapId("T"), "T", "测试", Set.empty, 60, 60)

  private final class Sim(val w: World):
    var effects = Vector.empty[(String, Int)]
    var notices = Vector.empty[String]
    var me: Option[ActorId] = None
    def flush(): Unit =
      val out = w.flush()
      me.foreach { id =>
        val got = out.messages.getOrElse(id, Vector.empty)
        effects ++= got.collect { case ServerMsg.Effect(e) => (e.lib, e.start) }
        notices ++= got.collect { case ServerMsg.Notice(t, _) => t; case ServerMsg.Refused(t, _) => t }
      }
    def run(ms: Int): Unit = (0 until ms by 50).foreach { _ =>
      w.tick(w.now + 50)
      flush()
    }
    def cast(p: Player, skill: Skill, cell: Cell = Cell(30, 30)): Unit =
      w.handle(p.id, GameCmd.Cast(skill.id, None, cell))
      flush()

  private def sim(seed: Long = 1): Sim =
    Sim(World(catalog, testMap, Terrain.open(testMap.width, testMap.height), Rng.seeded(seed), UidSource.counter(1_000_000), Millis(0), Company.Alone))

  /** 学会这些技能（3 级）、血蓝很多的战士 */
  private def warrior(s: Sim, skills: List[Skill], at: Cell = Cell(30, 30), level: Int = 40, name: String = "甲"): Player =
    val d  = CharacterData.newbie(catalog, name, Job.Warrior, Sex.Male, UidSource.counter(name.hashCode.abs.toLong * 1000))
    val id = s.w.join(d.copy(place = Place(s.w.mapId, at), level = level))
    val p  = s.w.player(id).get
    p.skills ++= skills.map(k => LearnedSkill(k.id, Skill.MaxLevel, 0, None))
    s.w.vitals.recalc(p)
    p.stats = p.stats.copy(maxHp = 100_000, maxMp = 100_000)
    p.hp = 100_000
    p.mp = 100_000
    p.arrivedAt = Millis(-Pk.ArrivalGraceMs)
    if s.me.isEmpty then s.me = Some(id)
    s.flush()
    p

  /** 打不死、不还手的鸡（防御 0，等级 5） */
  private def chicken(s: Sim, at: Cell): Monster =
    val m = s.w.spawner.spawnMonster(catalog.monster(MonsterName("鸡")).get, None, at, 0).get
    s.w.vitals.setMaxHp(m, 1_000_000)
    m.hp = 1_000_000
    m

  private def paralyzed(a: Actor): Boolean = a.statuses.has(StatusKind.Paralyzed)

  /** 内置技能参数表把 key 改成 value */
  private def skillsWith(edits: (String, String)*): Tables =
    Tables.decode(Builtin.files.updated(SkillParams.File, Builtin.files(SkillParams.File).split("\n", -1).map { l =>
      val c = l.split("\t", -1)
      edits.collectFirst { case (k, v) if c.head == k => c.updated(1, v).mkString("\t") }.getOrElse(l)
    }.mkString("\n"))).fold(e => throw AssertionError(e.mkString("；")), identity)

  def spec = suite("战士新技能（#1764）")(
    suite("狮子吼")(
      test("表里的数照 GxxM2 默认：0–3 级范围 2/2/3/5 格、吓住 3/4/5/6 秒，同级也吓，吓玩家不吓宝宝，冷却 10 秒") {
        val d = catalog.skill(Skill.LionRoar.id).get
        assertTrue(
          (0 to 3).map(SpellRules.lionRoarRadius) == Vector(2, 2, 3, 5),
          (0 to 3).map(SpellRules.lionRoarMs) == Vector(3000, 4000, 5000, 6000),
          SpellRules.lionRoarCows(40, 40), !SpellRules.lionRoarCows(40, 41),
          SpellRules.LionRoarPlayers, !SpellRules.LionRoarPets,
          SkillCost.cooldownMs(Skill.LionRoar, d, 0) == Some(10_000),
          // 吼声照 GxxM2 SetMagicSound 41 用 10430，别的技能照旧 10000 + 编号×10
          Sounds.magic(Skill.LionRoar.id, Sounds.SpellPhase.Start) == 10430,
          Sounds.magic(Skill.FireBall.id, Sounds.SpellPhase.Start) == 10010
        )
      },
      test("3 级：吓住 5 格方框内等级不比自己高的怪 6 秒，6 格外的不吓；放出吼的特效、耗蓝") {
        val s    = sim()
        val p    = warrior(s, List(Skill.LionRoar))
        val near = chicken(s, Cell(35, 25))
        val far  = chicken(s, Cell(36, 30))
        val d    = catalog.skill(Skill.LionRoar.id).get
        s.cast(p, Skill.LionRoar)
        assertTrue(
          paralyzed(near), near.statuses.until(StatusKind.Paralyzed).contains(s.w.now + 6000), near.busyUntil >= s.w.now + 6000,
          !paralyzed(far),
          s.effects.contains("magic2" -> 710),
          100_000 - p.mp == SkillCost.mana(d, Skill.MaxLevel),
          p.cooldown.get(Skill.LionRoar.id).contains(s.w.now + SkillCost.cooldownMs(Skill.LionRoar, d, p.stats.skillCutPct).get)
        )
      },
      test("等级比自己高的怪吓不住") {
        val s = sim()
        val p = warrior(s, List(Skill.LionRoar), level = 4)
        val m = chicken(s, Cell(31, 30))
        s.cast(p, Skill.LionRoar)
        assertTrue(!paralyzed(m))
      },
      test("吓住的挨一下打就醒，当场能动；麻痹戒指那种麻痹挨打不醒") {
        val s  = sim()
        val p  = warrior(s, List(Skill.LionRoar))
        val m  = chicken(s, Cell(31, 30))
        val m2 = chicken(s, Cell(29, 30))
        s.cast(p, Skill.LionRoar)
        val was = paralyzed(m)
        s.run(1000)
        s.w.vitals.strike(Some(p), m, Blow(Defence.Pierce, 10)): Unit
        s.w.conditions.paralyze(m2, 5000): Unit
        s.w.vitals.strike(Some(p), m2, Blow(Defence.Pierce, 10)): Unit
        assertTrue(was, !paralyzed(m), m.busyUntil <= s.w.now + 2000, paralyzed(m2))
      },
      test("身上已有挨打不醒的麻痹：狮子吼不动它（不拉长、仍挨打不醒，#1775）；吓住的再中挨打不醒的麻痹，按那一下的时长算") {
        val s  = sim()
        val p  = warrior(s, List(Skill.LionRoar))
        val m  = chicken(s, Cell(31, 30))
        val m2 = chicken(s, Cell(29, 30))
        s.w.conditions.paralyze(m, 1000): Unit
        val until = m.statuses.until(StatusKind.Paralyzed)
        s.cast(p, Skill.LionRoar)
        val kept = m.statuses.until(StatusKind.Paralyzed) == until
        s.w.vitals.strike(Some(p), m, Blow(Defence.Pierce, 10)): Unit
        val stillHeld = paralyzed(m)
        // m2 被吓住 6 秒，再中 1 秒的麻痹戒指：变成挨打不醒的 1 秒，忙到也跟着缩回去
        s.w.conditions.paralyze(m2, 1000): Unit
        assertTrue(
          until.isDefined, kept, stillHeld,
          m2.statuses.until(StatusKind.Paralyzed).contains(s.w.now + 1000), m2.busyUntil < s.w.now + 6000
        )
      },
      test("醒来接着忙完被吓前没做完的动作（#1775）") {
        val s = sim()
        val p = warrior(s, List(Skill.LionRoar))
        val m = chicken(s, Cell(31, 30))
        val before = s.w.now + 3000
        m.busyUntil = before
        s.cast(p, Skill.LionRoar)
        s.run(500)
        s.w.vitals.strike(Some(p), m, Blow(Defence.Pierce, 10)): Unit
        assertTrue(!paralyzed(m), m.busyUntil >= before)
      },
      test("吓人算动手（#1775）：PK 时被吓的玩家记下是谁吼的、吼的人变灰；怪改打吼的人") {
        val s = sim()
        val p = warrior(s, List(Skill.LionRoar))
        p.attackMode = AttackMode.All
        val q = warrior(s, Nil, at = Cell(32, 30), level = 1, name = "乙")
        val m = chicken(s, Cell(29, 30))
        s.cast(p, Skill.LionRoar)
        assertTrue(paralyzed(q), q.hitRecentlyBy(p.id, s.w.now), p.statuses.has(StatusKind.Brawler), m.target.contains(p.id) || !s.w.isEnemy(m, p))
      },
      test("没挨打的到点自己醒") {
        val s = sim()
        val p = warrior(s, List(Skill.LionRoar))
        val m = chicken(s, Cell(31, 30))
        s.cast(p, Skill.LionRoar)
        s.run(SpellRules.lionRoarMs(Skill.MaxLevel) + 100)
        assertTrue(!paralyzed(m))
      },
      test("PK 时吓住别的玩家（收到提示），别人的宝宝不吓；宝宝开关打开就吓") {
        def roar(t: Tables) = Tuning.withTables(t) {
          val s   = sim()
          val p   = warrior(s, List(Skill.LionRoar))
          p.attackMode = AttackMode.All
          val q   = warrior(s, Nil, at = Cell(32, 30), level = 1, name = "乙")
          val pet = chicken(s, Cell(28, 30))
          s.w.retinue.bind(pet, q)
          s.cast(p, Skill.LionRoar)
          (paralyzed(q), paralyzed(pet))
        }
        assertTrue(roar(Tuning.current) == (true, false), roar(skillsWith("lionRoarPets" -> "1", "lionRoarPlayers" -> "0")) == (false, true))
      },
      test("熟练度：周围有怪才涨；没有怪照样放出去、耗蓝，不涨") {
        def trained(withMob: Boolean): (Boolean, Int) =
          val s = sim()
          val p = warrior(s, Nil)
          p.skills += LearnedSkill(Skill.LionRoar.id, 0, 0, None)
          if withMob then chicken(s, Cell(31, 30)): Unit
          s.cast(p, Skill.LionRoar)
          (p.mp < 100_000, p.skills.find(_.id == Skill.LionRoar.id).fold(0)(_.train))
        val (spentAlone, alone) = trained(false)
        val (_, crowd)          = trained(true)
        assertTrue(spentAlone, alone == 0, crowd > 0)
      }
    ),
    suite("逐日剑法")(
      test("威力：第一格和同级烈火一样，往后每格少 1/8；冷却 8 秒、打 4 格") {
        assertTrue(
          (0 to 3).forall(l => SwordRules.sunPower(100, l, 1) == SwordRules.firePower(100, l)),
          (1 to 4).map(SwordRules.sunPower(100, 3, _)) == Vector(260, 228, 195, 163),
          SwordRules.SunReach == 4, SwordRules.SunCooldownMs == 8_000,
          SkillCost.cooldownMs(Skill.SunSword, catalog.skill(Skill.SunSword.id).get, 0) == Some(8_000)
        )
      },
      test("蓄力：不进施法动作，耗蓝、冷却从蓄的那一刻算；蓄着再放被拒") {
        val s = sim()
        val p = warrior(s, List(Skill.SunSword))
        val d = catalog.skill(Skill.SunSword.id).get
        s.cast(p, Skill.SunSword)
        val ready = p.sunReady
        val mp    = 100_000 - p.mp
        s.run(SwordRules.SunCooldownMs + 100)
        s.cast(p, Skill.SunSword)
        assertTrue(ready, mp == SkillCost.mana(d, Skill.MaxLevel), p.busyUntil <= Millis(SwordRules.SunCooldownMs + 100), s.notices.contains("逐日剑法已经准备好了"))
      },
      test("一条线：面前 4 格的怪各挨一下、越远越轻、必中；第 5 格不挨；用掉蓄力") {
        val s   = sim()
        val p   = warrior(s, List(Skill.SunSword))
        p.stats = p.stats.copy(dc = Span(100, 100), hit = 0, luck = 0)
        val row = (1 to 5).map(n => chicken(s, Cell(30 + n, 30)))
        p.sunReady = true
        Combat.attack(s.w, p, Dir.Right)
        val lost = row.map(1_000_000 - _.hp)
        assertTrue(lost.take(4) == Vector(260, 228, 195, 163), lost(4) == 0, !p.sunReady)
      },
      test("熟练度：打到了才涨") {
        def trained(withMob: Boolean): Int =
          val s = sim()
          val p = warrior(s, Nil, level = 50)
          p.skills += LearnedSkill(Skill.SunSword.id, 0, 0, None)
          if withMob then chicken(s, Cell(32, 30)): Unit
          p.sunReady = true
          Combat.attack(s.w, p, Dir.Right)
          p.skills.find(_.id == Skill.SunSword.id).fold(0)(_.train)
        assertTrue(trained(false) == 0, trained(true) > 0)
      },
      test("正前方空、第 3 格有怪：照样出逐日打到它") {
        val s = sim()
        val p = warrior(s, List(Skill.SunSword))
        val m = chicken(s, Cell(33, 30))
        p.sunReady = true
        Combat.attack(s.w, p, Dir.Right)
        assertTrue(m.hp < 1_000_000, !p.sunReady)
      },
      test("没蓄逐日：隔 2 格的怪打不到") {
        val s = sim()
        val p = warrior(s, List(Skill.SunSword))
        val m = chicken(s, Cell(33, 30))
        Combat.attack(s.w, p, Dir.Right)
        assertTrue(m.hp == 1_000_000)
      },
      test("逐日和烈火都蓄着、贴身有怪：先出逐日，烈火留着") {
        val s = sim()
        val p = warrior(s, List(Skill.SunSword, Skill.FireSword))
        val m = chicken(s, Cell(31, 30))
        p.sunReady = true
        p.fireReady = true
        Combat.attack(s.w, p, Dir.Right)
        assertTrue(m.hp < 1_000_000, !p.sunReady, p.fireReady)
      },
      test("蓄好后告诉页面（剑术状态 sunReady）") {
        val s = sim()
        val p = warrior(s, List(Skill.SunSword))
        s.cast(p, Skill.SunSword)
        val got = s.w.visibility.selfView(p).sword
        assertTrue(got.sunReady, !got.fireReady)
      }
    ),
    suite("攻速缩战士技能冷却（#1809、#1832）")(
      test("全身攻速 16 点 = 8 档、封顶缩 40%：放出后烈火 10→6 秒、逐日 8→4.8 秒、冲撞 3→1.8 秒才能再放；不穿攻速装照表里的数") {
        def cooled(speed: Int): List[Long] =
          val s = sim()
          val p = warrior(s, List(Skill.FireSword, Skill.SunSword, Skill.Rush))
          if speed > 0 then
            p.worn(EquipSlot.Weapon) = s.w.newItem(ItemName("木剑")).get.copy(bonus = Some(ItemBonus(attackSpeed = speed)))
            s.w.vitals.recalc(p)
          List(Skill.FireSword, Skill.SunSword, Skill.Rush).map { k =>
            val t0 = s.w.now
            s.cast(p, k, Cell(35, 30))
            val left = p.cooldown.get(k.id).fold(-1L)(_.value - t0.value)
            s.run(2000)
            left
          }
        assertTrue(cooled(0) == List(10_000L, 8_000L, 3_000L), cooled(16) == List(6_000L, 4_800L, 1_800L))
      },
      test("表里冷却写 0 就没有冷却（原来会被抬到施法最短 600 毫秒）") {
        val t = skillsWith("fireCooldownMs" -> "0", "rushCooldownMs" -> "0")
        val (fire, rush) = Tuning.withTables(t) {
          val s = sim()
          val p = warrior(s, List(Skill.FireSword, Skill.Rush))
          s.cast(p, Skill.FireSword)
          val fire = p.cooldown.get(Skill.FireSword.id).filter(_ > s.w.now)
          s.run(1000)
          s.cast(p, Skill.Rush, Cell(35, 30))
          (fire, p.cooldown.get(Skill.Rush.id).filter(_ > s.w.now))
        }
        assertTrue(fire.isEmpty, rush.isEmpty, Tuning.withTables(t)(SkillCost.cooldownMs(Skill.FireSword, catalog.skill(Skill.FireSword.id).get, 40)).isEmpty)
      }
    ),
    suite("近身出刀站位（逐日，#1764）")(
      test("蓄着逐日：一条线上 4 格内能出刀，第 5 格、不在线上、中间隔墙都不行") {
        val open: Cell => Boolean = _ => true
        val r    = Reach.of(longHitOn = false, knowsLongHit = false, sunReach = Some(4))
        val from = Cell(30, 30)
        assertTrue(
          r == Reach.Line(4),
          MeleeReach.canStrike(r, from, Cell(34, 30), open), MeleeReach.canStrike(r, from, Cell(33, 33), open),
          !MeleeReach.canStrike(r, from, Cell(35, 30), open), !MeleeReach.canStrike(r, from, Cell(33, 31), open),
          !MeleeReach.canStrike(r, from, Cell(34, 30), _ != Cell(32, 30)),
          Reach.of(longHitOn = true, knowsLongHit = true, sunReach = None) == Reach.Long
        )
      },
      test("走过去打：停在离目标 4 格的直线上") {
        val open: Cell => Boolean = _ => true
        val from = Cell(20, 30)
        val path = Approach.toward(Striking.Blade(Reach.Line(4), open), open, from, Cell(30, 30), 3000)
        val end  = path.map(_.foldLeft(from)(_.step(_)))
        assertTrue(end.exists(c => c.chebyshev(Cell(30, 30)) == 4 && MeleeReach.canStrike(Reach.Line(4), c, Cell(30, 30), open)))
      }
    )
  )
