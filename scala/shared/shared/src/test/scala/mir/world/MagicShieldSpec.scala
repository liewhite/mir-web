package mir.world

import mir.core.*
import mir.data.*
import mir.model.*
import mir.protocol.*
import mir.rules.{Pk, Rng, SpellRules}
import mir.terrain.Terrain
import mir.testkit.TestFiles
import mir.world.FrozenCodecs.given
import zio.json.*
import zio.test.*

/** 魔法盾没有时限、只按挡伤上限破；刺杀隔一格那下不经魔法盾（用户 12-14 #1970 定）。 */
object MagicShieldSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog = Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)
  private val field = MapDef(MapId("T"), "T", "测试", Set.empty, 60, 60)
  private val Hp    = 100_000

  private def world(seed: Long = 1): World =
    val w = World(catalog, field, Terrain.open(60, 60), Rng.seeded(seed), UidSource.counter(1_000_000), Millis(0))
    w.monsters.filter(_.master.isEmpty).foreach(w.remove)
    w

  private def run(w: World, ms: Long): Unit = (0L until ms by 50L).foreach { _ =>
    w.tick(w.now + 50)
    w.flush(): Unit
  }

  /** 血蓝很多、防 0、躲不开、全体攻击模式的玩家；skills 学满级 */
  private def join(w: World, name: String, at: Cell, job: Job, skills: List[Skill] = Nil): Player =
    val d = CharacterData.newbie(catalog, name, job, Sex.Male, UidSource.counter(name.hashCode.abs.toLong * 1000))
    val p = w.player(w.join(d.copy(place = Place(w.mapId, at), level = 40))).get
    p.skills ++= skills.map(k => LearnedSkill(k.id, Skill.MaxLevel, 0, None))
    p.stats = p.stats.copy(maxHp = Hp, maxMp = Hp, ac = Span.zero, mac = Span.zero, agility = 0, magicAvoid = 0)
    p.hp = Hp
    p.mp = Hp
    p.arrivedAt = Millis(-Pk.ArrivalGraceMs)
    p.attackMode = AttackMode.All
    p

  private def shieldOf(p: Player): Option[Status.Shielded] = p.statuses.find { case s: Status.Shielded => s }

  /** 战士在 (30,30) 开着刺杀朝右砍一刀，打到隔一格 (32,30) 的玩家；shielded 时那人先开好 3 级盾。返回掉的血和盾已挡量 */
  private def longHit(shielded: Boolean): (Int, Option[Int]) =
    val w = world(seed = 7)
    val a = join(w, "甲", Cell(30, 30), Job.Warrior, List(Skill.LongHit))
    a.longHitOn = true
    a.stats = a.stats.copy(dc = Span(80, 80), hit = 1000)
    val b = join(w, "乙", Cell(32, 30), Job.Wizard)
    if shielded then w.conditions.addLasting(b, Status.Shielded(Skill.MaxLevel))
    Combat.attack(w, a, Dir.Right)
    (Hp - b.hp, shieldOf(b).map(_.absorbed))

  def spec = suite("魔法盾（#1970）")(
    test("刺杀隔一格那下无视魔法盾：开盾的人掉的血和不开盾一样，盾不挡也不计入已挡量") {
      val (bare, none)   = longHit(shielded = false)
      val (pierced, abs) = longHit(shielded = true)
      assertTrue(bare > 0, none.isEmpty, pierced == bare, abs == Some(0))
    },
    test("别的攻击照样进魔法盾：同一下扣防的打法被挡掉一部分、计入已挡量") {
      val w = world()
      val b = join(w, "乙", Cell(32, 30), Job.Wizard)
      w.conditions.addLasting(b, Status.Shielded(0)) // 0 级：挡 40%，共 200
      w.vitals.strike(None, b, Blow(Defence.Armor, 100)): Unit
      val armorTaken = Hp - b.hp
      val absorbed   = shieldOf(b).map(_.absorbed)
      w.vitals.strike(None, b, Blow(Defence.Pierce, 100)): Unit
      assertTrue(armorTaken == 60, absorbed == Some(40), Hp - b.hp == 160, shieldOf(b).map(_.absorbed) == Some(40))
    },
    test("法师放魔法盾：没有时限，过很久还在；挡满上限才破") {
      val w = world()
      val a = join(w, "甲", Cell(30, 30), Job.Wizard, List(Skill.MagicShield))
      w.handle(a.id, GameCmd.Cast(Skill.MagicShield.id, None, a.cell))
      w.flush(): Unit
      val opened = shieldOf(a)
      run(w, 10 * 60 * 1000L)
      val later = shieldOf(a)
      val cap   = SpellRules.shield(Skill.MaxLevel).cap
      w.vitals.damage(a, 100, None)
      val stillThere = a.statuses.has(StatusKind.Shield)
      w.vitals.damage(a, cap * 10, None)
      assertTrue(
        opened == Some(Status.Shielded(Skill.MaxLevel, 0)), later == opened,
        stillThere, !a.statuses.has(StatusKind.Shield)
      )
    },
    test("开着盾再放一次换成新盾（已挡量从 0 算）；死了盾就没了") {
      val w = world()
      val a = join(w, "甲", Cell(30, 30), Job.Wizard, List(Skill.MagicShield))
      w.handle(a.id, GameCmd.Cast(Skill.MagicShield.id, None, a.cell))
      w.vitals.damage(a, 100, None)
      val worn = shieldOf(a).map(_.absorbed)
      run(w, 5_000)
      w.handle(a.id, GameCmd.Cast(Skill.MagicShield.id, None, a.cell))
      val fresh = shieldOf(a).map(_.absorbed)
      w.vitals.damage(a, a.hp * 100, None)
      assertTrue(worn.exists(_ > 0), fresh == Some(0), a.dead, !a.statuses.has(StatusKind.Shield))
    },
    test("自己的状态里盾的结束时刻是「永不」，挂机自动魔法盾不会当成快到期；停服快照来回一样") {
      val st   = SelfStatus(shieldUntil = Some(Millis.never))
      val snap = Timed(Status.Shielded(3, 120), Millis.never)
      assertTrue(
        st.toJson.fromJson[SelfStatus] == Right(st),
        snap.toJson.fromJson[Timed] == Right(snap)
      )
    }
  )
