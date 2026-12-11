package mir.world

import mir.core.*
import mir.data.*
import mir.model.*
import mir.rules.{Pk, Rng, SpellRules}
import mir.terrain.Terrain
import mir.testkit.TestFiles
import mir.tuning.{DamageVsTable, Party, Tables, Tuning}
import zio.test.*

/** 伤害系数表 damage-vs.tsv（#1918）：攻击方 × 挨打方的百分比，扣防之后、扣血之前乘；绿毒每跳也乘。 */
object DamageVsSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog = Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)
  private val field = MapDef(MapId("T"), "T", "测试", Set.empty, 100, 100)
  private val Rank  = "雇佣祖玛"
  private val Hp    = 1_000_000

  private def world(): World =
    val w = World(catalog, field, Terrain.open(100, 100), Rng.seeded(5), UidSource.counter(1_000_000), Millis(0))
    w.monsters.filter(_.master.isEmpty).foreach(w.remove)
    w

  /** 血很厚、防 0、全体攻击模式的玩家 */
  private def join(w: World, name: String, at: Cell): Player =
    val d = CharacterData.newbie(catalog, name, Job.Warrior, Sex.Male, UidSource.counter(name.hashCode.abs.toLong * 1000))
    val p = w.player(w.join(d.copy(place = Place(w.mapId, at), level = 40))).get
    tough(p)
    p.arrivedAt = Millis(-Pk.ArrivalGraceMs)
    p.attackMode = AttackMode.All
    p

  private def tough(a: Actor): Unit = a match
    case p: Player =>
      p.stats = p.stats.copy(maxHp = Hp, ac = Span.zero, mac = Span.zero, agility = 0, magicAvoid = 0)
      p.hp = Hp
    case m: Monster =>
      m.maxHpNow = Hp
      m.hp = Hp
      m.baseAc = Span.zero
      m.baseMac = Span.zero
    case _: Npc => ()

  /** 没主人的人机 */
  private def loneBot(w: World, at: Cell): Bot =
    val d = CharacterData.newbie(catalog, "路过人机", Job.Warrior, Sex.Male, UidSource.counter(515151)).copy(place = Place(w.mapId, at), level = 40)
    val b = w.roster.place(d, Carried())((id, cell) => Bot(id, d.name, d.job, d.sex, d.hair, cell, d.dir, w.now))
    b.arrivedAt = Millis(-Pk.ArrivalGraceMs)
    tough(b)
    b

  private def put(w: World, name: String, at: Cell): Monster =
    val m = w.spawner.spawnMonster(catalog.monster(MonsterName(name)).getOrElse(throw new AssertionError(name)), None, at, 0).get
    tough(m)
    m

  private def petOf(w: World, owner: Player, at: Cell): Monster =
    val m = put(w, "变异骷髅", at)
    w.retinue.bind(m, owner)
    m

  /** by 用不扣防、必中的一下（威力 power）打 to，返回掉了多少血 */
  private def hit(w: World, by: Actor, to: Actor, power: Int): Int =
    val before = to.hp
    w.vitals.strike(Some(by), to, Blow(Defence.Pierce, power)): Unit
    before - to.hp

  private def run(w: World, ms: Long): Unit = (0L until ms by 50L).foreach { _ =>
    w.tick(w.now + 50)
    w.flush(): Unit
  }

  private val People = List(Party.Player, Party.Bot, Party.Mercenary, Party.Hunter, Party.Pet)

  def spec = suite("伤害系数表（#1918）")(
    test("内置表：玩家、人机、雇佣兵、赏金猎人、宝宝两两之间 50%，怪打谁、谁打怪都 100%") {
      val t = Tables.builtin.damageVs
      assertTrue(
        People.forall(a => People.forall(b => t.percent(a, b) == 50)),
        Party.values.forall(p => t.percent(Party.Monster, p) == 100 && t.percent(p, Party.Monster) == 100)
      )
    },
    test("乘法：四舍五入，有伤害至少 1；0 还是 0；格子写 0 就不掉血") {
      val t    = Tables.builtin.damageVs
      val zero = DamageVsTable(Map(Party.Player -> Map(Party.Player -> 0)))
      assertTrue(
        t(Party.Player, Party.Player, 100) == 50,
        t(Party.Player, Party.Player, 7) == 4,
        t(Party.Player, Party.Player, 1) == 1,
        t(Party.Player, Party.Player, 0) == 0,
        t(Party.Player, Party.Monster, 7) == 7,
        zero(Party.Player, Party.Player, 100) == 0,
        zero(Party.Player, Party.Bot, 100) == 100
      )
    },
    test("对象归类：真人、没主人的人机、雇佣兵、玩家的宝宝、人机的宝宝、野怪、守卫") {
      val w     = world()
      val a     = join(w, "甲", Cell(50, 50))
      val lone  = loneBot(w, Cell(60, 60))
      val merc  = w.bots.hire(a, GearTier.Woma, Job.Warrior, 600_000L).get
      val pet   = petOf(w, a, Cell(52, 50))
      val bpet  = put(w, "变异骷髅", Cell(62, 60))
      w.retinue.bind(bpet, lone)
      val wild  = put(w, "鸡", Cell(70, 70))
      val guard = put(w, "卫士", Cell(80, 80))
      assertTrue(
        w.vitals.partyOf(a) == Party.Player,
        w.vitals.partyOf(lone) == Party.Bot,
        w.vitals.partyOf(merc) == Party.Mercenary,
        w.vitals.partyOf(pet) == Party.Pet,
        w.vitals.partyOf(bpet) == Party.Pet,
        w.vitals.partyOf(wild) == Party.Monster,
        w.vitals.partyOf(guard) == Party.Monster
      )
    },
    test("打人减半、打怪全额：玩家打玩家、宝宝打人机、玩家打人机 50%，玩家打怪、怪打玩家 100%") {
      val w    = world()
      val a    = join(w, "甲", Cell(50, 50))
      val b    = join(w, "乙", Cell(51, 50))
      val pet  = petOf(w, a, Cell(52, 51))
      val lone = loneBot(w, Cell(53, 50))
      val wild = put(w, "半兽人", Cell(50, 52))
      assertTrue(
        hit(w, a, b, 100) == 50,
        hit(w, pet, lone, 100) == 50,
        hit(w, a, lone, 100) == 50,
        hit(w, lone, a, 100) == 50,
        hit(w, a, wild, 100) == 100,
        hit(w, wild, a, 100) == 100,
        hit(w, pet, wild, 100) == 100
      )
    },
    test("扣防之后才乘：防御挡掉一部分，剩下的再减半") {
      val w = world()
      val a = join(w, "甲", Cell(50, 50))
      val b = join(w, "乙", Cell(51, 50))
      b.stats = b.stats.copy(ac = Span(40, 40))
      val before = b.hp
      w.vitals.strike(Some(a), b, Blow(Defence.Armor, 100)): Unit
      assertTrue(before - b.hp == 30)
    },
    test("绿毒每跳按下毒的人乘：玩家毒玩家减半（至少 1），玩家毒怪全额") {
      val w    = world()
      val a    = join(w, "甲", Cell(50, 50))
      val b    = join(w, "乙", Cell(51, 50))
      val wild = put(w, "半兽人", Cell(50, 52))
      w.conditions.poison(b, PoisonKind.Green, 60_000, 10, a.id): Unit
      w.conditions.poison(wild, PoisonKind.Green, 60_000, 10, a.id): Unit
      val (hb, hw) = (b.hp, wild.hp)
      run(w, SpellRules.PoisonTickMs * 3 + 100)
      val (lostB, lostW) = (hb - b.hp, hw - wild.hp)
      assertTrue(lostW > 0, lostW % 10 == 0, lostB * 2 == lostW)
    },
    test("换表立即生效：把玩家打玩家改成 200%") {
      val w      = world()
      val a      = join(w, "甲", Cell(50, 50))
      val b      = join(w, "乙", Cell(51, 50))
      val edited = Tables.decode(Tables.builtin.files.updated(DamageVsTable.File,
        Tables.builtin.files(DamageVsTable.File).replace("玩家\t50\t50", "玩家\t200\t50"))).toOption.get
      assertTrue(Tuning.withTables(edited)(hit(w, a, b, 100)) == 200, hit(w, a, b, 100) == 50)
    },
    test("表写错整份不要：少一类攻击方、格子超范围") {
      val text    = Tables.builtin.files(DamageVsTable.File)
      val noPet   = text.linesIterator.filterNot(_.startsWith("宝宝\t")).mkString("\n")
      val tooBig  = text.replace("玩家\t50\t50", "玩家\t99999\t50")
      def bad(s: String) = Tables.decode(Tables.builtin.files.updated(DamageVsTable.File, s)).isLeft
      assertTrue(bad(noPet), bad(tooBig))
    }
  )
