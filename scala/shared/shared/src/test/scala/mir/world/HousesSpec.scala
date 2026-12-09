package mir.world

import mir.core.*
import mir.data.*
import mir.model.*
import mir.rules.{Pk, Rng}
import mir.terrain.Terrain
import mir.testkit.TestFiles
import zio.test.*

/**
 * 家（#1865，用户 12-09 21:50 定）：随从跟主人算一家、仇按家记（任一方向、30 秒）、主动打谁看领头的人的差事。
 * 玩家的宝宝不再见了人机就打；人机的宝宝只打主人能打的；雇佣兵的宝宝打了人机，人机对这一家都能下手。
 */
object HousesSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog = Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)
  private val field = MapDef(MapId("T"), "T", "测试", Set.empty, 100, 100)

  private def world(seed: Long = 7): World =
    val w = World(catalog, field, Terrain.open(100, 100), Rng.seeded(seed), UidSource.counter(1_000_000), Millis(0))
    w.monsters.filter(_.master.isEmpty).foreach(w.remove)
    w

  private def join(w: World, name: String, at: Cell, job: Job = Job.Taoist): Player =
    val d = CharacterData.newbie(catalog, name, job, Sex.Male, UidSource.counter(name.hashCode.abs.toLong * 1000))
    val p = w.player(w.join(d.copy(place = Place(w.mapId, at), level = 40))).get
    p.stats = p.stats.copy(maxHp = 100_000)
    p.hp = 100_000
    p.arrivedAt = Millis(-Pk.ArrivalGraceMs)
    p.attackMode = AttackMode.All
    p.settings = p.settings.copy(autoHunt = false)
    p

  private def skeleton(w: World, p: Player, at: Cell): Monster =
    w.roster.conjure(p, catalog.monster(MonsterName("变异骷髅")).get, 3, at).get

  /** 守着 at 的一个 job 人机（试炼赤月档，45 级，警戒 range 格），同组没别人，打不死 */
  private def guard(w: World, job: Job, at: Cell, range: Int): Bot =
    w.bots.muster("试炼赤月", at, Watch(range, help = 0), Some(45), Some(List(job)))
    w.characters.collect { case b: Bot if b.job == job => b }.head

  private def run(w: World, ms: Long)(each: => Unit = ()): Unit = (0L until ms by 50L).foreach { _ =>
    each
    w.tick(w.now + 50)
    w.flush(): Unit
  }

  private def pool(w: World, b: Bot): Set[ActorId] =
    w.bots.squadOf(b).fold(Set.empty[ActorId])(q => q.crew.aim.pool(w, b, w.bots.minds(b.id)).map(_.id).toSet)

  def spec = suite("家（#1865）")(
    test("仇按家记、任一方向：甲打了人机，甲的宝宝和人机的宝宝两家结仇；30 秒没人再动手就消了") {
      val w   = world()
      val a   = join(w, "甲", Cell(20, 20))
      val pet = skeleton(w, a, Cell(21, 20))
      val b   = guard(w, Job.Taoist, Cell(80, 80), 3)
      run(w, 500)()
      val theirs = w.retinue.petsOf(b).head
      val before = w.houses.feud(pet, theirs)
      w.vitals.strike(Some(a), b, Blow(Defence.Pierce, 1)): Unit
      val after = (w.houses.feud(pet, theirs), w.houses.feud(theirs, a), w.houses.feud(pet, a))
      run(w, Grudge.Ms + 100)()
      assertTrue(!before, after == (true, true, false), !w.houses.feud(pet, theirs))
    },
    test("玩家的宝宝不主动打人机（以前 8 格内见了就打）；人机动了主人一下，宝宝就去打它") {
      val w   = world()
      val p   = join(w, "道长", Cell(50, 50))
      val pet = skeleton(w, p, Cell(51, 50))
      // 人机守在 56,50、警戒 2 格：道长不在它的警戒圈里，它不来打
      val b = guard(w, Job.Warrior, Cell(56, 50), 2)
      b.stats = b.stats.copy(maxHp = 1_000_000)
      b.hp = 1_000_000
      run(w, 3_000)()
      val idle = pet.target
      w.vitals.strike(Some(b), p, Blow(Defence.Pierce, 1)): Unit
      run(w, 1_500)()
      assertTrue(idle.isEmpty, pet.target.contains(b.id)) ?? s"$idle ${pet.target} ${b.id}"
    },
    test("人机的宝宝只打主人能打的：玩家在宝宝 8 格内、但在人机警戒圈外时不打；走进警戒圈就打") {
      val w    = world()
      val b    = guard(w, Job.Taoist, Cell(50, 50), 3)
      val p    = join(w, "路人", Cell(57, 50), Job.Warrior)
      run(w, 3_000)()
      val pets = w.retinue.petsOf(b)
      val idle = pets.flatMap(_.target)
      w.grid.teleportActor(p, Cell(52, 50))
      run(w, 2_000)()
      assertTrue(pets.nonEmpty, idle.isEmpty, pets.exists(_.target.contains(p.id))) ?? s"$idle ${pets.map(_.target)}"
    },
    test("雇佣兵的宝宝打了人机：人机对这一家（主人、雇佣兵、宝宝）都能下手，主人在追打范围内也算；没结仇时都不算") {
      val w    = world()
      val b    = guard(w, Job.Warrior, Cell(50, 50), 3)
      // 主人站在警戒圈外、追打范围内
      val boss = join(w, "东家", Cell(56, 50))
      val merc = w.bots.enlist("雇佣赤月", Job.Taoist, boss, Some(45)).get
      merc.arrivedAt = Millis(-Pk.ArrivalGraceMs)
      w.grid.teleportActor(merc, Cell(56, 51))
      run(w, 500)()
      val pet = w.retinue.petsOf(merc).head
      w.grid.teleportActor(pet, Cell(55, 50))
      val calm = pool(w, b)
      w.vitals.strike(Some(pet), b, Blow(Defence.Pierce, 1)): Unit
      val riled = pool(w, b)
      assertTrue(calm.isEmpty, Set(boss.id, merc.id, pet.id).subsetOf(riled)) ?? s"$calm $riled"
    },
    test("一家人互相不算敌人、不结仇：主人、雇佣兵、雇佣兵的宝宝") {
      val w    = world()
      val boss = join(w, "东家", Cell(56, 50))
      val merc = w.bots.enlist("雇佣赤月", Job.Taoist, boss, Some(45)).get
      run(w, 500)()
      val pet = w.retinue.petsOf(merc).head
      w.houses.note(boss, pet, 10)
      assertTrue(
        w.houses.of(pet) == House(boss.id), w.houses.of(merc) == House(boss.id),
        !w.houses.feud(boss, pet), !w.isEnemy(pet, boss), !w.isEnemy(merc, pet)
      )
    }
  )
