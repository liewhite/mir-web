package mir.world

import mir.core.*
import mir.data.*
import mir.model.*
import mir.rules.{Pk, Rng}
import mir.terrain.Terrain
import mir.testkit.TestFiles
import mir.tuning.Tuning
import zio.test.*

/**
 * 人机接近目标能跑就跑（#1622，用户 12-03：「一定要测试好，不然人机会变傻」）：追人（正前方、侧面、斜向、折线、隔墙）、
 * 跟队、回站点、巡逻都要跑得起来，且不原地抖、不来回折返、不绕远。
 */
object BotApproachSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  private val map = MapDef(MapId("T"), "T", "测试", Set.empty, 100, 100)

  private def world(blocked: Set[Cell] = Set.empty): World =
    val flags = Array.tabulate[Byte](map.width * map.height)(i => if blocked(Cell(i % map.width, i / map.width)) then 1 else 0)
    World(catalog, map, Terrain.fromFlags(map.width, map.height, flags), Rng.seeded(7), UidSource.counter(1_000_000), Millis(0))

  private def tick(w: World): Unit =
    w.tick(w.now + 50)
    w.flush(): Unit

  /** 站着不动、不还手的玩家（血很厚） */
  private def dummy(w: World, at: Cell): Player =
    val d = CharacterData.newbie(catalog, "木桩", Job.Warrior, Sex.Male, UidSource.counter(7_000))
    val p = w.player(w.join(d.copy(place = Place(w.mapId, at)))).get
    p.stats = p.stats.copy(maxHp = 10_000_000)
    p.hp = 10_000_000
    p.arrivedAt = Millis(-Pk.ArrivalGraceMs)
    p.settings = p.settings.copy(autoHunt = false, autoFightBack = false)
    w.grid.teleportActor(p, at) // 进图时落点会随机偏几格
    p

  private def bots(w: World): Vector[Player] = w.characters.collect { case b: Bot => b }

  /** 一路的格子（每 50 毫秒记一次，连续相同的只记一次） */
  private final case class Trip(cells: Vector[Cell]):
    private def hops = cells.zip(cells.drop(1))
    /** 一次挪两格的（跑） */
    def runs: Int = hops.count((a, b) => a.chebyshev(b) == 2)
    /** 一次挪一格、且挪之前离 goal 还超过 near 格的（远处还在一格一格走） */
    def farWalks(goal: Cell, near: Int): Int = hops.count((a, b) => a.chebyshev(b) == 1 && a.chebyshev(goal) > near)
    /** 原地抖、来回折返：走开又回到两下之前的格子 */
    def bounces: Int = cells.zip(cells.drop(2)).count(_ == _)
    /** 一路上离 goal 变远的次数（静止目标、路通时应为 0） */
    def retreats(goal: Cell): Int = hops.count((a, b) => b.chebyshev(goal) > a.chebyshev(goal))
    def revisits: Int = cells.size - cells.distinct.size

  /** 推进 ms 毫秒，记下 who 走过的格子；until 成立就提前停（返回用了多少毫秒） */
  private def follow(w: World, who: Player, ms: Long)(until: => Boolean = false): (Trip, Long) =
    val start = w.now
    val cells = Vector.newBuilder[Cell]
    cells += who.cell
    var last = who.cell
    while w.now.value - start.value < ms && !until do
      tick(w)
      if who.cell != last then
        cells += who.cell
        last = who.cell
    (Trip(cells.result()), w.now.value - start.value)

  /** 一个战士人机从 from 追站在 at 的木桩：一路的格子、到挨打用了多久 */
  private def warriorChase(from: Cell, at: Cell, blocked: Set[Cell] = Set.empty): (Trip, Long, Boolean) =
    val w = world(blocked)
    val p = dummy(w, at)
    w.bots.challenge("试炼祖玛战士", Job.Warrior, 40, from)
    val b = bots(w).head
    w.grid.teleportActor(b, from)
    val hp0 = p.hp
    val (trip, ms) = follow(w, b, 20_000)(p.hp < hp0)
    (trip, ms, p.hp < hp0)

  def spec = suite("人机接近目标能跑就跑（#1622）")(
    test("战士追人：正前方、侧面、斜向、折线方向都跑过去，远处不一格一格走，不后退不折返") {
      val at = Cell(50, 50)
      val froms = List(Cell(60, 50), Cell(50, 61), Cell(41, 41), Cell(59, 46), Cell(46, 59), Cell(40, 53), Cell(57, 42), Cell(42, 58))
      val bad = froms.flatMap { from =>
        val (trip, ms, hit) = warriorChase(from, at)
        val ok = hit && trip.farWalks(at, near = 3) <= 1 && trip.runs >= 2 && trip.retreats(at) == 0 && trip.bounces == 0
        Option.when(!ok)(s"$from：打到=$hit 用时=$ms 跑=${trip.runs} 远处走=${trip.farWalks(at, 3)} 后退=${trip.retreats(at)} 折返=${trip.bounces} ${trip.cells}")
      }
      assertTrue(bad.isEmpty)
    },
    test("战士追人隔着墙：绕过去打到，一路跑、不重复踩同一格、不原地抖") {
      // 木桩在 (50,50)，人机在墙另一侧 (60,50)；墙在 x=55、y 40..60
      val wall = (40 to 60).map(Cell(55, _)).toSet
      val (trip, ms, hit) = warriorChase(Cell(60, 50), Cell(50, 50), wall)
      assertTrue(hit, trip.revisits == 0, trip.bounces == 0, trip.runs > trip.farWalks(Cell(50, 50), near = 3))
    },
    test("目标关在墙圈里到不了：人机走到最近处停住，不原地抖") {
      val ring = (for dx <- -2 to 2; dy <- -2 to 2 if dx.abs == 2 || dy.abs == 2 yield Cell(50 + dx, 50 + dy)).toSet
      val w = world(ring)
      val p = dummy(w, Cell(50, 50))
      w.bots.challenge("试炼祖玛战士", Job.Warrior, 40, Cell(62, 50))
      val b = bots(w).head
      w.grid.teleportActor(b, Cell(62, 50))
      val (way, _) = follow(w, b, 8000)()
      val (settled, _) = follow(w, b, 5000)()
      assertTrue(way.bounces == 0, p.cell == Cell(50, 50), b.cell.chebyshev(p.cell) == 3, settled.cells.size <= 2)
    },
    test("贴身之后站定砍，不来回挪（站在侧面、斜角都一样）") {
      val bad = List(Cell(60, 50), Cell(57, 57), Cell(58, 53)).flatMap { from =>
        val w = world()
        val p = dummy(w, Cell(50, 50))
        w.bots.challenge("试炼祖玛战士", Job.Warrior, 40, from)
        val b = bots(w).head
        w.grid.teleportActor(b, from)
        follow(w, b, 10_000)(b.cell.chebyshev(p.cell) <= 1): Unit
        val (stay, _) = follow(w, b, 6000)()
        Option.when(stay.cells.size > 1)(s"$from：贴身后又挪了 ${stay.cells}")
      }
      assertTrue(bad.isEmpty)
    },
    test("守着的一组被挪远了：回站点一路跑，领头的不后退不折返，全组回到站点一带") {
      val w    = world()
      val home = Cell(30, 30)
      w.bots.muster("护卫", home, Watch(10, help = 15), Some(40))
      dummy(w, Cell(95, 5)) // 图上没真人不推进
      val group = bots(w)
      group.zipWithIndex.foreach((b, i) => w.grid.teleportActor(b, Cell(70 + i, 72)))
      val lead = group.head
      val (trip, ms) = follow(w, lead, 30_000)(lead.cell.chebyshev(home) <= Tuning.current.botRules(mir.tuning.BotRuleParams.homeLeash))
      follow(w, lead, 8000)(): Unit
      assertTrue(
        lead.cell.chebyshev(home) <= Tuning.current.botRules(mir.tuning.BotRuleParams.homeLeash),
        trip.retreats(home) == 0, trip.bounces == 0, trip.runs > trip.farWalks(home, near = Tuning.current.botRules(mir.tuning.BotRuleParams.homeLeash) + 1),
        group.forall(_.cell.chebyshev(home) <= Tuning.current.botRules(mir.tuning.BotRuleParams.homeLeash) + Tuning.current.botRules(mir.tuning.BotRuleParams.regroup))
      )
    },
    test("跟队：后面的人跟着领头的跑，不来回折返") {
      val w    = world()
      val home = Cell(30, 30)
      w.bots.muster("护卫", home, Watch(10, help = 15), Some(40))
      dummy(w, Cell(95, 5)) // 图上没真人不推进
      val group = bots(w)
      group.zipWithIndex.foreach((b, i) => w.grid.teleportActor(b, Cell(70 + 4 * i, 72 - 6 * i)))
      val tail = group.last
      val (trip, _) = follow(w, tail, 30_000)()
      assertTrue(trip.bounces == 0, trip.runs > 0, tail.cell.chebyshev(group.head.cell) <= Tuning.current.botRules(mir.tuning.BotRuleParams.regroup))
    },
    test("巡逻（#1626）：沿路线一路跑到最远的点，不折返；到了再原路往回走") {
      val w     = world()
      val start = Cell(30, 40)
      val route = List(Cell(50, 40), Cell(60, 55), Cell(80, 55))
      val spot  = mir.tuning.BotSpot(MapId("T"), "", "护卫", mir.tuning.SpotBeat.Patrol(start, route), 10, 1, 10, None)
      w.bots.garrison("巡逻", "护卫", Some(start), Outposts.orderOf(spot), spot.refill)
      dummy(w, Cell(95, 5)) // 图上没真人不推进
      val lead = bots(w).head
      val far  = route.last
      val (trip, _) = follow(w, lead, 30_000)(lead.cell.chebyshev(far) <= Tuning.current.botRules(mir.tuning.BotRuleParams.waypointReach))
      val reached = lead.cell.chebyshev(far) <= Tuning.current.botRules(mir.tuning.BotRuleParams.waypointReach)
      val (back, _) = follow(w, lead, 30_000)(lead.cell.chebyshev(start) <= Tuning.current.botRules(mir.tuning.BotRuleParams.waypointReach))
      assertTrue(
        mir.tuning.BotSpot.loop(start, route) == Vector(start, Cell(50, 40), Cell(60, 55), Cell(80, 55), Cell(60, 55), Cell(50, 40)),
        reached, trip.bounces == 0, trip.revisits == 0, trip.runs > 3 * trip.cells.zip(trip.cells.drop(1)).count((a, b) => a.chebyshev(b) == 1),
        lead.cell.chebyshev(start) <= Tuning.current.botRules(mir.tuning.BotRuleParams.waypointReach), back.bounces == 0
      )
    },
    test("巡逻的组路上看到人就打，追远了放下、回到路上接着走（#1626）") {
      val w     = world()
      val start = Cell(30, 40)
      val spot  = mir.tuning.BotSpot(MapId("T"), "", "护卫", mir.tuning.SpotBeat.Patrol(start, List(Cell(80, 40))), 6, 1, 10, None)
      w.bots.garrison("巡逻", "护卫", Some(start), Outposts.orderOf(spot), spot.refill)
      val p = dummy(w, Cell(55, 43))
      val lead = bots(w).head
      val hp0 = p.hp
      follow(w, lead, 30_000)(p.hp < hp0): Unit
      val hit = p.hp < hp0
      // 人挪到很远（追打范围外）：放下目标，接着沿路线走
      w.grid.teleportActor(p, Cell(55, 90))
      follow(w, lead, 2000)(): Unit
      val dropped = w.bots.targetOf(lead).isEmpty
      val (trip, _) = follow(w, lead, 30_000)(lead.cell.chebyshev(Cell(80, 40)) <= Tuning.current.botRules(mir.tuning.BotRuleParams.waypointReach))
      assertTrue(hit, dropped, lead.cell.chebyshev(Cell(80, 40)) <= Tuning.current.botRules(mir.tuning.BotRuleParams.waypointReach))
    }
  )
