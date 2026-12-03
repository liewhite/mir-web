package mir.terrain

import mir.core.*
import zio.test.*

import scala.collection.mutable

/** 接近目标时能跑就跑（#1622）：寻路挑拐弯少的路，前两步同向就跑，最后一格才走。 */
object StrideSpec extends ZIOSpecDefault:
  private val size                  = 60
  private val open: Cell => Boolean = c => c.x >= 0 && c.y >= 0 && c.x < size && c.y < size
  private def walls(ws: Set[Cell]): Cell => Boolean = c => open(c) && !ws(c)

  /** 每迈一下都从当前位置重算到 target 身边的路（玩家、挂机、人机都是这样），直到贴身；返回迈的每一下。 */
  private def chase(canEnter: Cell => Boolean, from: Cell, target: Cell): List[Stride] =
    Iterator
      .unfold(from)(at => Path.find(canEnter, at, target, 3000, adjacent = true).flatMap(Stride.along).map(s => s -> at.step(s.dir, if s.run then 2 else 1)))
      .take(100)
      .toList

  private def kinds(ss: List[Stride]): String = ss.map(s => if s.run then '跑' else '走').mkString

  /** 宽度优先算的最短步数（对照：挑直路不能让路变长） */
  private def bfs(canEnter: Cell => Boolean, from: Cell, goal: Cell => Boolean): Option[Int] =
    val dist = mutable.HashMap(from -> 0)
    val q    = mutable.Queue(from)
    var hit  = Option.empty[Int]
    while hit.isEmpty && q.nonEmpty do
      val c = q.dequeue()
      if goal(c) then hit = Some(dist(c))
      else
        for d <- Dir.values do
          val n = c.step(d)
          if canEnter(n) && !dist.contains(n) then
            dist(n) = dist(c) + 1
            q.enqueue(n)
    hit

  def spec = suite("接近目标：能跑就跑（#1622）")(
    test("Stride.along：前两步同向跑，否则走一格，没路为 None") {
      assertTrue(
        Stride.along(List(Dir.Right, Dir.Right, Dir.Down)) == Some(Stride(Dir.Right, run = true)),
        Stride.along(List(Dir.Right, Dir.Right)) == Some(Stride(Dir.Right, run = true)),
        Stride.along(List(Dir.Right, Dir.Down, Dir.Down)) == Some(Stride(Dir.Right, run = false)),
        Stride.along(List(Dir.Right)) == Some(Stride(Dir.Right, run = false)),
        Stride.along(Nil).isEmpty
      )
    },
    test("正前方隔 4 格（走 4 步到身边）：跑两下正好贴身；隔 3 格：先跑、最后一格走") {
      val five = chase(open, Cell(30, 30), Cell(35, 30))
      val four = chase(open, Cell(30, 30), Cell(34, 30))
      assertTrue(kinds(five) == "跑跑", kinds(four) == "跑走", five.forall(_.dir == Dir.Right))
    },
    test("斜向、折线方向的目标：拐弯少，一路跑，至多两下走") {
      // 以前同样长的路常是「斜、直、斜、直」交替，一路只能走
      val cases = for dx <- -9 to 9; dy <- -9 to 9 if math.max(dx.abs, dy.abs) >= 2 yield Cell(30 + dx, 30 + dy)
      val bad = cases.flatMap { t =>
        val ss    = chase(open, Cell(30, 30), t)
        val steps = math.max((t.x - 30).abs, (t.y - 30).abs) - 1
        // 最少要迈几下：每段直线要 ceil(长/2) 下，最多两段（斜段 + 直段）
        val dx = (t.x - 30).abs; val dy = (t.y - 30).abs
        val diag = math.min(dx, dy); val straight = math.max(dx, dy) - diag - 1
        val least = if diag == 0 || straight <= 0 then (steps + 1) / 2 else (diag + 1) / 2 + (straight + 1) / 2
        val walked = ss.count(!_.run)
        Option.when(ss.size > least || walked > 2)(s"$t：${kinds(ss)}（至少 $least 下）")
      }
      assertTrue(bad.isEmpty)
    },
    test("隔着墙：绕过去，路不比最短路长，绕的路上也跑") {
      // 目标正右方 8 格，中间一堵竖墙（y 25..35）
      val wall   = (25 to 35).map(Cell(34, _)).toSet
      val ground = walls(wall)
      val ss     = chase(ground, Cell(30, 30), Cell(38, 30))
      val end    = ss.foldLeft(Cell(30, 30))((c, s) => c.step(s.dir, if s.run then 2 else 1))
      val path   = Path.find(ground, Cell(30, 30), Cell(38, 30), 3000, adjacent = true)
      assertTrue(
        end.chebyshev(Cell(38, 30)) == 1,
        path.map(_.size) == bfs(ground, Cell(30, 30), _.chebyshev(Cell(38, 30)) == 1),
        ss.count(_.run) > ss.count(!_.run)
      )
    },
    test("挑直路不让路变长：随机障碍地图上和宽度优先的最短步数一样") {
      val rng = new scala.util.Random(1622)
      val bad = (1 to 200).flatMap { i =>
        val wall   = Iterator.continually(Cell(rng.nextInt(size), rng.nextInt(size))).take(900).toSet
        val ground = walls(wall)
        val from   = Iterator.continually(Cell(rng.nextInt(size), rng.nextInt(size))).find(ground).get
        val to     = Cell(rng.nextInt(size), rng.nextInt(size))
        val got    = Path.find(ground, from, to, 100_000, adjacent = true).filter(p => p.foldLeft(from)(_.step(_)).chebyshev(to) == 1)
        val want   = bfs(c => ground(c) && c != to, from, _.chebyshev(to) == 1)
        Option.when(got.map(_.size) != want)(s"#$i $from→$to：A* ${got.map(_.size)}，最短 $want")
      }
      assertTrue(bad.isEmpty)
    }
  )
