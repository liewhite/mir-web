package mir.terrain

import mir.core.{Cell, Dir}

import scala.collection.mutable

/** 地形：哪些格能走、哪些格挡魔法和弓箭。不看谁站在上面（占位归世界管）。 */
trait Terrain:
  def width: Int
  def height: Int
  def walkable(c: Cell): Boolean
  def flyable(c: Cell): Boolean

  final def inside(c: Cell): Boolean = c.x >= 0 && c.y >= 0 && c.x < width && c.y < height

object Terrain:
  /** 按格子标记建：1 = 不可走，2 = 不可飞（行优先 i = y*w + x）。 */
  def fromFlags(width: Int, height: Int, flags: Array[Byte]): Terrain =
    require(flags.length == width * height, s"地形标记数 ${flags.length} ≠ $width×$height")
    Grid(width, height, flags.clone())

  /** 全部可走的空地（测试用）。 */
  def open(width: Int, height: Int): Terrain = Grid(width, height, new Array[Byte](width * height))

  /**
   * 解析 assets/map/<asset>.bin（tools/build_assets.py write_map_bin）：
   * "M176"、宽、高（u16 小端），然后 w×h 字节的格子标记，后面是绘制用的数据（这里不用）。
   */
  def parseBin(bytes: Array[Byte]): Either[String, Terrain] =
    def u16(at: Int): Int = (bytes(at) & 0xff) | ((bytes(at + 1) & 0xff) << 8)
    if bytes.length < 8 || new String(bytes.take(4), "US-ASCII") != "M176" then Left("地图文件格式不对（开头不是 M176）")
    else
      val w = u16(4)
      val h = u16(6)
      if bytes.length < 8 + w * h then Left(s"地图文件太短：$w×$h 需要至少 ${8 + w * h} 字节，只有 ${bytes.length}")
      else Right(Grid(w, h, bytes.slice(8, 8 + w * h)))

  private final class Grid(val width: Int, val height: Int, flags: Array[Byte]) extends Terrain:
    private def flag(c: Cell): Int = flags(c.y * width + c.x) & 0xff
    def walkable(c: Cell): Boolean = inside(c) && (flag(c) & 1) == 0
    def flyable(c: Cell): Boolean  = inside(c) && (flag(c) & 2) == 0

/**
 * 八方向 A* 寻路（怪物追人绕障碍、玩家自动走到物品或目标旁）。
 * 一样短的路里挑拐弯少的、拐弯少的一样多再挑开头直行长的（#1622）：路的前两步同向才能跑（Stride），
 * 不挑的话常给出「斜、直、斜、直」交替的路，一路只能走。按格记最好的一条（不按格 × 来向），是近似，不影响路最短。
 */
object Path:
  /** 到这格的代价，按字典序比：步数、拐弯数、开头直行的步数（越长越好，所以取负）。 */
  private final case class Cost(steps: Int, turns: Int, lead: Int)
  private given Ordering[Cost] = Ordering.by(c => (c.steps, c.turns, -c.lead))

  /** dir：走进这格的方向（起点没有） */
  private final case class Node(cell: Cell, cost: Cost, f: Int, dir: Option[Dir], parent: Option[Node]):
    /** 再朝 d 迈一步的代价 */
    def next(d: Dir): Cost =
      val turn = dir.exists(_ != d)
      val lead = if cost.turns == 0 && !turn then cost.lead + 1 else cost.lead
      Cost(cost.steps + 1, if turn then cost.turns + 1 else cost.turns, lead)

  /** 一次搜索的结果：到了的终点（没到为 None），和搜过的离终点最近的一格。 */
  private final case class Search(found: Option[Node], closest: Node)

  /**
   * 从 from 到 to 的方向序列；到不了就走到最接近的位置；一步也走不了为 None。
   * adjacent：走到 to 旁边一格就停（to 本身被占也行）；已经站在 to 上（人穿怪站到怪身上，#1240）就挑旁边一格走开。
   * maxNodes 限制搜索量。
   */
  def find(canEnter: Cell => Boolean, from: Cell, to: Cell, maxNodes: Int, adjacent: Boolean): Option[List[Dir]] =
    if from == to && !adjacent then Some(Nil)
    else
      val goalDist = if adjacent then 1 else 0
      val s = search(c => canEnter(c) && !(adjacent && c == to), from, _.chebyshev(to) == goalDist, _.chebyshev(to), maxNodes)
      s.found.orElse(s.closest.parent.map(_ => s.closest)).map(unwind)

  /**
   * 走到第一个满足 isGoal 的格子：已经满足为 Some(Nil)，搜不到为 None（不像 find 那样退而走近）。
   * h 是到最近终点的步数下界（要不高估，才找得到最短路）。
   * maxSteps：路最长几步，已走步数加 h 超过它的不再往下搜（走不到的目标不至于把 maxNodes 搜满，#1860）。
   */
  def findAny(canEnter: Cell => Boolean, from: Cell, isGoal: Cell => Boolean, h: Cell => Int, maxNodes: Int, maxSteps: Int = Int.MaxValue): Option[List[Dir]] =
    search(canEnter, from, isGoal, h, maxNodes, maxSteps).found.map(unwind)

  private def search(canEnter: Cell => Boolean, from: Cell, isGoal: Cell => Boolean, h: Cell => Int, maxNodes: Int, maxSteps: Int = Int.MaxValue): Search =
    // 先挑估计总步数少的，一样少再挑拐弯少、开头直行长的，再挑走得远的（少搜浅处）；PriorityQueue 先出大的，所以取反
    val open    = mutable.PriorityQueue.empty[Node](using Ordering.by[Node, (Int, Int, Int, Int)](n => (n.f, n.cost.turns, -n.cost.lead, -n.cost.steps)).reverse)
    val zero    = Cost(0, 0, 0)
    val best    = mutable.HashMap(from -> zero)
    val start   = Node(from, zero, h(from), None, None)
    var closest = start
    var visited = 0
    var found   = Option.empty[Node]
    open.enqueue(start)
    while found.isEmpty && open.nonEmpty && visited < maxNodes do
      val cur = open.dequeue()
      // 后来又找到更好的路到这格，这一条已作废，不算搜过
      if best.get(cur.cell).contains(cur.cost) then
        visited += 1
        if isGoal(cur.cell) then found = Some(cur)
        else
          if h(cur.cell) < h(closest.cell) then closest = cur
          for dir <- Dir.values do
            val n    = cur.cell.step(dir)
            val cost = cur.next(dir)
            if canEnter(n) && cost.steps + h(n) <= maxSteps && best.get(n).forall(b => summon[Ordering[Cost]].lt(cost, b)) then
              best(n) = cost
              open.enqueue(Node(n, cost, cost.steps + h(n), Some(dir), Some(cur)))
    Search(found, closest)

  private def unwind(n: Node): List[Dir] =
    @annotation.tailrec
    def go(cur: Node, acc: List[Dir]): List[Dir] = cur.parent match
      case Some(p) => go(p, p.cell.dirTo(cur.cell) :: acc)
      case None    => acc
    go(n, Nil)

/**
 * 近身出刀能打多远（cells：八方向直线上最远第几格）：只打贴身的；开着刺杀剑术时贴身和隔一格直线都行（#1264）；
 * 逐日剑法蓄好了时一条直线到第 n 格（#1764）。
 */
enum Reach(val cells: Int):
  case Adjacent extends Reach(1)
  case Long     extends Reach(2)
  /** 逐日剑法蓄好了：贴身到第 n 格的直线（原版客户端 TargetInSkillSWordAttackRange） */
  case Line(n: Int) extends Reach(n)

object Reach:
  /**
   * 刺杀剑术学了且开着才算 Long（原版客户端 g_boCanLongHit + TargetInSwordLongAttackRange）；
   * 逐日剑法蓄好了（sunReach 是它打多远）且比刺杀远时是 Line。
   */
  def of(longHitOn: Boolean, knowsLongHit: Boolean, sunReach: Option[Int] = None): Reach =
    val sword = if longHitOn && knowsLongHit then Long else Adjacent
    sunReach.filter(_ > sword.cells).fold(sword)(Line(_))

/**
 * 近身打一个目标时的站位（服务端「按住攻击」和客户端攻击键共用，#1264）：
 * 站的地方能出刀就直接打，不为了刺杀退开或绕位；不能就走到最近的能出刀的格子停下。
 */
object MeleeReach:
  /**
   * 站在 from 能不能出刀打到 target。隔开的要在八方向直线上、不超过 reach.cells 格，且中间的格子是能走的地面——
   * 中间站着人或怪也行（这一刀前面那格也挨打），隔着墙不捅（原版刺杀、逐日不看墙，这里自动站位不站墙后）。
   */
  def canStrike(reach: Reach, from: Cell, target: Cell, ground: Cell => Boolean): Boolean =
    val d = from.chebyshev(target)
    d == 1 || (d > 1 && d <= reach.cells && from.aligned(target) && {
      val dir = from.dirTo(target)
      (1 until d).forall(i => ground(from.step(dir, i)))
    })

/**
 * 站在哪儿才打得到目标（#1861 收拢「走到能打到它的地方」：人机、玩家挂机、点怪走过去都用 Approach）。
 */
enum Striking:
  /** 出刀：站的格子能出刀打到目标（MeleeReach.canStrike，ground 是地形能走） */
  case Blade(reach: Reach, ground: Cell => Boolean)
  /** 放魔法：目标在 range 格内 */
  case Spell(range: Int)

  /** 站在 c 打得到 target */
  def from(c: Cell, target: Cell): Boolean = this match
    case Blade(reach, ground) => MeleeReach.canStrike(reach, c, target, ground)
    case Spell(range)         => c.chebyshev(target) <= range

  /** 站在 c 离能打到 target 的格子至少还差几步（不高估，寻路才找得到最短路）：也就是直着走的步数 */
  def gap(c: Cell, target: Cell): Int = math.max(0, c.chebyshev(target) - cells)

  private def cells: Int = this match
    case Blade(reach, _) => reach.cells
    case Spell(range)    => range

object Striking:
  /** 贴身一刀（人机法师道士走过去、看门狗强行走向目标） */
  val Beside: Striking = Blade(Reach.Adjacent, _ => true)

/**
 * 走到能打到目标的地方（#1861 收拢：以前人机兜底、人机绕火、人机走过去、挂机走去打怪各写一套）。canEnter 是能走进的格子（目标那格不进）。
 */
object Approach:
  /**
   * 真能走到（不像 toward 那样到不了就走近，那样会站在墙边）：已经打得到为 Some(Nil)，搜不到为 None。
   * maxSteps：路最长几步（挂机比直走多绕超过 huntDetourSteps 的不追，#1854）。
   */
  def exact(s: Striking, canEnter: Cell => Boolean, from: Cell, target: Cell, maxNodes: Int, maxSteps: Int = Int.MaxValue): Option[List[Dir]] =
    Path.findAny(c => canEnter(c) && c != target, from, s.from(_, target), s.gap(_, target), maxNodes, maxSteps)

  /** 真能走到能打到的地方（exact 有路，含已经打得到） */
  def reachable(s: Striking, canEnter: Cell => Boolean, from: Cell, target: Cell, maxNodes: Int): Boolean =
    s.from(from, target) || exact(s, canEnter, from, target, maxNodes).isDefined

  /**
   * 去打 target 的路，到不了就走近（人机兜底、亲手点怪）：贴身一刀同 Path.find(adjacent = true)；
   * 刺杀、逐日、放魔法走到最近的能打到的格子，那些格子都到不了时退回 Path.find 走近。
   */
  def toward(s: Striking, canEnter: Cell => Boolean, from: Cell, target: Cell, maxNodes: Int): Option[List[Dir]] =
    def close = Path.find(canEnter, from, target, maxNodes, adjacent = true)
    s match
      case Striking.Blade(Reach.Adjacent, _) => close
      case _                                 => exact(s, canEnter, from, target, maxNodes).filter(_.nonEmpty).orElse(close)

/**
 * 远程出手的视线（用户 11-28 要求弓箭手不隔墙射，原版 DualAxeMonster 不看墙）：
 * 从 from 到 to 的直线（Bresenham）经过的中间格都要是能走的地面，有一格是墙就挡住。两端本身不算；
 * 中间站着人或怪不挡。用「能走」而不用「能飞」判墙：有的地图（如 D2000）没标不能飞的格子，墙只标了不能走。
 */
object Sight:
  def clear(from: Cell, to: Cell, ground: Cell => Boolean): Boolean = between(from, to).forall(ground)

  /** 直线经过的中间格（不含两端）。 */
  def between(from: Cell, to: Cell): List[Cell] =
    val dx = math.abs(to.x - from.x)
    val dy = math.abs(to.y - from.y)
    val sx = Integer.signum(to.x - from.x)
    val sy = Integer.signum(to.y - from.y)
    val n  = math.max(dx, dy)
    // 沿长轴每步走 1 格，短轴按比例四舍五入
    (1 until n).toList.map { i =>
      if dx >= dy then Cell(from.x + sx * i, from.y + sy * math.round(i.toDouble * dy / dx).toInt)
      else Cell(from.x + sx * math.round(i.toDouble * dx / dy).toInt, from.y + sy * i)
    }
