package mir.world

import mir.core.*
import mir.data.{Span, Strike}
import mir.rules.{BotTactics, CastScore, Pace, SpellRules}
import mir.tuning.{BotParams, BotPlay, Percent}
import scala.collection.mutable

/**
 * 走位打分（#1853，用户 12-09 16:26 定阶段 3「走位进打分：靠近、拉开到施法距离、躲到靠山、绕开火墙」，代替 #1716 的「躲近战」招）：
 * 法师道士有目标、在施法距离内时，把「留在原地」和走一格、跑一步能到的每个格子比分，只看这几步，不做全图搜索。
 *
 *   一个站位的分 = 站到那里后能放的最好一招（CastScore.top，挪步耽误的出手时间按施法间隔折掉）
 *                 − 那里预计挨的打（贴身的敌人、敲我的火墙）× safetyPct % × 自己的价值（worthAlly + 正在挨打的 peril）
 *
 * 挨的打和招的分是同一把尺子（CastScore.stake：价值 × 占血上限的多少）；算的时段是一个施法间隔（horizon）。
 *  - 近战的威胁（Menace）：dodgeFrom 职业、dodgeHitMs 内打过我或正盯着我的敌人，和盯着我打的近战怪（宝宝）。
 *    它走到能打我的地方（dodgeNear 格内，或一条直线上 dodgeLine 格内）要走几格（找路，挡路的人和宝宝要绕开），
 *    按它走一格多久折成时间，这个施法间隔剩下的时间按它出手快慢算挨几下，每下按它的攻击减我的防估。
 *  - 火墙：站在敲我的火墙上，一个施法间隔里按火墙跳的快慢算挨几跳；走进去当下还要先挨一跳。
 * 于是「拉开」（离开够得着我的范围）、「躲到靠山」（让敌人得绕过同伴、宝宝才够得着）、「绕开火墙」、
 * 「靠近」（走近了才放得出更好的招，如火墙、地狱雷光、流星砸到更多人）都是同一个分算出来的，不各写一条规矩。
 * safetyPct 为 0（标准列，#1562「不退步不躲火墙」）时挨打不算分，只为放更好的招靠近。
 *
 * 硬规矩（不打分）：不出施法距离（「拉开到施法距离」）、不出挑目标策略给的圈（守点的警戒圈，Targeting.arena；已在圈外只许往里）、
 * 走得了的格子（人机不进安全区、不踩传送点）；挪过一步后 dodgeGapMs 内不再挪（中间照常出手，防止一直跑不出手）。
 */
private[world] object BotSteps:

  /** 一步：朝 dir 走一格或跑两格，到 to */
  final case class Hop(dir: Dir, run: Boolean, to: Cell)

  /** 这一步看着像为了什么（只给日志、测试看；挑哪一步只看分） */
  enum Why(val label: String):
    case Stay    extends Why("原地")
    case OffFire extends Why("绕火")
    case Cover   extends Why("靠山")
    case Back    extends Why("拉开")
    case Close   extends Why("靠近")
    case Shift   extends Why("挪步")

  /**
   * 一个站位：cast 站到那里后最好一招的分（已按耽误的时间折过），harm 那里预计挨的打折成的分；
   * mates 离最近的同伴（组里别的人、自己的宝宝）几格，分一样时靠同伴近的好（躲在同伴身边，敌人追过来同伴打得着）
   */
  final case class Spot(why: Why, hop: Option[Hop], to: Cell, cast: Long, harm: Long, mates: Int):
    def score: Long = cast - harm

  /** 比过的全部站位：stay 留在原地，moves 能挪去的；best 分最高的，一样高不挪，再一样挑离同伴近的、走的（少跑） */
  final case class Verdict(stay: Spot, moves: Vector[Spot]):
    def best: Spot =
      moves.filter(_.score > stay.score).minByOption(s => (-s.score, s.mates, s.hop.exists(_.run))).getOrElse(stay)

  /**
   * 会追着我近战的一个敌人：站在 at，near / line 是它够得着我多远（贴身格数、直线格数），一步走 stride 格、要 stepMs（人跑一步两格，怪走一格），
   * hitMs 出手间隔，dmg 一下预计打掉我多少血
   */
  final case class Menace(id: ActorId, at: Cell, near: Int, line: Int, stride: Int, stepMs: Int, hitMs: Int, dmg: Int)

  /**
   * 比一次：p 打 tg（施法距离内），出招池 plays、局面 board、价值 value（自己的 peril），圈 anchor。
   * 返回原地和每个能挪去的格子的分。
   */
  def weigh(w: World, p: Player, tg: Actor, plays: Seq[BotPlay], board: BotAi.BotBoard, value: Valuer, anchor: Option[(Cell, Int)], mates: Seq[Cell])(using
      t: BotTactics,
      aim: Targeting
  ): Verdict =
    val here    = p.cell
    val safety  = BotParams.safety(p.job).fold(0)(t(_))
    val horizon = math.max(1, p.stats.spellInterval).toLong
    val readyIn = math.max(0L, math.max(p.busyUntil - w.now, p.spellUntil - w.now))
    val hops    = reachable(w, p, here, tg, anchor)
    val ends    = (here +: hops.map(_.to)).toSet
    val threats = if safety > 0 then menaces(w, p) else Vector.empty
    val burns   = if safety > 0 then fires(w, p) else Map.empty[Cell, Int]
    val roads   = threats.map(m => m -> distances(w, p, m, ends, horizon)).toMap
    val worth   = t(BotParams.worthAlly).toLong + value.peril(p)

    // 一个施法间隔里站在 c 预计挨掉的血：近战每个威胁走到够得着我后剩下的时间按出手间隔算几下；火墙按跳的快慢，走进去先挨一跳
    def bruise(c: Cell, entering: Boolean): Long =
      val melee = threats.map { m =>
        val wait = reachMs(m, c, roads(m))
        if wait >= horizon then 0L else m.dmg.toLong * (horizon - wait) / math.max(1, m.hitMs)
      }.sum
      val fire = burns.get(c).fold(0L)(d => d.toLong * horizon / math.max(1, SpellRules.FireWallTickMs) + (if entering then d else 0))
      melee + fire
    def harm(c: Cell, entering: Boolean): Long =
      if safety == 0 then 0L else CastScore.stake(worth, bruise(c, entering) * safety / Percent.Whole, p.maxHp)
    def cast(c: Cell, delay: Long): Long = CastScore.top(plays, board, CastScore.Stance(c, board.readyWithin(_, delay)))

    def near(c: Cell) = mates.map(_.chebyshev(c)).minOption.getOrElse(0)

    val stay = Spot(Why.Stay, None, here, cast(here, readyIn), harm(here, entering = false), near(here))
    // 此刻就放得出招、身边又没威胁、一步之内也没火墙时不比（挪步只会耽误出手，省得每次想事情都算十几个格子）
    val calm  = readyIn == 0 && stay.cast > 0 && threats.isEmpty && !ends.exists(burns.contains)
    val moves = if calm then Vector.empty else hops.map { h =>
      val delay = math.max(readyIn, stepMs(p, h.run))
      // 挪步耽误的出手时间（原地本来也要等 readyIn）按施法间隔折掉
      val lost  = delay - readyIn
      val c     = cast(h.to, delay) * math.max(0L, horizon - lost) / horizon
      val hurt  = harm(h.to, entering = true)
      Spot(why(here, h.to, tg, threats, burns, stay.harm, hurt, w), Some(h), h.to, c, hurt, near(h.to))
    }
    Verdict(stay, moves)

  /** 走一格或跑一步能到、走得过去、不出施法距离和圈的格子（已经在圈外的只许不比现在离中心远） */
  private def reachable(w: World, p: Player, here: Cell, tg: Actor, anchor: Option[(Cell, Int)]): Vector[Hop] =
    def inside(c: Cell) = anchor.forall((at, r) => at.chebyshev(c) <= math.max(r, at.chebyshev(here)))
    for
      d   <- Dir.values.toVector
      run <- Vector(false, true)
      first = here.step(d)
      path  = if run then Vector(first, first.step(d)) else Vector(first)
      if path.forall(BotAi.walkable(w, p))
      to = path.last
      if to.chebyshev(tg.cell) <= SpellRules.CastRange && inside(to)
    yield Hop(d, run, to)

  /** 人机走一步（跑是两格）多久：档表另写了走跑快慢的照它，减速了拉长（同 Placement.move） */
  private def stepMs(p: Player, run: Boolean): Long =
    val base = p match
      case b: Bot => b.gait.fold(if run then Pace.RunMs else Pace.WalkMs)(g => if run then g.runMs else g.walkMs)
      case _      => if run then Pace.RunMs else Pace.WalkMs
    Pace.stepMs(base, p.statuses.has(StatusKind.Slowed)).toLong

  /** 一步看着像为了什么（日志用）：出火 → 靠山（有人挡在我和威胁中间、挨的打少了）→ 拉开（挨的打少了）→ 靠近目标 → 挪步 */
  private def why(here: Cell, to: Cell, tg: Actor, threats: Vector[Menace], burns: Map[Cell, Int], hurtHere: Long, hurtThere: Long, w: World): Why =
    // 从 to 朝威胁那边的一格有人或宝宝站着
    def screened = threats.nonEmpty && threats.forall { m =>
      val front = to.step(to.dirTo(m.at))
      front != here && w.grid.occupants(front).exists(_.id != m.id)
    }
    if burns.contains(here) && !burns.contains(to) then Why.OffFire
    else if hurtThere < hurtHere && screened then Why.Cover
    else if hurtThere < hurtHere then Why.Back
    else if to.chebyshev(tg.cell) < here.chebyshev(tg.cell) then Why.Close
    else Why.Shift

  // ---------------- 威胁 ----------------

  private def mean(s: Span): Int =
    val ends = Seq(s.lo, s.hi)
    ends.sum / ends.size

  /** 走一步几格（跑一次两格） */
  private def cells(run: Boolean): Int = if run then 2 else 1

  private def inLine(a: Cell, b: Cell): Boolean =
    val dx = b.x - a.x
    val dy = b.y - a.y
    dx == 0 || dy == 0 || math.abs(dx) == math.abs(dy)

  /**
   * 会追着我近战的：dodgeFrom 职业的敌人（角色，dodgeHitMs 内打过我或正盯着我打），和正把我当目标、贴身打的敌方怪（宝宝；钉在原地的不算）。
   * 远程打我的不算：挪一两格躲不开。
   */
  private def menaces(w: World, p: Player)(using t: BotTactics, aim: Targeting): Vector[Menace] =
    val jobs   = t(BotParams.dodgeFrom).toSet
    val hitter = p.hitBy.filter(g => w.now - g.at <= t(BotParams.dodgeHitMs)).map(_.by)
    // 真人和人机都算（玩家雇的战士雇佣兵追着卧龙法师砍也是贴身的威胁）
    val people = w.characters.filter { q =>
      q.id != p.id && jobs(q.job) && aim.foe(w, p, q) && (hitter.contains(q.id) || q.foe(w.now).contains(p.id))
    }.map { q =>
      val run = q match
        case b: Bot => b.gait.fold(Pace.RunMs)(_.runMs)
        case _      => Pace.RunMs
      Menace(q.id, q.cell, t(BotParams.dodgeNear), t(BotParams.dodgeLine), cells(run = true), run, Pace.hitBusyMs(q.stats.hitInterval), math.max(0, mean(q.stats.dc) - mean(p.ac)))
    }
    val beasts = w.monsters.filter(m => !m.dead && w.present(m) && m.target.contains(p.id) && !m.defn.behavior.rooted && aim.foe(w, p, m)).flatMap { m =>
      val guard = m.defn.behavior.strike match
        case Strike.Melee | Strike.Split(_) => Some(p.ac)
        case Strike.Magic | Strike.Gas      => Some(p.mac)
        case _                              => None
      guard.map(g => Menace(m.id, m.cell, 1, 0, cells(run = false), m.walkInterval, m.attackInterval, math.max(0, mean(m.dc) - mean(g))))
    }
    (people ++ beasts).toVector

  /** 敲我的火墙：格子 → 一跳预计打掉我多少血（按我的魔防减） */
  private[world] def fires(w: World, p: Player): Map[Cell, Int] =
    w.activeFields.iterator.flatMap { f =>
      f.effect match
        case FieldEffect.Fire(owner, dmg) if owner != p.id && w.actor(owner).exists(o => w.isEnemy(o, p)) =>
          Some(f.cell -> math.max(0, dmg - mean(p.mac)))
        case _ => None
    }.toMap

  /**
   * m 走到 ends 里各格要几格（找路：地形走得过去、没有别人站着；我和它自己站的格子不算挡，ends 本身也能进），
   * 只搜到一个施法间隔里走得到的远近，搜不到的不在结果里
   */
  private def distances(w: World, p: Player, m: Menace, ends: Set[Cell], horizon: Long): Map[Cell, Int] =
    val depth = (horizon / math.max(1, m.stepMs)).toInt * m.stride + m.near + m.stride
    def open(c: Cell) =
      w.terrain.walkable(c) && (ends(c) || w.grid.occupants(c).forall(a => a.id == p.id || a.id == m.id))
    val seen  = mutable.HashMap(m.at -> 0)
    val queue = mutable.Queue(m.at)
    while queue.nonEmpty do
      val c = queue.dequeue()
      val d = seen(c)
      if d < depth then
        Dir.values.foreach { dir =>
          val n = c.step(dir)
          if !seen.contains(n) && open(n) then
            seen(n) = d + 1
            queue.enqueue(n)
        }
    ends.flatMap(c => seen.get(c).map(c -> _)).toMap

  /** m 要多久才打得到站在 c 的我：已经够得着为 0；否则要走到离 c 还差 near 格，按它一步走几格、一步多久算（差一格也得迈一整步）；走不到为很久 */
  private def reachMs(m: Menace, c: Cell, road: Map[Cell, Int]): Long =
    val d = m.at.chebyshev(c)
    if d <= m.near || (m.line > 0 && d <= m.line && inLine(m.at, c)) then 0L
    else road.get(c).fold(Long.MaxValue) { cells =>
      val walk = math.max(1, cells - m.near)
      ((walk + m.stride - 1) / m.stride).toLong * m.stepMs
    }
