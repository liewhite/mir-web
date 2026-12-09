package mir.world

import mir.core.*
import mir.data.{Span, Strike}
import mir.rules.{BotTactics, CastScore, Hp, Pace, Rules, Score, SpellRules, Worth}
import mir.tuning.{BotParams, BotPlay, MonsterAiParams, Percent, PoolMove, Tuning}
import scala.collection.mutable

/**
 * 走位打分（#1853，用户 12-09 16:26 定阶段 3「走位进打分：靠近、拉开到施法距离、躲到靠山、绕开火墙」，代替 #1716 的「躲近战」招）：
 * 法师道士有目标、在施法距离内时，把「留在原地」和走一格、跑一步能到的每个格子比分，只看这几步，不做全图搜索。
 *
 *   一个站位的分 = 站到那里后能放的最好一招（CastScore.top，挪步耽误的出手时间按施法间隔折掉）
 *                 − 那里预计挨的打（贴身的敌人、敲我的火墙）× safetyPct % × 自己的价值 worthAlly
 *                   （正在挨打不另加：谁在打我方只用来挑目标，用户 12-09 #1860 定）
 *
 * 挨的打和招的分是同一把尺子（CastScore.stake：价值 × 占血上限的多少）；算的时段是一个施法间隔（horizon）。
 *  - 近战的威胁（Menace）：dodgeFrom 职业、dodgeHitMs 内打过我或正盯着我的敌人，和盯着我打的近战怪（宝宝）。
 *    它走到能打我的地方（dodgeNear 格内，或一条直线上 dodgeLine 格内）要走几格（找路，挡路的人和宝宝要绕开），
 *    按它走一格多久折成时间（减速了的慢），这个施法间隔剩下的时间按它出手快慢算挨几下，每下按它的攻击减我的防估
 *    （物理打减防御、魔法打减魔防、教主类半物理半魔法各算各的、神兽喷吐算前方两格的魔法；我开着魔法盾再按盾挡掉的算，#1860）。
 *  - 火墙：站在敲我的火墙上，一个施法间隔里按火墙跳的快慢算挨几跳；走进去当下还要先挨一跳。
 * 于是「拉开」（离开够得着我的范围）、「躲到靠山」（让敌人得绕过同伴、宝宝才够得着）、「绕开火墙」、
 * 「靠近」（走近了才放得出更好的招，如火墙、地狱雷光、流星砸到更多人）都是同一个分算出来的，不各写一条规矩。
 * safetyPct 为 0（标准列，#1562「不退步不躲火墙」）时挨打不算分，只在原地没招可放时才为放得出招靠近（#1860：以前每放一招都完整比一遍站位）。
 * 原地和挪步用同一个口径：原地也按挪步的等待时长和折扣算一遍（等冷却好了再放），取高的，冷却快好时不无故挪步（#1860）。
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
  final case class Spot(why: Why, hop: Option[Hop], to: Cell, cast: Score, harm: Score, mates: Int):
    def score: Score = cast - harm

  /** 比过的全部站位：stay 留在原地，moves 能挪去的；best 分最高的，一样高不挪，再一样挑离同伴近的、走的（少跑） */
  final case class Verdict(stay: Spot, moves: Vector[Spot]):
    def best: Spot =
      moves.filter(_.score > stay.score).minByOption(s => (-s.score.value, s.mates, s.hop.exists(_.run))).getOrElse(stay)

  /**
   * 会追着我近战的一个敌人：站在 at，near / line 是它够得着我多远（贴身格数、直线格数），一步走 stride 格、要 stepMs（人跑一步两格，怪走一格），
   * hitMs 出手间隔，dmg 一下预计打掉我多少血
   */
  final case class Menace(id: ActorId, at: Cell, near: Int, line: Int, stride: Int, stepMs: Int, hitMs: Int, dmg: Int)

  /**
   * 走位打分要的全部数（weigh 从世界里取好，judge 只做算术；#1861 拆开，测试不用起整个 World）：
   *  - here 站的格子、target 目标的格子、hops 能挪去的；
   *  - safety 挨打算几成（safetyPct，0 = 不管挨打）、horizon 一个施法间隔多长、readyIn 还要等多久才能出手、stepMs 走（false）/ 跑（true）一步多久；
   *  - threats 近战的威胁和 roads 它们走到各个落脚格要几格（走不到的不在里面）、burns 敲我的火墙格 → 一跳打掉我多少血；
   *  - worth 自己的价值、maxHp 自己的血上限（挨的打折成分，和招同一把尺子）；
   *  - mates 同伴站的格子；screened(to) 站到 to 后朝每个威胁那边的一格有人或宝宝挡着（只给日志的 Why 用）
   */
  final case class Field(
      here: Cell,
      target: Cell,
      hops: Vector[Hop],
      safety: Int,
      horizon: Long,
      readyIn: Long,
      stepMs: Boolean => Long,
      threats: Vector[Menace],
      roads: Map[ActorId, Map[Cell, Int]],
      burns: Map[Cell, Int],
      worth: Worth,
      maxHp: Int,
      mates: Seq[Cell],
      screened: Cell => Boolean
  )

  /**
   * 比一次：p 打 tg（施法距离内），出招池 plays、局面 board，圈 anchor。
   * 返回原地和每个能挪去的格子的分。
   */
  def weigh(w: World, p: Player, tg: Actor, plays: Seq[BotPlay[PoolMove]], board: BotAi.BotBoard, anchor: Option[(Cell, Int)], mates: Seq[Cell])(using
      t: BotTactics,
      aim: Targeting
  ): Verdict =
    val here    = p.cell
    val safety  = BotParams.safety(p.job).fold(0)(t(_))
    val horizon = math.max(1, p.stats.spellInterval).toLong
    val hops    = reachable(w, p, here, tg, anchor)
    val ends    = (here +: hops.map(_.to)).toSet
    val threats = if safety > 0 then menaces(w, p) else Vector.empty
    // 从 to 朝威胁那边的一格有人或宝宝站着
    def screened(to: Cell) = threats.nonEmpty && threats.forall { m =>
      val front = to.step(to.dirTo(m.at))
      front != here && w.grid.occupants(front).exists(_.id != m.id)
    }
    val field = Field(
      here = here,
      target = tg.cell,
      hops = hops,
      safety = safety,
      horizon = horizon,
      readyIn = math.max(0L, math.max(p.busyUntil - w.now, p.spellUntil - w.now)),
      stepMs = run => w.grid.stepMs(p, run).toLong,
      threats = threats,
      roads = threats.map(m => m.id -> distances(w, p, m, ends, horizon)).toMap,
      burns = if safety > 0 then fires(w, p) else Map.empty,
      worth = Worth(t(BotParams.worthAlly)),
      maxHp = p.maxHp,
      mates = mates,
      screened = screened
    )
    judge(field, (c, delay) => CastScore.top(plays, board, CastScore.Stance(c, board.readyWithin(_, delay))))

  /**
   * 走位打分的算术（纯计算）：cast(c, delay) 是等 delay 毫秒后站在 c 能放的最好一招的分。
   *
   *   一个站位的分 = 站到那里后能放的最好一招（挪步耽误的出手时间按施法间隔折掉）− 那里预计挨的打 × safety% × 自己的价值
   */
  def judge(f: Field, cast: (Cell, Long) => Score): Verdict =
    import f.*
    // 一个施法间隔里站在 c 预计挨掉的血：近战每个威胁走到够得着我后剩下的时间按出手间隔算几下；火墙按跳的快慢，走进去先挨一跳
    def bruise(c: Cell, entering: Boolean): Long =
      val melee = threats.map { m =>
        val wait = reachMs(m, c, roads.getOrElse(m.id, Map.empty))
        if wait >= horizon then 0L else m.dmg.toLong * (horizon - wait) / math.max(1, m.hitMs)
      }.sum
      val fire = burns.get(c).fold(0L)(d => d.toLong * horizon / math.max(1, SpellRules.FireWallTickMs) + (if entering then d else 0))
      melee + fire
    def harm(c: Cell, entering: Boolean): Score =
      if safety == 0 then Score.zero else CastScore.stake(worth, Hp(bruise(c, entering) * safety / Percent.Whole), maxHp)

    def near(c: Cell) = mates.map(_.chebyshev(c)).minOption.getOrElse(0)

    // 等 delay 毫秒后在 c 能放的最好一招，耽误的出手时间（本来就要等 readyIn）按施法间隔折掉
    def waited(c: Cell, delay: Long): Score = cast(c, delay) * math.max(0L, horizon - (delay - readyIn)) / horizon
    def delayOf(run: Boolean): Long         = math.max(readyIn, stepMs(run))
    // 原地：此刻能放的，和等挪步那么久再放的（同样的折扣）取高的（#1860 口径一致）
    val stayCast = (cast(here, readyIn) +: hops.map(h => delayOf(h.run)).distinct.map(waited(here, _))).max
    val stay = Spot(Why.Stay, None, here, stayCast, harm(here, entering = false), near(here))
    // 不比的时候（挪步只会耽误出手，省得每次想事情都算十几个格子）：
    //  - 不管挨打（safetyPct 0）：原地有招可放；
    //  - 管挨打：此刻就放得出招、身边又没威胁、一步之内也没火墙
    val ends = here +: hops.map(_.to)
    val calm =
      if safety == 0 then stay.cast > Score.zero
      else readyIn == 0 && stay.cast > Score.zero && threats.isEmpty && !ends.exists(burns.contains)
    val moves = if calm then Vector.empty else hops.map { h =>
      val c    = waited(h.to, delayOf(h.run))
      val hurt = harm(h.to, entering = true)
      Spot(why(f, h.to, stay.harm, hurt), Some(h), h.to, c, hurt, near(h.to))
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

  /** 一步看着像为了什么（日志用）：出火 → 靠山（有人挡在我和威胁中间、挨的打少了）→ 拉开（挨的打少了）→ 靠近目标 → 挪步 */
  private def why(f: Field, to: Cell, hurtHere: Score, hurtThere: Score): Why =
    if f.burns.contains(f.here) && !f.burns.contains(to) then Why.OffFire
    else if hurtThere < hurtHere && f.screened(to) then Why.Cover
    else if hurtThere < hurtHere then Why.Back
    else if to.chebyshev(f.target) < f.here.chebyshev(f.target) then Why.Close
    else Why.Shift

  // ---------------- 威胁 ----------------

  /** 攻击、防御上下限的平均 */
  private def mean(s: Span): Int =
    val ends = Seq(s.lo, s.hi)
    ends.sum / ends.size

  /** 走一步几格（跑一次两格） */
  private def cells(run: Boolean): Int = if run then 2 else 1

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
      Menace(q.id, q.cell, t(BotParams.dodgeNear), t(BotParams.dodgeLine), cells(run = true), w.grid.stepMs(q, run = true),
        Pace.hitBusyMs(q.stats.hitInterval), blow(p, mean(q.stats.dc), 0))
    }
    val beasts = w.monsters.filter(m => !m.dead && w.present(m) && m.target.contains(p.id) && !m.defn.behavior.rooted && aim.foe(w, p, m)).flatMap { m =>
      val power = mean(m.dc)
      // 够得着多远（贴身、直线）和一下的物理、魔法两部分（同 MonsterAi.attack 的算法）
      val reach = m.defn.behavior.strike match
        case Strike.Melee            => Some((0, power, 0))
        case Strike.Split(ratio)     =>
          val ph = math.round(power * ratio).toInt
          Some((0, ph, power - ph))
        case Strike.Magic | Strike.Gas => Some((0, 0, power))
        case Strike.Spit(_)          => Some((Tuning.current.monsterAi(MonsterAiParams.spitReach), 0, power))
        case _                       => None
      // 怪走一格的节奏是走路间隔（MonsterAi.stepToward 走完忙到 walkInterval）
      reach.map((line, phys, magic) => Menace(m.id, m.cell, 1, line, cells(run = false), m.walkInterval, m.attackInterval, blow(p, phys, magic)))
    }
    (people ++ beasts).toVector

  /** 一下打到 p 预计掉多少血：物理部分减防御、魔法部分减魔防（Rules.afterArmor / afterMagicArmor 取两头平均），开着魔法盾再按盾挡掉的算（同 Vitals.shield） */
  private def blow(p: Player, phys: Int, magic: Int): Int =
    val raw = (if phys > 0 then CastScore.mean(Rules.afterArmor(phys, p.ac)) else 0) +
      (if magic > 0 then CastScore.mean(Rules.afterMagicArmor(magic, p.mac)) else 0)
    p.statuses.find { case s: Status.Shielded => s }.fold(raw)(s => SpellRules.shieldHit(s.level, s.absorbed, raw).taken)

  /** 敲我的火墙（挑目标策略认的敌人放的）：格子 → 一跳预计打掉我多少血（按我的魔防、魔法盾减） */
  private[world] def fires(w: World, p: Player)(using aim: Targeting): Map[Cell, Int] =
    w.activeFields.iterator.flatMap { f =>
      f.effect match
        case FieldEffect.Fire(owner, dmg) if owner != p.id && w.actor(owner).exists(aim.foe(w, p, _)) =>
          Some(f.cell -> blow(p, 0, dmg))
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
    if d <= m.near || (m.line > 0 && d <= m.line && m.at.aligned(c)) then 0L
    else road.get(c).fold(Long.MaxValue) { cells =>
      val walk = math.max(1, cells - m.near)
      ((walk + m.stride - 1) / m.stride).toLong * m.stepMs
    }
