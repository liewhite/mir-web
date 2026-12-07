package mir.world

import mir.core.*
import mir.rules.{BotTactics, SpellRules}
import mir.tuning.BotParams

/**
 * 人机分两层（#1714，用户 12-07：「人机通用逻辑上加一个组的逻辑，这样分层，而不是混在一起」）：
 *  - 个人打法层（BotAi）：挑目标、出招、喝药、兜底和看门狗、走位，所有人机都一样，只看「我自己 + 组层告诉我的」，不认识组；
 *  - 组层（Crew）：只管同伴是谁、警戒多大、守点还是游走、没目标时去哪。刷出、补齐、换表重刷、死了给什么是 Bots 的事，也不在个人层。
 * 组层的实现：Band（一组几个人：跟着组里第一个人走，站点上的组、测试里放的组）、Solo（单人：试炼房对手）、
 * Escort（跟着主人的人机：雇佣兵、跟着主人换图来的人机随从，#1710）、Pursue（追着一个人：赏金猎人，#1723）。要别的队形就加一种 Crew，不动 BotAi。
 * 打谁（挑目标策略 Targeting）和组层分开写：策略看风格那一列的 targeting，组层看人机怎么来的。但不是任意配都成立
 * （护主要有主人、追杀要有 mark、守点警戒要有警戒圈），哪种人机配哪种策略由引用人机档的表校验（站点、试炼房要守点警戒，
 * 雇佣要护主，悬赏要追杀，BotTermsSheet.aimError，#1737）。
 */
trait Crew:
  /** 警戒圈和叫帮手的范围 */
  def watch: Watch

  /** 警戒中心定在哪：守着一个点，还是跟着自己走 */
  def post: Post

  /** 加血、加防给谁（含自己；活着、在本图的） */
  def allies(me: Player): Vector[Player]

  /**
   * 靠山的人选（#1716 遛人，用户 12-07 定）：被近战贴身时可以绕着谁躲（不含自己；活着、在本图的）。
   * 这里只给「有没有人帮忙输出」，挑哪几个职业是风格那一列的 coverJobs（个人层 BotAi）。
   * 成队的（Band）：组里别的人；单人（Solo）、跟着主人的（Escort，用户这次没提，先不给）：没有。
   */
  def cover(me: Player): Vector[Player]

  /**
   * 替谁记仇（#1710）：这些人和他们的随从 30 秒内挨了谁的打，守点警戒就追打谁（可含自己；自己挨打不管写没写都记）。
   * 站点上的组：身边 help 格内同一边的人机；跟着主人的：主人（不替别的雇主的人机记仇）。
   */
  def comrades(w: World, me: Player): Vector[Player]

  /** 放下目标时怎么收队（#1710）：守点的追出警戒圈就瞬移回站点，巡逻的、跟着主人的不动（之后照 errand 走回去） */
  def disengage(w: World, me: Player)(using BotTactics): Unit

  /** 没目标时干什么（可能推进组里的进度，如巡逻走到下一个点） */
  def errand(w: World, me: Player)(using BotTactics): Errand

  /** 这组要追杀的人（#1723：赏金猎人是悬赏的目标，活着、在本图才算）；只有 Pursue 有。追杀策略（Hunt）看它 */
  def mark: Option[Player]

/**
 * 警戒中心（BotAi.watch）：
 *  - Fixed：守着 at（站点中心、试炼房的刷出点）；追出去放下目标时人在警戒圈外就瞬移回来（用户 12-03 #1593）；
 *  - Roving：跟着自己走，开打后定在开打那一刻站的地方（巡逻，#1593、#1626）。
 */
enum Post:
  case Fixed(at: Cell)
  case Roving

/** 没目标时干什么：走向一个格子、在 home 附近守着闲逛（离远了先走回去）、原地不动 */
enum Errand:
  case Goto(to: Cell)
  case Loiter(home: Cell)
  case Stay

/**
 * 警戒（#1593：站点上的组、试炼房共用一套，只是参数不同，见 BotAi.watch）：
 * 离警戒中心 guard 格内的敌人都打；自己或身边 help 格内的同一边人机挨打就记仇，打的人离警戒中心 chase 格以内都追（站在圈外放魔法也跑不掉）。
 */
final case class Watch(guard: Int, help: Int):
  /** 记仇的追多远：警戒范围 + 施法距离（用户 12-03 00:47 #1591 给卧龙山庄定的，#1593 通用） */
  def chase: Int = guard + SpellRules.CastRange

object Watch:
  /** 不守点警戒（警戒圈 0、不叫帮手）：雇佣兵（护主看 escortLeash）、赏金猎人（追杀不看警戒圈） */
  val Off: Watch = Watch(0, help = 0)

/**
 * 一组人机没目标时干什么（优先级低于打人，#1593；打谁由个人层 BotAi.watch 定）：
 *  - Hold：守着 post（站点中心、试炼房的刷出点），没目标回去闲逛，追出去放下目标后瞬移回来；
 *  - Patrol：沿 loop 一圈圈走（站点表的「路线」，中心 → 路线各点 → 原路折回，#1626），警戒中心跟着自己走，开打后定在开打的地方，
 *    追远了放下、回到路上接着走；
 *  - Roam：游荡（#1722 强盗）：在本图随便挑离自己 roamMinDist～roamMaxDist 格的一格走过去，到了（或走了 roamGiveUpMs 还没到）再挑；
 *    警戒中心同巡逻跟着自己走。
 */
enum BotOrder:
  case Hold(post: Cell, watch: Watch)
  case Patrol(loop: Vector[Cell], watch: Watch)
  case Roam(watch: Watch)

  def watch: Watch

/**
 * 按 BotOrder 守点或巡逻的组层（Band、Solo 共用）：领头的人守点闲逛或沿路线走，巡逻走到第几个点记在这里。
 * 换表改打法（reorder）：巡逻路线变了就从头走。
 */
sealed abstract class Formation(private var current: BotOrder) extends Crew:
  /** 巡逻走到 loop 的第几个点 */
  private var leg: Int = 0
  /** 游荡这一段要去的格子和挑它的时刻 */
  private var roamGoal: Option[(Cell, Millis)] = None

  def order: BotOrder = current

  def mark: Option[Player] = None

  def watch: Watch = current.watch

  def post: Post = current match
    case BotOrder.Hold(at, _)   => Post.Fixed(at)
    case BotOrder.Patrol(_, _)  => Post.Roving
    case BotOrder.Roam(_)       => Post.Roving

  /** 换表后改打法：巡逻的路线变了（或守点、巡逻互换）就从头走 */
  private[world] def reorder(order: BotOrder): Unit =
    if current != order then
      (current, order) match
        case (BotOrder.Patrol(was, _), BotOrder.Patrol(now, _)) if was == now => ()
        case (BotOrder.Roam(_), BotOrder.Roam(_))                             => ()
        case _ =>
          leg = 0
          roamGoal = None
      current = order

  /** 身边 help 格内、和我同一边的人机（含自己）：一个挨打大家一起记仇（#1591） */
  def comrades(w: World, me: Player): Vector[Player] =
    val help = watch.help
    w.characters.collect { case b: Bot if !b.dead && w.present(b) && b.cell.chebyshev(me.cell) <= help && b.allegiance == me.allegiance => b: Player }.toVector

  /** 守着的放下目标时人在警戒圈外就瞬移回站点（用户 12-03 #1593：慢慢走回去的几秒会被圈外的人白打），巡逻的接着走 */
  def disengage(w: World, me: Player)(using BotTactics): Unit = post match
    case Post.Fixed(home) if me.cell.chebyshev(home) > watch.guard => recall(w, me, home)
    case _                                                          => ()

  /** 瞬移回站点附近（连宝宝；找不到空地就留在原地，下次放下目标再试） */
  private def recall(w: World, p: Player, post: Cell)(using t: BotTactics): Unit =
    w.freeCellNear(post, t(BotParams.spawnSpread)).filter(BotAi.allowed(w, _)).foreach { c =>
      w.out.sound(p.cell, Sounds.spaceOut)
      w.grid.teleportActor(p, c)
      w.retinue.gather(p, c)
      w.out.sound(c, Sounds.spaceIn)
    }

  /** 领头的人没目标时：守着的回去闲逛；巡逻的走向下一个点，到了 waypointReach 格内就换下一个（这一下不走），一圈走完从头再来 */
  protected def lead(w: World, me: Player)(using t: BotTactics): Errand = current match
    case BotOrder.Patrol(loop, _) =>
      val next = loop(leg % loop.size)
      if me.cell.chebyshev(next) <= t(BotParams.waypointReach) then
        leg = (leg + 1) % loop.size
        Errand.Stay
      else Errand.Goto(next)
    case BotOrder.Hold(home, _) => Errand.Loiter(home)
    case BotOrder.Roam(_)       => roam(w, me)

  /**
   * 游荡：这一段的格子走到 waypointReach 格内、或走了 roamGiveUpMs 还没到（路不通、被堵），就重挑一格（这一下不走）；
   * 挑不到（四周都不能站）原地等下次再挑。
   */
  private def roam(w: World, me: Player)(using t: BotTactics): Errand =
    roamGoal.filter((to, since) => me.cell.chebyshev(to) > t(BotParams.waypointReach) && w.now - since < t(BotParams.roamGiveUpMs)) match
      case Some((to, _)) => Errand.Goto(to)
      case None =>
        roamGoal = Formation.roamPick(w, me.cell).map(_ -> w.now)
        Errand.Stay

object Formation:
  /** 游荡下一段去哪：离 from roamMinDist～roamMaxDist 格（切比雪夫距离）、能站、人机能去（安全区外、不是传送点）的随机一格，试 randomSpotTries 次 */
  private[world] def roamPick(w: World, from: Cell)(using t: BotTactics): Option[Cell] = BotAi.ringSpot(w, from, t(BotParams.roamMinDist), t(BotParams.roamMaxDist))

/**
 * 一组几个人（站点上的组等）：同伴是组里活着、在本图的人；组里第一个人领头（lead），其他人跟着他：
 * 离他超过 regroup 格就走回去，巡逻的离他超过 marchKeepUp 就追上去，否则原地。
 * members：组里此刻活着、在本图的人（含自己，先后照组的人机位），由 Bots 给。
 */
final class Band(initial: BotOrder, members: () => Vector[Player]) extends Formation(initial):
  def allies(me: Player): Vector[Player] = members()

  def cover(me: Player): Vector[Player] = members().filter(_.id != me.id)

  def errand(w: World, me: Player)(using t: BotTactics): Errand =
    members().headOption.filter(_.id != me.id) match
      case Some(leader) if me.cell.chebyshev(leader.cell) > t(BotParams.regroup) => Errand.Goto(leader.cell)
      case Some(leader) =>
        order match
          case BotOrder.Patrol(_, _) | BotOrder.Roam(_) if me.cell.chebyshev(leader.cell) > t(BotParams.marchKeepUp) => Errand.Goto(leader.cell)
          case _                                                                                            => Errand.Stay
      case None => lead(w, me)

/** 单人（试炼房对手）：同伴只有自己，自己领头 */
final class Solo(initial: BotOrder) extends Formation(initial):
  def allies(me: Player): Vector[Player] = Vector(me)

  def cover(me: Player): Vector[Player] = Vector.empty

  def errand(w: World, me: Player)(using BotTactics): Errand = lead(w, me)

/**
 * 跟着主人的人机（雇佣兵、跟着主人换图来的人机随从，#1710）：没目标时离主人超过 followNear 格就走过去，否则原地；
 * 主人不在本图（或死了）原地不动。同伴是自己和主人（用户 12-07 #1708：道士治愈自己和主人、不治宝宝）。
 * 警戒中心跟着自己走（配守点警戒策略时用 watch；护主策略不看它，看 escortLeash）。
 * leader：某个人机的主人此刻（按它的 master，活着、在本图的），由 Bots 给（#1738：主人只认 master 一处，组层不另存）。
 */
final class Escort(val watch: Watch, leader: Player => Option[Player]) extends Crew:
  def post: Post = Post.Roving

  def mark: Option[Player] = None

  def allies(me: Player): Vector[Player] = (me +: leader(me).toVector).distinctBy(_.id)

  /** 雇佣兵的靠山用户这次没提（#1716），先不给 */
  def cover(me: Player): Vector[Player] = Vector.empty

  /** 替主人记仇（连主人的随从），不替身边别的雇主的人机记 */
  def comrades(w: World, me: Player): Vector[Player] = leader(me).toVector

  /** 放下目标不瞬移：照 errand 走回主人身边（太远了由跟随拴绳 Retinue.leash 瞬移） */
  def disengage(w: World, me: Player)(using BotTactics): Unit = ()

  def errand(w: World, me: Player)(using t: BotTactics): Errand =
    leader(me).filter(m => me.cell.chebyshev(m.cell) > t(BotParams.followNear)).fold(Errand.Stay)(m => Errand.Goto(m.cell))

/**
 * 追着一个人的人机（赏金猎人，#1723）：同伴是追同一份悬赏的猎人（members，含自己），一起记仇、互相加血加防、躲近战时互为靠山；
 * 没目标时走向要追的人（target：活着、在本图的），他在安全区里就走到离他最近、进得去的地方等（人机进不了安全区，找路走到最近处）；
 * 要追的人不在本图（或死了）原地不动。警戒中心跟着自己走；追杀策略（Hunt）不看警戒圈。
 */
final class Pursue(target: () => Option[Player], members: () => Vector[Player]) extends Crew:
  def watch: Watch = Watch.Off
  def post: Post   = Post.Roving

  def mark: Option[Player] = target()

  def allies(me: Player): Vector[Player] = members()

  def cover(me: Player): Vector[Player] = members().filter(_.id != me.id)

  def comrades(w: World, me: Player): Vector[Player] = members()

  /** 放下目标不瞬移，照 errand 接着追 */
  def disengage(w: World, me: Player)(using BotTactics): Unit = ()

  def errand(w: World, me: Player)(using BotTactics): Errand = target().fold(Errand.Stay)(t => Errand.Goto(t.cell))

