package mir.world

import mir.core.*
import mir.rules.{BotTactics, SpellRules}

/**
 * 人机分两层（#1714，用户 12-07：「人机通用逻辑上加一个组的逻辑，这样分层，而不是混在一起」）：
 *  - 个人打法层（BotAi）：挑目标、出招、喝药、兜底和看门狗、走位，所有人机都一样，只看「我自己 + 组层告诉我的」，不认识组；
 *  - 组层（Crew）：只管同伴是谁、警戒多大、守点还是游走、没目标时去哪。刷出、补齐、换表重刷、死了给什么是 Bots 的事，也不在个人层。
 * 组层的实现：Band（一组几个人：跟着组里第一个人走，站点上的组、测试里放的组）、Solo（单人：试炼房对手、跟着主人换图来的人机随从）。
 * 以后要别的队形（如雇佣兵跟随主人，#1710）就加一种 Crew，不动 BotAi。
 */
trait Crew:
  /** 警戒圈和叫帮手的范围 */
  def watch: Watch

  /** 警戒中心定在哪：守着一个点，还是跟着自己走 */
  def post: Post

  /** 加血、加防给谁（含自己；活着、在本图的） */
  def allies(me: Player): Vector[Player]

  /** 没目标时干什么（可能推进组里的进度，如巡逻走到下一个点） */
  def errand(w: World, me: Player)(using BotTactics): Errand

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

/**
 * 一组人机没目标时干什么（优先级低于打人，#1593；打谁由个人层 BotAi.watch 定）：
 *  - Hold：守着 post（站点中心、试炼房的刷出点），没目标回去闲逛，追出去放下目标后瞬移回来；
 *  - Patrol：沿 loop 一圈圈走（站点表的「路线」，中心 → 路线各点 → 原路折回，#1626），警戒中心跟着自己走，开打后定在开打的地方，
 *    追远了放下、回到路上接着走。
 */
enum BotOrder:
  case Hold(post: Cell, watch: Watch)
  case Patrol(loop: Vector[Cell], watch: Watch)

  def watch: Watch

/**
 * 按 BotOrder 守点或巡逻的组层（Band、Solo 共用）：领头的人守点闲逛或沿路线走，巡逻走到第几个点记在这里。
 * 换表改打法（reorder）：巡逻路线变了就从头走。
 */
sealed abstract class Formation(private var current: BotOrder) extends Crew:
  /** 巡逻走到 loop 的第几个点 */
  private var leg: Int = 0

  def order: BotOrder = current

  def watch: Watch = current.watch

  def post: Post = current match
    case BotOrder.Hold(at, _)   => Post.Fixed(at)
    case BotOrder.Patrol(_, _)  => Post.Roving

  /** 换表后改打法：巡逻的路线变了（或守点、巡逻互换）就从头走 */
  private[world] def reorder(order: BotOrder): Unit =
    if current != order then
      (current, order) match
        case (BotOrder.Patrol(was, _), BotOrder.Patrol(now, _)) if was == now => ()
        case _                                                                 => leg = 0
      current = order

  /** 领头的人没目标时：守着的回去闲逛；巡逻的走向下一个点，到了 WaypointReach 格内就换下一个（这一下不走），一圈走完从头再来 */
  protected def lead(me: Player)(using t: BotTactics): Errand = current match
    case BotOrder.Patrol(loop, _) =>
      val next = loop(leg % loop.size)
      if me.cell.chebyshev(next) <= t.WaypointReach then
        leg = (leg + 1) % loop.size
        Errand.Stay
      else Errand.Goto(next)
    case BotOrder.Hold(home, _) => Errand.Loiter(home)

/**
 * 一组几个人（站点上的组等）：同伴是组里活着、在本图的人；组里第一个人领头（lead），其他人跟着他：
 * 离他超过 Regroup 格就走回去，巡逻的离他超过 MarchKeepUp 就追上去，否则原地。
 * members：组里此刻活着、在本图的人（含自己，先后照组的人机位），由 Bots 给。
 */
final class Band(initial: BotOrder, members: () => Vector[Player]) extends Formation(initial):
  def allies(me: Player): Vector[Player] = members()

  def errand(w: World, me: Player)(using t: BotTactics): Errand =
    members().headOption.filter(_.id != me.id) match
      case Some(leader) if me.cell.chebyshev(leader.cell) > t.Regroup => Errand.Goto(leader.cell)
      case Some(leader) =>
        order match
          case BotOrder.Patrol(_, _) if me.cell.chebyshev(leader.cell) > t.MarchKeepUp => Errand.Goto(leader.cell)
          case _                                                                         => Errand.Stay
      case None => lead(me)

/** 单人（试炼房对手、换图来的人机随从）：同伴只有自己，自己领头 */
final class Solo(initial: BotOrder) extends Formation(initial):
  def allies(me: Player): Vector[Player] = Vector(me)

  def errand(w: World, me: Player)(using BotTactics): Errand = lead(me)
