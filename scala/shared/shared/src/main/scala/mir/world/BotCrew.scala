package mir.world

import mir.core.*
import mir.rules.{Kin, SpellRules}
import mir.tuning.{BotRuleParams, Tuning}

/**
 * 人机分两层（#1714，用户 12-07：「人机通用逻辑上加一个组的逻辑，这样分层，而不是混在一起」）：
 *  - 个人打法层（BotAi）：出招、喝药、兜底和看门狗、走位，所有人机都一样，只看「我自己 + 组层告诉我的」，不认识组；
 *  - 组层（Crew）：同伴是谁、挑目标用哪种策略、没目标时去哪、放下目标怎么收队。刷出、补齐、换表重刷、死了给什么是 Bots 的事，也不在个人层。
 * 组层的实现：Band（一组几个人：跟着组里第一个人走，站点上的组、测试里放的组）、Solo（单人：试炼房对手）、
 * Escort（跟着主人的人机：雇佣兵、跟着主人换图来的人机随从，#1710）、Pursue（追着一个人：赏金猎人，#1723）。要别的队形就加一种 Crew，不动 BotAi。
 * 挑目标策略（Targeting）由组层给（#1743：原来写在打法表的 targeting 一格，只能填来路定好的那个值）：守点的（Band、Solo）守点警戒、
 * 跟着主人的护主、追人的追杀。策略要的东西各自从组层拿（守点警戒要警戒圈和站点，追杀要追谁），类型上就配不错。
 */
trait Crew:
  /** 挑目标的策略 */
  def aim: Targeting

  /**
   * 自己人（含自己；活着、在本图的）。个人层拿它当三样用（#1860 写明）：
   *  - 加血、加防给谁（默认的 aided；跟着主人的 Escort 另给，#1965）；
   *  - 威胁算谁挨的打（Valuer 的 guarded：这些人连他们的宝宝挨的打都算进打人者的价值）；
   *  - 走位时的靠山（BotSteps 的 mates：分一样时挑离同伴近的格子，躲到同伴身后让敌人得绕路）。
   * 守点的组（Formation）还拿它记仇（Sentry：自己人挨打一起追打打的人），#1863 起四处同一口径。
   * 改它的口径时几处一起变；哪天要分开，就拆成几个方法。
   */
  def allies(w: World, me: Player): Vector[Player]

  /**
   * 加血加防给谁、各是什么关系（含自己；活着、在本图的；#1965）：辅助招按关系取价值，全部一起按分比（CastScore 的 SupportBoard.kin）。
   * 默认是 allies 全算「自己」这一档；跟着主人的（Escort）分主人、自己、队友。
   */
  def aided(w: World, me: Player): Vector[(Player, Kin)] = allies(w, me).map(_ -> Kin.Ally)

  /** 放下目标时怎么收队（#1710）：守点的追出警戒圈就瞬移回站点，巡逻的、跟着主人的、追人的不动（之后照 errand 走回去） */
  def disengage(w: World, me: Player): Unit

  /** 没目标时干什么（可能推进组里的进度，如巡逻走到下一个点） */
  def errand(w: World, me: Player): Errand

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
 * 守点警戒的参数（#1593：站点上的组、试炼房共用一套，只是参数不同；#1743 只属于守点警戒，跟着主人的、追人的没有）：
 * 离警戒中心 guard 格内的敌人都打；自己或身边 help 格内的同一边人机挨打就记仇，打的人离警戒中心 chase 格以内都追（站在圈外放魔法也跑不掉）。
 * 站点上的组 guard、help 是站点表的「范围」「叫帮手」；试炼房对手 guard 是 trial-room.tsv 的 foeGuard、help 0（房里只有它一个）。
 */
final case class Watch(guard: Int, help: Int):
  /** 记仇的追多远：警戒范围 + 施法距离（用户 12-03 00:47 #1591 给卧龙山庄定的，#1593 通用） */
  def chase: Int = guard + SpellRules.CastRange

/**
 * 守点的组没目标时干什么（优先级低于打人，#1593；打谁由守点警戒 Sentry 定），连同它的警戒（watch）：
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

/** 走位和刷法的通用数（bot-rules.tsv，#1743） */
private[world] def botRule[A](k: BotRuleParams.Key[A]): A = Tuning.current.botRules(k)

/**
 * 按 BotOrder 守点或巡逻的组层（Band、Solo 共用），挑目标用守点警戒（Sentry）：领头的人守点闲逛或沿路线走，巡逻走到第几个点记在这里。
 * 换表改打法（reorder）：巡逻路线变了就从头走。
 */
sealed abstract class Formation(private var current: BotOrder) extends Crew:
  /** 巡逻走到 loop 的第几个点 */
  private var leg: Int = 0
  /** 游荡这一段要去的格子和挑它的时刻 */
  private var roamGoal: Option[(Cell, Millis)] = None

  final val aim: Targeting = Sentry(this)

  def order: BotOrder = current

  /** 警戒圈和叫帮手的范围（守点警戒看） */
  def watch: Watch = current.watch

  /**
   * 守点的自己人（#1863，用户 12-09 定）：本组（squad，含自己）加上身边「叫帮手」格内、和我同一边的人机，不分是不是本组——
   * 卧龙山庄相邻站点的组挨着时，一个挨打大家一起记仇（#1591），道士也给邻组加血加防、邻组挨的打也算威胁、走位也靠着他们。
   */
  final def allies(w: World, me: Player): Vector[Player] =
    val help = watch.help
    (squad(me) ++ w.characters.collect {
      case b: Bot if !b.dead && w.present(b) && b.cell.chebyshev(me.cell) <= help && b.allegiance == me.allegiance => b: Player
    }).distinctBy(_.id)

  /** 本组此刻活着、在本图的人（含自己） */
  protected def squad(me: Player): Vector[Player]

  /** 警戒中心定在哪：守着一个点，还是跟着自己走 */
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

  /** 守着的放下目标时人在警戒圈外就瞬移回站点（用户 12-03 #1593：慢慢走回去的几秒会被圈外的人白打），巡逻的接着走 */
  def disengage(w: World, me: Player): Unit = post match
    case Post.Fixed(home) if me.cell.chebyshev(home) > watch.guard => recall(w, me, home)
    case _                                                          => ()

  /** 瞬移回站点附近（连宝宝；找不到空地就留在原地，下次放下目标再试） */
  private def recall(w: World, p: Player, post: Cell): Unit =
    w.freeCellNear(post, botRule(BotRuleParams.spawnSpread), BotAi.allowed(w, _, w.hostility.shunsSafeZone(p))).foreach { c =>
      w.out.sound(p.cell, Sounds.spaceOut)
      w.grid.teleportActor(p, c)
      w.retinue.gather(p, c)
      w.out.sound(c, Sounds.spaceIn)
    }

  /** 领头的人没目标时：守着的回去闲逛；巡逻的走向下一个点，到了 waypointReach 格内就换下一个（这一下不走），一圈走完从头再来 */
  protected def lead(w: World, me: Player): Errand = current match
    case BotOrder.Patrol(loop, _) =>
      val next = loop(leg % loop.size)
      if me.cell.chebyshev(next) <= botRule(BotRuleParams.waypointReach) then
        leg = (leg + 1) % loop.size
        Errand.Stay
      else Errand.Goto(next)
    case BotOrder.Hold(home, _) => Errand.Loiter(home)
    case BotOrder.Roam(_)       => roam(w, me)

  /**
   * 游荡：这一段的格子走到 waypointReach 格内、或走了 roamGiveUpMs 还没到（路不通、被堵），就重挑一格（这一下不走）；
   * 挑不到（四周都不能站）原地等下次再挑。
   */
  private def roam(w: World, me: Player): Errand =
    roamGoal.filter((to, since) => me.cell.chebyshev(to) > botRule(BotRuleParams.waypointReach) && w.now - since < botRule(BotRuleParams.roamGiveUpMs)) match
      case Some((to, _)) => Errand.Goto(to)
      case None =>
        roamGoal = Formation.roamPick(w, me).map(_ -> w.now)
        Errand.Stay

object Formation:
  /** 游荡下一段去哪：离 me roamMinDist～roamMaxDist 格（切比雪夫距离）、能站、me 能去（阵营不碰安全区的在安全区外、不是传送点）的随机一格，试 randomSpotTries 次 */
  private[world] def roamPick(w: World, me: Player): Option[Cell] =
    BotAi.ringSpot(w, me.cell, botRule(BotRuleParams.roamMinDist), botRule(BotRuleParams.roamMaxDist), w.hostility.shunsSafeZone(me))

/**
 * 一组几个人（站点上的组等）：组里第一个人领头（lead），其他人跟着他：
 * 离他超过 regroup 格就走回去，巡逻的离他超过 marchKeepUp 就追上去，否则原地。自己人是本组加叫帮手范围内同一边的人机（Formation.allies）。
 * members：组里此刻活着、在本图的人（含自己，先后照组的人机位），由 Bots 给。
 */
final class Band(initial: BotOrder, members: () => Vector[Player]) extends Formation(initial):
  protected def squad(me: Player): Vector[Player] = members()

  def errand(w: World, me: Player): Errand =
    members().headOption.filter(_.id != me.id) match
      case Some(leader) if me.cell.chebyshev(leader.cell) > botRule(BotRuleParams.regroup) => Errand.Goto(leader.cell)
      case Some(leader) =>
        order match
          case BotOrder.Patrol(_, _) | BotOrder.Roam(_) if me.cell.chebyshev(leader.cell) > botRule(BotRuleParams.marchKeepUp) => Errand.Goto(leader.cell)
          case _                                                                                                       => Errand.Stay
      case None => lead(w, me)

/** 单人（试炼房对手）：自己领头；本组只有自己（试炼房叫帮手是 0，自己人也只有自己） */
final class Solo(initial: BotOrder) extends Formation(initial):
  protected def squad(me: Player): Vector[Player] = Vector(me)

  def errand(w: World, me: Player): Errand = lead(w, me)

/**
 * 跟着主人的人机（雇佣兵、跟着主人换图来的人机随从，#1710），挑目标用护主（Bodyguard）：没目标时离主人超过 followNear 格就走过去，否则原地；
 * 主人不在本图（或死了）原地不动。同伴是自己和主人（用户 12-07 #1708：道士治愈自己和主人、不治宝宝）；
 * 加血加防另给队友（用户 12-14 #1965：主人、自己、队友优先级依次降低，和别的出招一起按分比；代替 #1848 的「主人和自己都不用加才加」）。
 * leader：某个人机的主人此刻（按它的 master，活着、在本图的），由 Bots 给（#1738：主人只认 master 一处，组层不另存）；
 * mates：它的队友（主人组队里的玩家、他们的雇佣兵，和同一个主人的其他人机；活着、在本图的，不含自己和主人），由 Bots 给。
 */
final class Escort(leader: Player => Option[Player], mates: Player => Vector[Player]) extends Crew:
  def aim: Targeting = Bodyguard

  def allies(w: World, me: Player): Vector[Player] = (me +: leader(me).toVector).distinctBy(_.id)

  override def aided(w: World, me: Player): Vector[(Player, Kin)] =
    ((me -> Kin.Ally) +: (leader(me).toVector.map(_ -> Kin.Master) ++ mates(me).map(_ -> Kin.Mate))).distinctBy(_._1.id)

  /** 放下目标不瞬移：照 errand 走回主人身边（太远了由跟随拴绳 Retinue.leash 瞬移） */
  def disengage(w: World, me: Player): Unit = ()

  def errand(w: World, me: Player): Errand =
    leader(me).filter(m => me.cell.chebyshev(m.cell) > botRule(BotRuleParams.followNear)).fold(Errand.Stay)(m => Errand.Goto(m.cell))

/**
 * 追着一个人的人机（赏金猎人，#1723），挑目标用追杀（Hunt，追 target）：同伴是追同一份悬赏的猎人（members，含自己），互相加血加防；
 * 没目标时走向要追的人（target：活着、在本图的），他在安全区里就走到离他最近、进得去的地方等（人机进不了安全区，找路走到最近处）；
 * 要追的人不在本图（或死了）原地不动。
 */
final class Pursue(target: () => Option[Player], members: () => Vector[Player]) extends Crew:
  val aim: Targeting = Hunt(target)

  def allies(w: World, me: Player): Vector[Player] = members()

  /** 放下目标不瞬移，照 errand 接着追 */
  def disengage(w: World, me: Player): Unit = ()

  def errand(w: World, me: Player): Errand = target().fold(Errand.Stay)(t => Errand.Goto(t.cell))
