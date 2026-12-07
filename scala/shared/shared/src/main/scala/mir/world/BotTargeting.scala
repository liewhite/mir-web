package mir.world

import mir.core.*
import mir.rules.BotTactics
import mir.tuning.{BotParams, BotRuleParams, EscortPrey, HuntPrey, Percent}

/**
 * 人机挑目标的策略（#1710）：个人打法层（BotAi）每次想事情问它「这一下打谁」，出招、喝药、走位不管目标是怎么挑的。
 * 用哪种由组层给（Crew.aim，#1743：按来路定，原来写在打法表的 targeting）：守点的组守点警戒（Sentry）、跟着主人的护主（Bodyguard）、
 * 追人的追杀（Hunt）。各策略要的东西在构造时从组层拿（守点警戒要警戒圈和站点，追杀要追谁），配不错。
 * 挑人先后、换目标冷却在打法表（bot-tactics.tsv 这档风格那一列）。没目标时干什么、放下目标怎么收队是组层的事。
 */
trait Targeting:
  /** 这一下打谁（记在 mind.focus、mind.focusSince；挑不到就清掉）；None = 没目标，照组层的差事走 */
  def pick(w: World, me: Player, mind: BotMind)(using BotTactics): Option[Actor]

  /** a 算不算我的敌人（冲撞推得动、半月数人头、躲谁都按它） */
  def foe(w: World, me: Player, a: Actor): Boolean

  /**
   * 躲近战时不许跑出去的圈（中心、半径，#1716）：守点警戒是警戒圈（守着的是站点，巡逻的是开打时站的地方）；
   * 别的策略警戒中心不定，不限圈。
   */
  def arena(mind: BotMind): Option[(Cell, Int)] = None

  /** 锁定 a（换了目标就重新记时刻） */
  protected final def lock(w: World, mind: BotMind, a: Actor): Option[Actor] =
    if !mind.focus.contains(a.id) then
      mind.focus = Some(a.id)
      mind.focusSince = w.now
    Some(a)

object Targeting:
  /**
   * 能打的共同条件：活着、在本图、是我的敌人（隐身的照样算：人机是人，原版隐身只骗怪，#1561）。
   * 安全区里的不算敌人是 Hostility 的规矩（人机一边不碰安全区，#1737；雇佣兵护主打人看 Justice.defends，也不打安全区里的）。
   */
  private[world] def fair(w: World, me: Player, t: Actor): Boolean =
    !t.dead && w.present(t) && w.isEnemy(me, t)

/**
 * 守点警戒（#1593 起站点上的组、试炼房共用一套，各处只是参数不同：守点组层 Formation 的 watch、post；#1710 从 BotAi.watch 原样搬来）：
 *  - 各自选，不按组共享：警戒中心 guard 格内的玩家都打；自己或身边 help 格内同一边的人机挨打就记仇，追到离警戒中心 guard + 施法距离；
 *    #1542 起和守卫、宝宝护主共用 Actor.hitBy，30 秒内都记得；先挑的按 targetOrder（标准：残血，再法师、带宝宝的道士、其他）；
 *  - 只打真人和真人的随从，不打怪；
 *  - 锁定后不轻易换：被别人打也不换；目标死了、离开本图、进了安全区、出了范围才放下（隐身骗不了人机，#1561；
 *    人机的骷髅神兽是怪，照原版看不见，MonsterAi），或者过了换目标冷却、另一个玩家残血就在身边才改打他；
 *  - 随从（宝宝，用户 12-07 #1737 起雇佣兵也当宝宝看）不当目标：随从打它就去打随从的主人；只有身边一个能打的玩家都没有时，才打正在打它的随从（人穿怪走，宝宝挡不住路）。
 */
final class Sentry(f: Formation) extends Targeting:

  /** 能当目标的：活着、在本图、不在安全区的真人玩家或真人的宝宝，而且是我的敌人（Look.hostile） */
  def foe(w: World, me: Player, t: Actor): Boolean = Targeting.fair(w, me, t) && w.retinue.personOf(t).isDefined

  /**
   * 警戒中心：守着的地方（站点中心、试炼房的刷出点）；巡逻的跟着自己走，开打后定在开打那一刻站的地方
   * （记仇的追到离那儿 guard + 施法距离，跑远了放下、回到路上接着走，不被遛离路线，#1593）。
   */
  private def center(me: Player, mind: BotMind, post: Post): Cell = post match
    case Post.Fixed(at) => at
    case Post.Roving    => mind.ground.getOrElse(me.cell)

  /**
   * 选目标（原为卧龙山庄的规矩，用户 12-03 00:47 #1591：不按组共享目标，不能白嫖、不能拉出来单挑）：
   *  - 警戒：离警戒中心 guard 格内的玩家都打；
   *  - 仇恨：自己和身边 help 格内同一边的人机（含他们的宝宝）30 秒内被谁打过（宝宝打的算主人），那人离警戒中心 guard + 施法距离以内就追着打；
   *  - 宝宝打我们（用户 12-03 #1593：不许主人躲在圈外放宝宝打）：那只宝宝在 guard + 施法距离以内，主人站多远都追；
   *  - 目标出了上面的范围（离开警戒圈且不记仇，或跑出 guard + 施法距离）就放下，怎么收队是组层的事（Formation.disengage：
   *    守着的人在警戒圈外就瞬移回站点，用户 12-03 #1593）。
   * 先挑、换目标（BotTactics）：按 targetOrder；锁定后过了冷却、身边有更残的才换；身边一个能打的人都没有时打正在打我们的宝宝。
   */
  def pick(w: World, me: Player, mind: BotMind)(using t: BotTactics): Option[Actor] =
    val at      = center(me, mind, f.post)
    val guard   = f.watch.guard
    val chase   = f.watch.chase
    val hitters = Sentry.hitters(w, (me +: comrades(w, me)).distinctBy(_.id))
    val grudge  = hitters.flatMap(w.retinue.ownerOf).map(_.id).toSet
    // 随从（宝宝、雇佣兵）在追打范围里打我们的主人：不管主人站多远
    val masters = hitters.filter(a => a.master.isDefined && at.chebyshev(a.cell) <= chase).flatMap(w.retinue.ownerOf).map(_.id).toSet
    def eligible(a: Actor): Boolean =
      val d = at.chebyshev(a.cell)
      def avenged = a match
        case q: Person => masters(q.id)
        case _         => false
      foe(w, me, a) && (d <= guard || (d <= chase && w.retinue.ownerOf(a).exists(o => grudge(o.id))) || avenged)
    val people = w.players.filter(eligible).toVector
    // 随从当宝宝看（用户 12-07 #1737：雇佣兵也是，它先动手才打它）
    val pets   = hitters.filter(a => a.master.isDefined && eligible(a))
    def set(a: Actor): Option[Actor] = lock(w, mind, a)
    val picked = mind.focus.flatMap(w.actor).filter(eligible) match
      case Some(a: Person) =>
        val switchTo = Option.when(w.now - mind.focusSince >= t(BotParams.switchCooldownMs))(
          people.find(q => q.id != a.id && q.cell.chebyshev(me.cell) <= t(BotParams.switchNear) && lowHp(q) && !lowHp(a))
        ).flatten
        switchTo.fold(Some(a))(set)
      case Some(a) => best(w, me, people).fold(Some(a))(set)
      case None    => best(w, me, people).orElse(pets.headOption).flatMap(set)
    if picked.isEmpty then mind.focus = None
    mind.ground = picked.map(_ => at)
    picked

  override def arena(mind: BotMind): Option[(Cell, Int)] = f.post match
    case Post.Fixed(at) => Some(at -> f.watch.guard)
    case Post.Roving    => mind.ground.map(_ -> f.watch.guard)

  /** 身边 help 格内、和我同一边的人机（含自己）：一个挨打大家一起记仇（#1591） */
  private def comrades(w: World, me: Player): Vector[Player] =
    val help = f.watch.help
    w.characters.collect { case b: Bot if !b.dead && w.present(b) && b.cell.chebyshev(me.cell) <= help && b.allegiance == me.allegiance => b: Player }.toVector

  private def lowHp(a: Actor)(using t: BotTactics): Boolean = a.hp * Percent.Whole < a.maxHp * t(BotParams.switchLowHpPct)

  /** 按 targetOrder 逐条比（BotTactics.preyRank），都一样按离我的距离 */
  private def best(w: World, me: Player, people: Vector[Player])(using t: BotTactics): Option[Player] =
    import scala.math.Ordering.Implicits.seqOrdering
    val order = t(BotParams.targetOrder)
    def rank(q: Player): Vector[Boolean] = BotTactics.preyRank(order, lowHp(q), q.job, w.retinue.petsOf(q).nonEmpty)
    people.minByOption(q => (rank(q), me.cell.chebyshev(q.cell)))

object Sentry:
  /** 30 秒内打过 bodies 里谁（含他们的随从）的：人或宝宝 */
  private def hitters(w: World, bodies: Vector[Player]): Vector[Actor] =
    (bodies ++ bodies.flatMap(w.retinue.retinueOf)).flatMap(_.recentHitter(w.now).flatMap(w.actor)).distinctBy(_.id)

/** 分类挑目标时一次要看的：每一类有谁（已排好先后），能不能打（Tiered） */
private[world] final case class Pool[P](tier: P => Vector[Actor], ok: Actor => Boolean)

/**
 * 分几类按先后挑（护主、追杀共用，#1737）：先后表里从前往后，第一个有能打的那一类是「最前一类」。
 *  - 正打着的就在最前一类里：接着打；
 *  - 正打着的还能打（ok），属于最前一类或更靠后的一类、而且锁定还没过换目标冷却（switchCooldownMs）：接着打，
 *    免得被围时每挨一下换一次（「打主人的」「打自己的」只记最后动手的那个，换一个人打就变）；
 *  - 更靠前的一类出现了能打的：马上换过去，不等冷却（有人打主人立刻回头、目标出安全区马上回头打他）；
 *  - 过了冷却：打最前一类的头一个（各类自己排好先后）；哪一类都没有、冷却也过了：放下目标，照组层的差事走。
 */
private[world] abstract class Tiered[P] extends Targeting:

  /** 先后表 */
  protected def order(using BotTactics): Vector[P]

  /** 这一下能挑的（不在本图、死了、拴绳外的都不算）：没有就 None，放下目标 */
  protected def pool(w: World, me: Player)(using BotTactics): Option[Pool[P]]

  final def pick(w: World, me: Player, mind: BotMind)(using t: BotTactics): Option[Actor] =
    val picked = pool(w, me).flatMap(choose(w, mind, order, _))
    // 警戒中心是守点警戒的事，分类挑的不用
    mind.ground = None
    picked match
      case Some((a, i)) =>
        mind.focusTier = Some(i)
        lock(w, mind, a)
      case None =>
        mind.forget()
        None

  /** 挑出目标和它算第几类 */
  private def choose(w: World, mind: BotMind, order: Vector[P], pool: Pool[P])(using t: BotTactics): Option[(Actor, Int)] =
    val first   = order.iterator.zipWithIndex.map((p, i) => i -> pool.tier(p).filter(pool.ok)).find(_._2.nonEmpty)
    val held    = for a <- mind.focus.flatMap(w.actor) if pool.ok(a); k <- mind.focusTier yield (a, k)
    val settled = w.now - mind.focusSince < t(BotParams.switchCooldownMs)
    (first, held) match
      case (Some((i, found)), Some((a, _))) if found.exists(_.id == a.id) => Some((a, i))
      case (Some((i, _)), Some((a, k))) if k <= i && settled             => Some((a, k))
      case (Some((i, found)), _)                                         => Some((found.head, i))
      case (None, Some(h)) if settled                                    => Some(h)
      case (None, _)                                                     => None

/**
 * 护主（#1710，雇佣兵用，#1708）：跟着主人打，仇恨先后按 escortOrder（用户 12-07 定：打主人的 → 打自己的 → 主人的目标 → 主人附近的怪），
 * 怎么按先后挑、什么时候换见 Tiered（#1737 起同一类里换人要过换目标冷却）；
 *  - 能打 = 共同条件（Targeting.fair），而且离主人 escortLeash 格以内。打人看的是护主那套（Hostility.isEnemy → Justice.defends）：
 *    主人或他的随从挨了那人的打、或主人正打着他，而且主人的攻击模式许打（主人和平模式就不碰路人，#1438）；
 *  - 主人附近的怪：主人 escortLeash 格内怪身子的野怪（宝宝、守卫不算；人身子的人机只经前几类进来，用户 12-07 #1737），别人（不是主人或他的队友）已归属的不打，挑离自己最近的；
 *  - 自己离主人超过 escortLeash 格（bot-rules.tsv）就放下目标（组层带着走回主人身边）；主人不在本图、死了也没目标。
 */
object Bodyguard extends Tiered[EscortPrey]:

  def foe(w: World, me: Player, a: Actor): Boolean = Targeting.fair(w, me, a)

  protected def order(using t: BotTactics): Vector[EscortPrey] = t(BotParams.escortOrder)

  protected def pool(w: World, me: Player)(using BotTactics): Option[Pool[EscortPrey]] =
    val leash = botRule(BotRuleParams.escortLeash)
    me.master.flatMap(w.player).filter(m => !m.dead && w.present(m) && me.cell.chebyshev(m.cell) <= leash).map { m =>
      def ok(a: Actor): Boolean = a.id != m.id && m.cell.chebyshev(a.cell) <= leash && foe(w, me, a)
      def tier(p: EscortPrey): Vector[Actor] = p match
        case EscortPrey.MasterAttacker => m.recentHitter(w.now).flatMap(w.actor).toVector
        case EscortPrey.OwnAttacker    => me.recentHitter(w.now).flatMap(w.actor).toVector
        case EscortPrey.MasterTarget   => m.foe(w.now).flatMap(w.actor).toVector
        // 只收怪身子的野怪（用户 12-07 #1737）：人身子的人机（猎人、强盗、卧龙）只经前几类进来——它打了主人或我、或主人在打它
        case EscortPrey.NearMonster    =>
          w.monsters.filter(a => a.master.isEmpty && free(w, me, a)).toVector
            .sortBy(a => me.cell.chebyshev(a.cell))
      Pool(tier, ok)
    }

  /** 不是别人的：没人归属，或归属者是主人这边（主人、他的队友，Hostility.allied） */
  private def free(w: World, me: Player, a: Actor): Boolean = a match
    case c: Claimable => w.vitals.claimant(c).forall(o => w.hostility.allied(me, o))
    case _            => true

/**
 * 追杀（#1723，赏金猎人用）：追着组层给的目标（追人组层 Pursue 给的 target：赏金猎人是悬赏的目标，活着、在本图才算）打，先后按 huntOrder（用户 12-07 定：目标 → 打自己的 → 目标的随从），
 * 怎么按先后挑、什么时候换见 Tiered（目标一出安全区就回头打他；#1737 起同一类里换人要过换目标冷却）；
 *  - 能打 = 共同条件（Targeting.fair：活着、在本图、是敌人；人机一边不打安全区里的），不限距离（整张图追）；
 *  - 目标的随从：他带着的宝宝、雇佣兵（连它们的宝宝），离自己近的先打；
 *  - 都没有就没目标，照组层的差事走（追杀组层：走向目标，他在安全区里就走到离他最近的安全区外等）。
 */
final class Hunt(target: () => Option[Player]) extends Tiered[HuntPrey]:

  def foe(w: World, me: Player, a: Actor): Boolean = Targeting.fair(w, me, a)

  protected def order(using t: BotTactics): Vector[HuntPrey] = t(BotParams.huntOrder)

  protected def pool(w: World, me: Player)(using BotTactics): Option[Pool[HuntPrey]] =
    val mark = target()
    def near(as: Vector[Actor]): Vector[Actor] = as.sortBy(a => me.cell.chebyshev(a.cell))
    def tier(p: HuntPrey): Vector[Actor] = p match
      case HuntPrey.Mark        => mark.toVector
      case HuntPrey.OwnAttacker => me.recentHitter(w.now).flatMap(w.actor).toVector
      case HuntPrey.MarkRetinue => near(mark.toVector.flatMap(w.retinue.retinueOf))
    Some(Pool(tier, foe(w, me, _)))
