package mir.world

import mir.core.*
import mir.rules.BotTactics
import mir.tuning.{BotAim, EscortPrey, HuntPrey, Percent}

/**
 * 人机挑目标的策略（#1710）：个人打法层（BotAi）每次想事情问它「这一下打谁」，出招、喝药、走位不管目标是怎么挑的。
 * 用哪种看这档风格那一列的 targeting（bot-tactics.tsv，BotTactics.Aim），换表后下一次想事情就换。
 * 没目标时干什么（守点、巡逻、跟着主人）是组层 Crew 的事，和这里是两根独立的轴：任意组层配任意策略都成立。
 */
trait Targeting:
  /** 这一下打谁（记在 mind.focus、mind.focusSince；放下目标时清掉）；None = 没目标，照组层的差事走 */
  def pick(w: World, me: Player, mind: BotMind, crew: Crew)(using BotTactics): Option[Actor]

  /** a 算不算我的敌人（冲撞推得动、半月数人头都按它） */
  def foe(w: World, me: Player, a: Actor): Boolean

  /** 锁定 a（换了目标就重新记时刻） */
  protected final def lock(w: World, mind: BotMind, a: Actor): Option[Actor] =
    if !mind.focus.contains(a.id) then
      mind.focus = Some(a.id)
      mind.focusSince = w.now
    Some(a)

object Targeting:
  def of(aim: BotAim): Targeting = aim match
    case BotAim.Sentry    => Sentry
    case BotAim.Bodyguard => Bodyguard
    case BotAim.Hunt      => Hunt

  /** 能打的共同条件：活着、在本图、不在安全区、是我的敌人（隐身的照样算：人机是人，原版隐身只骗怪，#1561） */
  private[world] def fair(w: World, me: Player, t: Actor): Boolean =
    !t.dead && w.present(t) && !w.justice.inSafeZone(t) && w.isEnemy(me, t)

/**
 * 守点警戒（#1593 起站点上的组、试炼房共用一套，各处只是参数不同：组层给的 Crew.watch、Crew.post；#1710 从 BotAi.watch 原样搬来）：
 *  - 各自选，不按组共享：警戒中心 guard 格内的玩家都打；自己或组层说的同伴（Crew.comrades）挨打就记仇，追到离警戒中心 guard + 施法距离；
 *    #1542 起和守卫、宝宝护主共用 Actor.hitBy，30 秒内都记得；先挑的按 targetOrder（标准：残血，再法师、带宝宝的道士、其他）；
 *  - 只打真人和真人的随从，不打怪；
 *  - 锁定后不轻易换：被别人打也不换；目标死了、离开本图、进了安全区、出了范围才放下（隐身骗不了人机，#1561；
 *    人机的骷髅神兽是怪，照原版看不见，MonsterAi），或者过了换目标冷却、另一个玩家残血就在身边才改打他；
 *  - 宝宝不当目标：宝宝打它就去打宝宝的主人；只有身边一个能打的玩家都没有时，才打正在打它的宝宝（人穿怪走，宝宝挡不住路）。
 */
object Sentry extends Targeting:

  /** 能当目标的：活着、在本图、不在安全区的真人玩家或真人的宝宝，而且是我的敌人（Look.hostile） */
  def foe(w: World, me: Player, t: Actor): Boolean = Targeting.fair(w, me, t) && w.retinue.personOf(t).isDefined

  /** 30 秒内打过 bodies 里谁（含他们的随从）的：人或宝宝 */
  private def hitters(w: World, bodies: Vector[Player]): Vector[Actor] =
    (bodies ++ bodies.flatMap(w.retinue.retinueOf)).flatMap(_.recentHitter(w.now).flatMap(w.actor)).distinctBy(_.id)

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
   *  - 仇恨：自己和组层说的同伴（Crew.comrades：站点上是身边 help 格内的人机，跟着主人的是主人；含他们的宝宝）30 秒内被谁打过（宝宝打的算主人），那人离警戒中心 guard + 施法距离以内就追着打；
   *  - 宝宝打我们（用户 12-03 #1593：不许主人躲在圈外放宝宝打）：那只宝宝在 guard + 施法距离以内，主人站多远都追；
   *  - 目标出了上面的范围（离开警戒圈且不记仇，或跑出 guard + 施法距离）就放下，怎么收队问组层（Crew.disengage：
   *    守着的人在警戒圈外就瞬移回站点，用户 12-03 #1593）。
   * 先挑、换目标（BotTactics）：按 targetOrder；锁定后过了冷却、身边有更残的才换；身边一个能打的人都没有时打正在打我们的宝宝。
   */
  def pick(w: World, me: Player, mind: BotMind, crew: Crew)(using t: BotTactics): Option[Actor] =
    val post    = crew.post
    val at      = center(me, mind, post)
    val guard   = crew.watch.guard
    val chase   = crew.watch.chase
    val hitters = Sentry.hitters(w, (me +: crew.comrades(w, me)).distinctBy(_.id))
    val grudge  = hitters.flatMap(w.retinue.ownerOf).map(_.id).toSet
    // 宝宝在追打范围里打我们的主人：不管主人站多远
    val masters = hitters.collect { case m: Monster if at.chebyshev(m.cell) <= chase => m }.flatMap(w.retinue.ownerOf).map(_.id).toSet
    def eligible(a: Actor): Boolean =
      val d = at.chebyshev(a.cell)
      def avenged = a match
        case q: Player => masters(q.id)
        case _         => false
      foe(w, me, a) && (d <= guard || (d <= chase && w.retinue.ownerOf(a).exists(o => grudge(o.id))) || avenged)
    val people = w.players.filter(eligible).toVector
    val pets   = hitters.collect { case m: Monster if eligible(m) => m }
    def set(a: Actor): Option[Actor] = lock(w, mind, a)
    val picked = mind.focus.flatMap(w.actor).filter(eligible) match
      case Some(a: Player) =>
        val switchTo = Option.when(w.now - mind.focusSince >= t.SwitchCooldownMs)(
          people.find(q => q.id != a.id && q.cell.chebyshev(me.cell) <= t.SwitchNear && lowHp(q) && !lowHp(a))
        ).flatten
        switchTo.fold(Some(a))(set)
      case Some(a) => best(w, me, people).fold(Some(a))(set)
      case None    => best(w, me, people).orElse(pets.headOption).flatMap(set)
    if picked.isEmpty then
      if mind.focus.isDefined then crew.disengage(w, me)
      mind.focus = None
    mind.ground = picked.map(_ => at)
    picked

  private def lowHp(a: Actor)(using t: BotTactics): Boolean = a.hp * Percent.Whole < a.maxHp * t.SwitchLowHpPct

  /** 按 targetOrder 逐条比（BotTactics.preyRank），都一样按离我的距离 */
  private def best(w: World, me: Player, people: Vector[Player])(using t: BotTactics): Option[Player] =
    import scala.math.Ordering.Implicits.seqOrdering
    val order = t.TargetOrder
    def rank(q: Player): Vector[Boolean] = BotTactics.preyRank(order, lowHp(q), q.job, w.retinue.petsOf(q).nonEmpty)
    people.minByOption(q => (rank(q), me.cell.chebyshev(q.cell)))

/**
 * 护主（#1710，雇佣兵用，#1708）：跟着主人打，仇恨先后按 escortOrder（用户 12-07 定：打主人的 → 打自己的 → 主人的目标 → 主人附近的怪）：
 *  - 从前往后看，哪一类里有能打的就打那一类；正打着的还在这一类里就接着打（同一类里不换），前面一类出现了能打的马上换过去，
 *    不等换目标冷却（有人打主人立刻回头）；
 *  - 能打 = 共同条件（Targeting.fair），而且离主人 escortLeash 格以内。打人看的是护主那套（Hostility.isEnemy → Justice.defends）：
 *    主人或他的随从挨了那人的打、或主人正打着他，而且主人的攻击模式许打（主人和平模式就不碰路人，#1438）；
 *  - 主人附近的怪：主人 escortLeash 格内的野怪和没主人的人机（宝宝、守卫不算），别人（不是主人或他的队友）已归属的不打，挑离自己最近的；
 *  - 自己离主人超过 escortLeash 格就放下目标（组层带着走回主人身边）；主人不在本图、死了也没目标。
 */
object Bodyguard extends Targeting:

  def foe(w: World, me: Player, a: Actor): Boolean = Targeting.fair(w, me, a)

  def pick(w: World, me: Player, mind: BotMind, crew: Crew)(using t: BotTactics): Option[Actor] =
    val leash  = t.EscortLeash
    val master = me.master.flatMap(w.player).filter(m => !m.dead && w.present(m) && me.cell.chebyshev(m.cell) <= leash)
    val picked = master.flatMap { m =>
      def ok(a: Actor): Boolean = a.id != m.id && m.cell.chebyshev(a.cell) <= leash && foe(w, me, a)
      def tier(p: EscortPrey): Vector[Actor] = (p match
        case EscortPrey.MasterAttacker => m.recentHitter(w.now).flatMap(w.actor).toVector
        case EscortPrey.OwnAttacker    => me.recentHitter(w.now).flatMap(w.actor).toVector
        case EscortPrey.MasterTarget   => m.foe(w.now).flatMap(w.actor).toVector
        case EscortPrey.NearMonster    =>
          w.eachActor.filter(a => a.master.isEmpty && w.retinue.personOf(a).isEmpty && free(w, me, a)).toVector
            .sortBy(a => me.cell.chebyshev(a.cell))
      ).filter(ok)
      t.EscortOrder.iterator.map(tier).find(_.nonEmpty).flatMap { found =>
        found.find(a => mind.focus.contains(a.id)).orElse(found.headOption)
      }
    }
    // 警戒中心是守点警戒的事，护主不用
    mind.ground = None
    picked match
      case Some(a) => lock(w, mind, a)
      case None =>
        if mind.focus.isDefined then crew.disengage(w, me)
        mind.forget()
        None

  /** 不是别人的：没人归属，或归属者是主人这边（主人、他的队友，Hostility.allied） */
  private def free(w: World, me: Player, a: Actor): Boolean = a match
    case c: Claimable => w.vitals.claimant(c).forall(o => w.hostility.allied(me, o))
    case _            => true

/**
 * 追杀（#1723，赏金猎人用）：追着组层给的目标（Crew.mark，赏金猎人是悬赏的目标）打，先后按 huntOrder（用户 12-07 定：目标 → 打自己的 → 目标的随从）：
 *  - 从前往后看，哪一类里有能打的就打那一类；正打着的还在这一类里就接着打，前面一类出现了能打的马上换过去（目标一出安全区就回头打他）；
 *  - 能打 = 共同条件（Targeting.fair：活着、在本图、不在安全区、是敌人），不限距离（整张图追）；
 *  - 目标的随从：他带着的宝宝、雇佣兵（连它们的宝宝），离自己近的先打；
 *  - 都没有就没目标，照组层的差事走（追杀组层：走向目标，他在安全区里就走到离他最近的安全区外等）。
 */
object Hunt extends Targeting:

  def foe(w: World, me: Player, a: Actor): Boolean = Targeting.fair(w, me, a)

  def pick(w: World, me: Player, mind: BotMind, crew: Crew)(using t: BotTactics): Option[Actor] =
    val mark = crew.mark
    def near(as: Vector[Actor]): Vector[Actor] = as.sortBy(a => me.cell.chebyshev(a.cell))
    def tier(p: HuntPrey): Vector[Actor] = (p match
      case HuntPrey.Mark        => mark.toVector
      case HuntPrey.OwnAttacker => me.recentHitter(w.now).flatMap(w.actor).toVector
      case HuntPrey.MarkRetinue => near(mark.toVector.flatMap(w.retinue.retinueOf))
    ).filter(foe(w, me, _))
    val picked = t.HuntOrder.iterator.map(tier).find(_.nonEmpty).flatMap(found => found.find(a => mind.focus.contains(a.id)).orElse(found.headOption))
    mind.ground = None
    picked match
      case Some(a) => lock(w, mind, a)
      case None =>
        if mind.focus.isDefined then crew.disengage(w, me)
        mind.forget()
        None
