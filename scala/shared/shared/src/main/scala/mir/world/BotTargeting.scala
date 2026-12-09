package mir.world

import mir.core.*
import mir.model.Job
import mir.rules.{BotTactics, Pace, SpellRules}
import mir.tuning.{BotParams, BotRuleParams, Percent}

/**
 * 人机挑目标的策略（#1710）：个人打法层（BotAi）每次想事情问它「这一下打谁」，出招、喝药、走位不管目标是怎么挑的。
 * 用哪种由组层给（Crew.aim，#1743：按来路定）：守点的组守点警戒（Sentry）、跟着主人的护主（Bodyguard）、追人的追杀（Hunt）。
 *
 * #1851（用户 12-09 定）起分两步：
 *  - 谁「能打」（拴绳）是各策略自己的规矩（pool）：守点的不追出警戒范围、护主的不离主人太远、追杀的整张图追；
 *  - 能打的里面先打谁按对象价值（Valuer，打法表的 worth* 键：职业、随从、野怪的基础价值 + 残血 + 威胁 + 策略另加的），
 *    分 = 价值 ÷（走过去 + 出手的时间），远处的打折，身边打我的优先；
 *  - 硬规矩（urgent，#1860）：策略说「先打这几个」的（护主：打主人的；追杀：悬赏的目标）在 pool 里时只在它们里挑，
 *    正打着的不是它们就马上换（不看冷却和粘性，#1708「打主人的排第一、冷却里也马上回头」），不被距离折扣压过；
 *  - 粘性（choose）：换目标冷却 switchCooldownMs 内只在新目标的分高出 switchNowPct% 时才换，过了冷却要高出 stickPct%，
 *    防止被轮流拉仇恨遛着走。
 * 攻击招打分（mir.rules.CastScore）瞄的也只是 pool 里的、价值也用这一份。
 */
trait Targeting:
  /**
   * 这一下打谁：在 pool（此刻能打的，先算好传进来）里按价值和粘性挑（choose），记在 mind.focus、mind.focusSince；挑不到就清掉。
   * None = 没目标，照组层的差事走
   */
  final def pick(w: World, me: Player, mind: BotMind, pool: Vector[Actor], value: Valuer)(using BotTactics): Option[Actor] =
    val picked = choose(w, me, mind, pool, value)
    settle(me, mind, picked)
    picked

  /** 挑完记下警戒中心（守点警戒定在开打时的地方，别的策略不用） */
  protected def settle(me: Player, mind: BotMind, picked: Option[Actor]): Unit = mind.ground = None

  /** 此刻能打的（打分时攻击招只瞄这些） */
  def pool(w: World, me: Player, mind: BotMind)(using BotTactics): Vector[Actor]

  /** a 算不算我的敌人（冲撞推得动、半月数人头、躲谁、范围招波及谁都按它） */
  def foe(w: World, me: Player, a: Actor): Boolean

  /** 策略另加的价值（护主：打主人的、主人的目标；追杀：悬赏的目标） */
  def bonus(w: World, me: Player, a: Actor)(using BotTactics): Int = 0

  /** 硬规矩先打的（#1860：护主打主人的、追杀悬赏的目标）：pool 里有就只在它们里挑，盖过打分 */
  def urgent(w: World, me: Player, a: Actor): Boolean = false

  /**
   * 走位时不许挪出去的圈（中心、半径，#1716 躲近战起；#1853 走位打分）：守点警戒是警戒圈（守着的是站点，巡逻的是开打时站的地方）；
   * 别的策略警戒中心不定，不限圈。
   */
  def arena(mind: BotMind): Option[(Cell, Int)] = None

  /** 锁定 a（换了目标就重新记时刻） */
  protected final def lock(w: World, mind: BotMind, a: Actor): Option[Actor] =
    if !mind.focus.contains(a.id) then
      mind.focus = Some(a.id)
      mind.focusSince = w.now
    Some(a)

  /**
   * 在 pool 里挑（#1851）：分最高的；正打着的还在 pool 里时，冷却内新目标要高出 switchNowPct%、过了冷却要高出 stickPct% 才换。
   * 挑不到就放下目标。
   */
  private def choose(w: World, me: Player, mind: BotMind, pool: Vector[Actor], value: Valuer)(using t: BotTactics): Option[Actor] =
    def score(a: Actor): Double = value(a).toDouble / Targeting.reachMs(me, a)
    val first = pool.filter(urgent(w, me, _))
    val best  = (if first.nonEmpty then first else pool).maxByOption(score)
    val held  = mind.focus.flatMap(id => pool.find(_.id == id))
    val picked = (held, best) match
      // 有硬规矩先打的、正打着的不在其中：马上换
      case (Some(h), Some(b)) if first.nonEmpty && !first.exists(_.id == h.id) => lock(w, mind, b)
      case (Some(h), Some(b)) if b.id != h.id =>
        val settled = w.now - mind.focusSince < t(BotParams.switchCooldownMs)
        val margin  = if settled then t(BotParams.switchNowPct) else t(BotParams.stickPct)
        if score(b) * Percent.Whole > score(h) * (Percent.Whole + margin) then lock(w, mind, b) else Some(h)
      case (Some(h), _)    => Some(h)
      case (None, Some(b)) => lock(w, mind, b)
      case (None, None)    => None
    if picked.isEmpty then mind.forget()
    picked

object Targeting:
  /**
   * 能打的共同条件：活着、在本图、是我的敌人（隐身的照样算：人机是人，原版隐身只骗怪，#1561）。
   * 安全区里的不算敌人是 Hostility 的规矩（人机一边不碰安全区，#1737；雇佣兵护主打人看 Justice.defends，也不打安全区里的）。
   */
  private[world] def fair(w: World, me: Player, t: Actor): Boolean =
    !t.dead && w.present(t) && w.isEnemy(me, t)

  /** 打到 a 要多久（毫秒）：走到够得着（战士贴身、法师道士施法距离）的格数按走路算，再加一下出手 */
  private[world] def reachMs(me: Player, a: Actor): Long =
    val reach = if me.job == Job.Warrior then 1 else SpellRules.CastRange
    math.max(0, me.cell.chebyshev(a.cell) - reach).toLong * Pace.WalkMs + Pace.HitAnimMs

/**
 * 对象价值（#1851，打法表 worth* 键，100 = 一只普通的怪）：
 *  - 基础：玩家角色（真人和人机）按职业（带宝宝的道士用 worthPetTaoist），随从（宝宝、雇佣兵这类有主人的）worthPet，野怪 worthMonster；
 *  - 残血（血低于 switchLowHpPct）加 worthLowHp；
 *  - 威胁：threatMs 内打掉 guarded（我、同伴、主人和他们的宝宝）多少血，每打掉一人血上限的 1% 加 threatPct÷100，
 *    再按挨打的那个的轻重折算（#1863）：人（真人、人机）全算，宝宝只算 worthPet%；
 *  - 策略另加的（Targeting.bonus）。
 * 威胁只用来挑目标（apply），出招打分用不含威胁的 worth（用户 12-09 18:5x #1860 定）。一次想事情内按对象缓存。
 */
final class Valuer(w: World, me: Player, aim: Targeting, guarded: Vector[Actor])(using t: BotTactics):
  private val worths = scala.collection.mutable.HashMap.empty[ActorId, Int]
  private val totals = scala.collection.mutable.HashMap.empty[ActorId, Int]

  /** 挑目标用的价值：基础 + 残血 + 威胁 + 策略另加的 */
  def apply(a: Actor): Int = totals.getOrElseUpdate(a.id, worth(a) + threat(a))

  /** 出招打分用的价值：基础 + 残血 + 策略另加的（不含威胁，#1860） */
  def worth(a: Actor): Int = worths.getOrElseUpdate(a.id, base(a) + mir.rules.CastScore.lowHp(a.hp, a.maxHp) + aim.bonus(w, me, a))

  private def base(a: Actor): Int = a match
    case _ if a.master.isDefined => t(BotParams.worthPet)
    case q: Player =>
      q.job match
        case Job.Warrior => t(BotParams.worthWarrior)
        case Job.Wizard  => t(BotParams.worthWizard)
        case Job.Taoist  => if w.retinue.petsOf(q).nonEmpty then t(BotParams.worthPetTaoist) else t(BotParams.worthTaoist)
    case _: Monster => t(BotParams.worthMonster)
    case _: Npc     => 0

  /**
   * 打掉的血 ÷ 血上限 × 100 是百分之几，再 × threatPct ÷ 100，再 × 挨打那个的轻重（weight）。玩家角色连他的随从（宝宝、雇佣兵）打掉的一起算
   * （宝宝打的算主人，主人躲在后面放宝宝打，主人也是威胁）；随从只算它自己打的
   */
  private def threat(a: Actor): Int =
    val since = w.now + (-t(BotParams.threatMs))
    val hands = a match
      case q: Player if a.master.isEmpty => q.id +: w.retinue.retinueOf(q).map(_.id)
      case _                             => Vector(a.id)
    guarded.map(g => hands.map(g.harms.from(_, since)).sum.toLong * t(BotParams.threatPct) * weight(g) / Percent.Whole / math.max(1, g.maxHp)).sum.toInt

  /**
   * 挨打的轻重（百分数，#1863 用户 12-09 定）：人（真人、人机）全算；宝宝按随从的价值 worthPet 折算——
   * 宝宝血少，挨一刀就是它血的二三成，不折算就和人机本人挨同样一刀一样重。guarded 里只有人和他们的宝宝（雇佣兵是人，全算）。
   */
  private def weight(g: Actor): Int = g match
    case _: Player => Percent.Whole
    case _         => t(BotParams.worthPet)

/**
 * 守点警戒（#1593 起站点上的组、试炼房共用一套，各处只是参数不同：守点组层 Formation 的 watch、post；#1710 从 BotAi.watch 原样搬来）：
 *  - 各自选，不按组共享：警戒中心 guard 格内的玩家都能打；自己或身边 help 格内同一边的人机挨打就记仇，追到离警戒中心 guard + 施法距离；
 *    #1542 起和守卫、宝宝护主共用 Actor.hitBy，30 秒内都记得；
 *  - 只打真人和真人的随从，不打怪；随从（宝宝，用户 12-07 #1737 起雇佣兵也当宝宝看）打我们才能打它（它先动手），
 *    #1851 起随从打我们时主人要在追打范围内才追（用户 12-09 16:08「道士躲在宝宝后面，人机不追出警戒范围」，代替 #1593 的主人站多远都追）；
 *  - 先打谁按对象价值和粘性（Targeting.choose，#1851 代替原来的 targetOrder）；
 *  - 目标出了上面的范围就放下，怎么收队是组层的事（Formation.disengage：守着的人在警戒圈外就瞬移回站点，用户 12-03 #1593）。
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
   * 能打的（原为卧龙山庄的规矩，用户 12-03 00:47 #1591：不按组共享目标，不能白嫖、不能拉出来单挑）：
   *  - 警戒：离警戒中心 guard 格内的玩家；
   *  - 仇恨：自己人（Formation.allies：自己和身边 help 格内同一边的人机，含他们的宝宝）30 秒内被谁打过（宝宝打的算主人），那人离警戒中心 guard + 施法距离以内；
   *  - 打我们的随从本身也算（它先动手）；它的主人在 guard + 施法距离以内也算（上一条）。
   *    #1851 起不再「主人站多远都追」（#1593）：用户 12-09 16:08 定「道士躲在宝宝后面，人机不追出警戒范围」，改成还手打随从；
   *    随从打掉的血也算主人的威胁（Valuer），主人走近了先打主人。
   */
  def pool(w: World, me: Player, mind: BotMind)(using BotTactics): Vector[Actor] =
    val at      = center(me, mind, f.post)
    val guard   = f.watch.guard
    val chase   = f.watch.chase
    val hitters = Sentry.hitters(w, f.allies(w, me))
    val grudge  = hitters.flatMap(w.retinue.ownerOf).map(_.id).toSet
    def eligible(a: Actor): Boolean =
      val d = at.chebyshev(a.cell)
      foe(w, me, a) && (d <= guard || (d <= chase && w.retinue.ownerOf(a).exists(o => grudge(o.id))))
    val people = w.players.filter(eligible).toVector
    // 随从当宝宝看（用户 12-07 #1737：雇佣兵也是，它先动手才打它）
    val pets = hitters.filter(a => a.master.isDefined && eligible(a))
    (people ++ pets).distinctBy(_.id)

  override protected def settle(me: Player, mind: BotMind, picked: Option[Actor]): Unit =
    mind.ground = picked.map(_ => center(me, mind, f.post))

  override def arena(mind: BotMind): Option[(Cell, Int)] = f.post match
    case Post.Fixed(at) => Some(at -> f.watch.guard)
    case Post.Roving    => mind.ground.map(_ -> f.watch.guard)

object Sentry:
  /** 30 秒内打过 bodies 里谁（含他们的随从）的：人或宝宝 */
  private def hitters(w: World, bodies: Vector[Player]): Vector[Actor] =
    (bodies ++ bodies.flatMap(w.retinue.retinueOf)).flatMap(_.recentHitter(w.now).flatMap(w.actor)).distinctBy(_.id)

/**
 * 护主（#1710，雇佣兵用，#1708）：跟着主人打。
 *  - 能打的：打主人的、打自己的（Grudge.Ms 内最后动手的那个）、主人正在打的、主人 escortLeash 格内怪身子的野怪（别人已归属的不打），还有正打着的；
 *    人身子的人机（猎人、强盗、卧龙）只在打了主人或自己、或主人在打它时才打（用户 12-07 #1737）；都要离主人 escortLeash 格内、是敌人
 *    （打人看护主那套：Hostility.isEnemy → Justice.defends，主人和平模式就不碰路人，#1438）；
 *  - 先打谁按对象价值（用户 12-07 定的仇恨顺序 打主人的 → 打自己的 → 主人的目标 → 附近的怪，#1851 起写成价值：
 *    打主人的加 worthHitMaster、主人的目标加 worthMasterTarget，打自己和主人掉的血算威胁）；#1860 起打主人的是硬规矩 urgent，
 *    worthHitMaster 在挑目标里不起作用，只抬高范围招落在他们身上的分；
 *  - 自己离主人超过 escortLeash 格（bot-rules.tsv）就没目标（组层带着走回主人身边）；主人不在本图、死了也没目标。
 */
object Bodyguard extends Targeting:

  def foe(w: World, me: Player, a: Actor): Boolean = Targeting.fair(w, me, a)

  private def master(w: World, me: Player): Option[Player] =
    val leash = botRule(BotRuleParams.escortLeash)
    me.master.flatMap(w.player).filter(m => !m.dead && w.present(m) && me.cell.chebyshev(m.cell) <= leash)

  def pool(w: World, me: Player, mind: BotMind)(using BotTactics): Vector[Actor] =
    val leash = botRule(BotRuleParams.escortLeash)
    master(w, me).fold(Vector.empty[Actor]) { m =>
      def ok(a: Actor): Boolean = a.id != m.id && m.cell.chebyshev(a.cell) <= leash && foe(w, me, a)
      val wild = w.monsters.filter(a => a.master.isEmpty && free(w, me, a)).toVector
      (mind.focus.toVector ++ m.recentHitter(w.now) ++ me.recentHitter(w.now) ++ m.foe(w.now)).flatMap(w.actor).++(wild).filter(ok).distinctBy(_.id)
    }

  override def bonus(w: World, me: Player, a: Actor)(using t: BotTactics): Int =
    me.master.flatMap(w.player).fold(0) { m =>
      (if hitsMaster(w, m, a) then t(BotParams.worthHitMaster) else 0) +
        (if m.foe(w.now).contains(a.id) then t(BotParams.worthMasterTarget) else 0)
    }

  /** 打主人的排第一、冷却里也马上回头（#1708；pool 已限在主人 escortLeash 格内，#1860） */
  override def urgent(w: World, me: Player, a: Actor): Boolean =
    me.master.flatMap(w.player).exists(hitsMaster(w, _, a))

  /** a 刚打过主人 m（Grudge.Ms 内） */
  private def hitsMaster(w: World, m: Player, a: Actor): Boolean =
    m.recentHitter(w.now).contains(a.id) || m.harms.from(a.id, w.now + (-Grudge.Ms)) > 0

  /** 不是别人的：没人归属，或归属者是主人这边（主人、他的队友，Hostility.allied） */
  private def free(w: World, me: Player, a: Actor): Boolean = a match
    case c: Claimable => w.vitals.claimant(c).forall(o => w.hostility.allied(me, o))
    case _            => true

/**
 * 追杀（#1723，赏金猎人用）：追着组层给的目标（追人组层 Pursue 给的 target：赏金猎人是悬赏的目标，活着、在本图才算）打。
 *  - 能打的：目标、打自己的（Grudge.Ms 内最后动手的）、目标带着的宝宝和雇佣兵（连它们的宝宝），还有正打着的；都要是敌人（人机一边不打安全区里的），不限距离；
 *  - 先打谁按对象价值（用户 12-07 定的先后 目标 → 打自己的 → 目标的随从，#1851 起写成价值：目标加 worthMark，打自己掉的血算威胁）；
 *    #1860 起目标是硬规矩 urgent，worthMark 在挑目标里不起作用，只抬高范围招落在他身上的分；
 *  - 都没有就没目标，照组层的差事走（走向目标，他在安全区里就走到离他最近的安全区外等）。
 */
final class Hunt(target: () => Option[Player]) extends Targeting:

  def foe(w: World, me: Player, a: Actor): Boolean = Targeting.fair(w, me, a)

  def pool(w: World, me: Player, mind: BotMind)(using BotTactics): Vector[Actor] =
    val mark = target()
    (mark.toVector ++ (mind.focus.toVector ++ me.recentHitter(w.now)).flatMap(w.actor) ++ mark.toVector.flatMap(w.retinue.retinueOf)).filter(foe(w, me, _)).distinctBy(_.id)

  override def bonus(w: World, me: Player, a: Actor)(using t: BotTactics): Int =
    if urgent(w, me, a) then t(BotParams.worthMark) else 0

  /** 悬赏的目标排第一（用户 12-07 定的先后，#1860 写成硬规矩） */
  override def urgent(w: World, me: Player, a: Actor): Boolean = target().exists(_.id == a.id)
