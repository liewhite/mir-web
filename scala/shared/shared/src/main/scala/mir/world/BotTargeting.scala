package mir.world

import mir.core.*
import mir.model.Job
import mir.rules.{BotTactics, Pace, SpellRules}
import mir.tuning.{BotParams, BotRivalry, BotRuleParams, Percent}

/**
 * 人机挑目标的策略（#1710）：个人打法层（BotAi）每次想事情问它「这一下打谁」，出招、喝药、走位不管目标是怎么挑的。
 * 用哪种由组层给（Crew.aim，#1743：按来路定）：守点的组守点警戒（Sentry）、跟着主人的护主（Bodyguard）、追人的追杀（Hunt）。
 *
 * #1851（用户 12-09 定）起分两步：
 *  - 谁「能打」是各策略自己的规矩（wants / pool）：差事（#1865：守点是警戒圈里的真人一家、护主照主人那一家的差事、追杀是悬赏目标一家，
 *    都另加和我们结了仇的人家，Houses）加拴绳（守点的不追出追打范围、护主的不离主人太远、追杀的整张图追）；
 *    人机自己的宝宝也照它的 wants 找目标（Bots.wants）；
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

  /**
   * 我此刻的差事加拴绳：一次想事情里先算好（和哪几家结了仇等），再对很多对象问。
   * 只管「该不该打」，活着、在本图、是敌人也在里面（foe）。
   */
  protected def duty(w: World, me: Player, mind: BotMind): Actor => Boolean

  /** 可能该打的（只为少扫几个），先后就是 pool 的先后（分一样时挑前面的） */
  protected def candidates(w: World, me: Player, mind: BotMind): Iterator[Actor]

  /** a 该不该打（我的宝宝找目标也问它，Bots.wants） */
  final def wants(w: World, me: Player, mind: BotMind, a: Actor): Boolean = duty(w, me, mind)(a)

  /** 此刻能打的（打分时攻击招只瞄这些） */
  final def pool(w: World, me: Player, mind: BotMind): Vector[Actor] =
    val ok = duty(w, me, mind)
    candidates(w, me, mind).filter(ok).toVector.distinctBy(_.id)

  /** a 算不算我的敌人（冲撞推得动、半月数人头、躲谁、范围招波及谁都按它） */
  def foe(w: World, me: Player, a: Actor): Boolean

  /** 策略另加的价值，挑目标和出招打分都算（护主：主人的目标） */
  def bonus(w: World, me: Player, a: Actor)(using BotTactics): Int = 0

  /**
   * 只加在出招打分上的价值（护主：打主人的；追杀：悬赏的目标）：硬规矩（urgent）认的对象挑目标时人人都有，
   * 加进挑目标的价值不但分不出高低，还会把「价值 ÷ 走过去的时间」压成只看远近（#1962：贴身的宝宝压过后面的人机本人），
   * 所以只抬高范围招落在他们身上的分
   */
  def castBonus(w: World, me: Player, a: Actor)(using BotTactics): Int = 0

  /**
   * 敌人（foe）里范围招要避开的（#1873）：打得到、却不该我打的。一次想事情里先算好、对很多对象问。
   * 守点和追杀为空（它们的敌人都是真人一边，擦到了也不影响谁记仇：人机只追动过它的）；护主是没结仇的人机、别人归属的怪。
   */
  def spares(w: World, me: Player, mind: BotMind): Actor => Boolean = _ => false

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
 *  - 基础：没主人的玩家角色（真人和人机）按职业（带宝宝的道士用 worthPetTaoist），有主人的人机（雇佣兵）worthHireling（#1962），
 *    宝宝（有主人的怪）worthPet，野怪 worthMonster；
 *  - 残血（血低于 switchLowHpPct）加 worthLowHp；
 *  - 威胁：threatMs 内打掉 guarded（我、同伴、主人和他们的宝宝）多少血，每打掉一人血上限的 1% 加 threatPct÷100（宝宝打的只记在主人头上，#1962），
 *    再按挨打的那个的轻重折算（#1863）：人（真人、人机）全算，宝宝只算 worthPet%；
 *  - 策略另加的（Targeting.bonus）。
 * 威胁只用来挑目标（apply），出招打分用不含威胁的 worth（用户 12-09 18:5x #1860 定）。一次想事情内按对象缓存。
 */
final class Valuer(w: World, me: Player, aim: Targeting, guarded: Vector[Actor])(using t: BotTactics):
  private val owns   = scala.collection.mutable.HashMap.empty[ActorId, Int]
  private val worths = scala.collection.mutable.HashMap.empty[ActorId, Int]
  private val totals = scala.collection.mutable.HashMap.empty[ActorId, Int]

  /** 挑目标用的价值：基础 + 残血 + 策略另加的 + 威胁 */
  def apply(a: Actor): Int = totals.getOrElseUpdate(a.id, own(a) + threat(a))

  /** 出招打分用的价值：基础 + 残血 + 策略另加的 + 只给出招的（不含威胁，#1860；castBonus 见 Targeting，#1962） */
  def worth(a: Actor): Int = worths.getOrElseUpdate(a.id, own(a) + aim.castBonus(w, me, a))

  private def own(a: Actor): Int = owns.getOrElseUpdate(a.id, base(a) + mir.rules.CastScore.lowHp(a.hp, a.maxHp) + aim.bonus(w, me, a))

  private def base(a: Actor): Int = a match
    case q: Player if q.master.isDefined => t(BotParams.worthHireling)
    case m: Monster if m.master.isDefined => t(BotParams.worthPet)
    case q: Player =>
      q.job match
        case Job.Warrior => t(BotParams.worthWarrior)
        case Job.Wizard  => t(BotParams.worthWizard)
        case Job.Taoist  => if w.retinue.petsOf(q).nonEmpty then t(BotParams.worthPetTaoist) else t(BotParams.worthTaoist)
    case _: Monster => t(BotParams.worthMonster)
    case _: Npc     => 0

  /**
   * 打掉的血 ÷ 血上限 × 100 是百分之几，再 × threatPct ÷ 100，再 × 挨打那个的轻重（weight）。玩家角色（真人、人机、雇佣兵）连他的随从
   * （宝宝、雇佣兵、雇佣兵的宝宝）打掉的一起算（主人躲在后面放宝宝打，主人也是威胁）；宝宝打的只记在主人头上，宝宝自己没有威胁
   * （#1962 用户 12-14 定：原来宝宝和主人各算一遍，宝宝贴身时压过主人）；主人不在本图的宝宝算它自己打的
   */
  private def threat(a: Actor): Int =
    val since = w.now + (-t(BotParams.threatMs))
    val hands: Vector[Actor] = a match
      case q: Player                                          => q +: w.retinue.retinueOf(q)
      case m: Monster if m.master.flatMap(w.player).isDefined => Vector.empty
      case _                                                  => Vector(a)
    val vs = mir.tuning.Tuning.current.damageVs
    // 打掉的血按伤害系数表折回不乘系数的数（#1918）：人打人减半后威胁的分量照旧，挑目标不跟着变
    def drained(g: Actor, h: Actor): Long = vs.atFull(w.vitals.partyOf(h), w.vitals.partyOf(g), g.assaults.from(h.id, since).toLong)
    guarded.map(g => hands.map(drained(g, _)).sum * t(BotParams.threatPct) * weight(g) / Percent.Whole / math.max(1, g.maxHp)).sum.toInt

  /**
   * 挨打的轻重（百分数，#1863 用户 12-09 定）：人（真人、人机）全算；宝宝按随从的价值 worthPet 折算——
   * 宝宝血少，挨一刀就是它血的二三成，不折算就和人机本人挨同样一刀一样重。guarded 里只有人和他们的宝宝（雇佣兵是人，全算）。
   */
  private def weight(g: Actor): Int = g match
    case _: Player => Percent.Whole
    case _         => t(BotParams.worthPet)

/**
 * 守点警戒（#1593 起站点上的组、试炼房共用一套，各处只是参数不同：守点组层 Formation 的 watch、post；#1710 从 BotAi.watch 原样搬来）：
 *  - 各自选，不按组共享：领头的真人站在警戒中心 guard 格内，他一家（他和他的宝宝、雇佣兵）都能打；动过自己或身边 help 格内同一边的人机
 *    （连他们的宝宝）的人家（Houses，30 秒内；#1873 用户 12-09 定只认对方动过我们，范围招误伤的路人不追）也能打，
 *    正打着的那个接着打（打过你、你退到圈外还在追打范围里就接着追，#1865 A 条）；成员都要在离警戒中心 guard + 施法距离以内（追打范围）；
 *  - 只打真人和真人的随从，不打怪；领头的人不在警戒圈里、也没结仇的一家不打（宝宝、雇佣兵自己走进圈也不打，用户 12-07 #1737）；
 *    随从打了我们就结了仇，主人要在追打范围内才追（用户 12-09 16:08「道士躲在宝宝后面，人机不追出警戒范围」，#1851）；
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
   * 能打的（原为卧龙山庄的规矩，用户 12-03 00:47 #1591：不按组共享目标，不能白嫖、不能拉出来单挑；#1865 按家算）：真人一家的成员，
   * 离警戒中心 guard + 施法距离以内，而且这一家——
   *  - 警戒：领头的真人离警戒中心 guard 格内；或
   *  - 仇恨：30 秒内动过自己人（Formation.allies：自己和身边 help 格内同一边的人机，连他们的宝宝）。只认对方动手（#1873）：
   *    我们的范围招擦到警戒圈外看热闹的人，不算结仇；
   *  - 正打着的：打了你、你退到圈外，还在追打范围里就接着追（#1865 A 条，用户认可；#1873 起不靠「我们打过他」算仇，靠它们还锁着他）。
   * 所以道士躲在圈外放宝宝打：宝宝在追打范围里就打宝宝，道士走进追打范围就打道士（随从打掉的血也算主人的威胁，Valuer）。
   */
  protected def duty(w: World, me: Player, mind: BotMind): Actor => Boolean =
    val at     = center(me, mind, f.post)
    val guard  = f.watch.guard
    val chase  = f.watch.chase
    val grudge = w.houses.feuds(f.allies(w, me))
    a =>
      at.chebyshev(a.cell) <= chase && foe(w, me, a) &&
        w.retinue.personOf(a).exists(head => mind.focus.contains(a.id) || at.chebyshev(head.cell) <= guard || grudge.struckUs(a))

  /** 本图各个真人一家：领头的在前、随从跟在后面 */
  protected def candidates(w: World, me: Player, mind: BotMind): Iterator[Actor] =
    w.players.iterator.flatMap(p => w.houses.members(House(p.id)))

  override protected def settle(me: Player, mind: BotMind, picked: Option[Actor]): Unit =
    mind.ground = picked.map(_ => center(me, mind, f.post))

  override def arena(mind: BotMind): Option[(Cell, Int)] = f.post match
    case Post.Fixed(at) => Some(at -> f.watch.guard)
    case Post.Roving    => mind.ground.map(_ -> f.watch.guard)

/**
 * 护主（#1710，雇佣兵用，#1708）：跟着主人打。
 *  - 能打的：照主人那一家的差事（Houses.PersonDuty，#1865）——和这一家（主人、他的宝宝、所有雇佣兵和它们的宝宝）结了仇的、
 *    主人正在打的那一家、野怪（别人已归属的不打），还有正打着的；
 *    人身子的人机（猎人、强盗、卧龙）只在结了仇、或主人在打它时才打（用户 12-07 #1737）；都要离主人 escortLeash 格内、是敌人
 *    （打人看护主那套：Hostility.isEnemy → Justice.defends，主人和平模式就不碰路人，#1438）；
 *  - 先打谁按对象价值（用户 12-07 定的仇恨顺序 打主人的 → 打自己的 → 主人的目标 → 附近的怪，#1851 起写成价值：
 *    打主人的加 worthHitMaster、主人的目标加 worthMasterTarget，打自己和主人掉的血算威胁）；#1860 起打主人的是硬规矩 urgent
 *    （#1962 起按家认：宝宝咬了主人，它的主人也算），
 *    worthHitMaster 在挑目标里不起作用，只抬高范围招落在他们身上的分；
 *  - 自己离主人超过 escortLeash 格（bot-rules.tsv）就没目标（组层带着走回主人身边）；主人不在本图、死了也没目标。
 */
object Bodyguard extends Targeting:

  def foe(w: World, me: Player, a: Actor): Boolean = Targeting.fair(w, me, a)

  private def master(w: World, me: Player): Option[Player] =
    val leash = botRule(BotRuleParams.escortLeash)
    me.master.flatMap(w.player).filter(m => !m.dead && w.present(m) && me.cell.chebyshev(m.cell) <= leash)

  protected def duty(w: World, me: Player, mind: BotMind): Actor => Boolean =
    val leash = botRule(BotRuleParams.escortLeash)
    master(w, me).fold[Actor => Boolean](_ => false) { m =>
      val mine = entitled(w, me, mind, m)
      a => a.id != m.id && m.cell.chebyshev(a.cell) <= leash && foe(w, me, a) && mine(a)
    }

  /**
   * 不管拴绳，这个对象轮不轮得到我打：正打着的、主人一家的差事认的（记着仇的、主人正打着的那家）、没归别人的野怪。
   * 主人不在身边时只认正打着的。
   */
  private def entitled(w: World, me: Player, mind: BotMind, m: Player): Actor => Boolean =
    val house = w.houses.PersonDuty(m)
    val rival = rivals(w, me, m)
    a => mind.focus.contains(a.id) || house.provoked(a) || (!w.houses.headed(a) && free(w, me, a)) || rival(a)

  /**
   * 别的人机一家（领头的是没主人的人机）按打法表 escortBots 另认能打的（#1962 用户 12-14 定）：还手 = 不另认（只靠上面的仇），
   * 盯上就打 = 那一家里有谁正锁定着主人一家的，主动打 = 都认。真人一家不经这里。
   * 两档都只认没归别人的（#1968：路人正打着的站点人机不去抢，免得那家人机转去追路人；记了仇的照样由 provoked 认）。
   */
  private def rivals(w: World, me: Player, m: Player): Actor => Boolean =
    val mode = me match
      case b: Bot => BotAi.tactics(b)(BotParams.escortBots)
      case _      => BotRivalry.Retaliate
    def unclaimedBot(a: Actor): Boolean =
      w.retinue.ownerOf(a).exists { case _: Bot => true; case _ => false } && free(w, me, a)
    mode match
      case BotRivalry.Retaliate => _ => false
      case BotRivalry.Always    => unclaimedBot
      case BotRivalry.Locked =>
        val ours = w.houses.of(m)
        def eyeing(x: Actor): Option[ActorId] = x match
          case p: Player  => p.foe(w.now)
          case k: Monster => k.target
          case _          => None
        a => unclaimedBot(a) && w.houses.members(w.houses.of(a)).exists(x => eyeing(x).flatMap(w.actor).exists(w.houses.of(_) == ours))

  /**
   * 范围招要避开的（#1873）：敌人里轮不到我打的——没结仇的人机（擦到就结仇，等于绕开 #1737「雇佣兵不主动打人机」）、
   * 别人已归属的怪。不看拴绳：离主人远一点的野怪顺带打到无妨。主人不在身边时没有目标、不放招，不用避。
   */
  override def spares(w: World, me: Player, mind: BotMind): Actor => Boolean =
    master(w, me).fold[Actor => Boolean](_ => false) { m =>
      val mine = entitled(w, me, mind, m)
      a => !mine(a)
    }

  /** 正打着的、打主人和打自己的、主人的目标在前，再是本图全部 */
  protected def candidates(w: World, me: Player, mind: BotMind): Iterator[Actor] =
    val m = me.master.flatMap(w.player)
    (mind.focus.iterator ++ m.flatMap(_.recentHitter(w.now)) ++ me.recentHitter(w.now) ++ m.flatMap(_.foe(w.now))).flatMap(w.actor) ++ w.eachActor

  override def bonus(w: World, me: Player, a: Actor)(using t: BotTactics): Int =
    me.master.flatMap(w.player).fold(0)(m => if m.foe(w.now).contains(a.id) then t(BotParams.worthMasterTarget) else 0)

  override def castBonus(w: World, me: Player, a: Actor)(using t: BotTactics): Int =
    if urgent(w, me, a) then t(BotParams.worthHitMaster) else 0

  /** 打主人的排第一、冷却里也马上回头（#1708；pool 已限在主人 escortLeash 格内，#1860） */
  override def urgent(w: World, me: Player, a: Actor): Boolean =
    me.master.flatMap(w.player).exists(hitsMaster(w, _, a))

  /**
   * a 这一家刚打过主人 m（Grudge.Ms 内）：按家认（#1962 用户 12-14 定），宝宝咬了主人，它的主人和同一家的都算「打主人的」
   * （原来只认动手的那个，站在后面放宝宝的人机本人轮不到打）
   */
  private def hitsMaster(w: World, m: Player, a: Actor): Boolean =
    m.assaults.byAny(Set(w.houses.of(a)), w.now + (-Grudge.Ms))

  /** 不是别人的：没人归属，或归属者是主人这边（主人、他的队友，Hostility.allied） */
  private def free(w: World, me: Player, a: Actor): Boolean = a match
    case c: Claimable => w.vitals.claimant(c).forall(o => w.hostility.allied(me, o))
    case _            => true

/**
 * 追杀（#1723，赏金猎人用）：追着组层给的目标（追人组层 Pursue 给的 target：赏金猎人是悬赏的目标，活着、在本图才算）打。
 *  - 能打的：目标一家（他和他带着的宝宝、雇佣兵、雇佣兵的宝宝）、30 秒内动过我这一家（我和我的宝宝）的（Houses，#1865；
 *    #1873 用户 12-09 定只认对方动手：打悬赏目标时范围招擦到的路人不追），还有正打着的；
 *    都要是敌人（人机一边不打安全区里的），不限距离；
 *  - 先打谁按对象价值（用户 12-07 定的先后 目标 → 打自己的 → 目标的随从，#1851 起写成价值：目标加 worthMark，打自己掉的血算威胁）；
 *    #1860 起目标是硬规矩 urgent，worthMark 在挑目标里不起作用，只抬高范围招落在他身上的分；
 *  - 都没有就没目标，照组层的差事走（走向目标，他在安全区里就走到离他最近的安全区外等）。
 */
final class Hunt(target: () => Option[Player]) extends Targeting:

  def foe(w: World, me: Player, a: Actor): Boolean = Targeting.fair(w, me, a)

  /** 先判便宜的（目标一家、正打着的、动过我们的），最后才判敌我（要拼两边外观、查安全区，#1873） */
  protected def duty(w: World, me: Player, mind: BotMind): Actor => Boolean =
    val mark   = target().map(w.houses.of)
    val grudge = w.houses.feuds(List(me))
    a => (mark.contains(w.houses.of(a)) || mind.focus.contains(a.id) || grudge.struckUs(a)) && foe(w, me, a)

  /** 目标一家、正打着的、打我的在前，再是动过我们的那几家（不再扫整张图，#1873：duty 认的只有这些） */
  protected def candidates(w: World, me: Player, mind: BotMind): Iterator[Actor] =
    target().iterator.flatMap(t => w.houses.members(w.houses.of(t))) ++
      (mind.focus.iterator ++ me.recentHitter(w.now)).flatMap(w.actor) ++
      w.houses.feuds(List(me)).strikers.iterator.flatMap(w.houses.members)

  override def castBonus(w: World, me: Player, a: Actor)(using t: BotTactics): Int =
    if urgent(w, me, a) then t(BotParams.worthMark) else 0

  /** 悬赏的目标排第一（用户 12-07 定的先后，#1860 写成硬规矩） */
  override def urgent(w: World, me: Player, a: Actor): Boolean = target().exists(_.id == a.id)
