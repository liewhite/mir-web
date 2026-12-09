package mir.auto

import mir.core.*
import mir.data.{Catalog, ItemDef, ItemKind, ScrollEffect}
import mir.model.*
import mir.protocol.{ActorView, GroundThing, GroundView, Look, RefuseKind, SwordState}
import mir.rules.{Board, BotTactics, CastScore, Drugs, AutoRules, GearTiers, PickupClass, PotionTier, Refill, Rng, Room, SpellRules, SwordRules}
import mir.tuning.{BotParams, BotPlay, Versus}
import mir.data.Span
import mir.data.DrugRule
import mir.model.{Reagent, Skill}
import mir.view.ViewState
import mir.terrain.{MeleeReach, Path, Reach, Stride}
import mir.rules.SkillCost

/** 挂机这一刻要发的指令：客户端照着发和手动操作同一条 GameCmd，服务端照常校验执行。 */
enum Order:
  /** 喝药、用随机卷（quiet：用不了服务端不回原因） */
  case Use(uid: ItemUid, quiet: Boolean)
  /** 朝 dir 普通攻击 target */
  case Strike(dir: Dir, target: ActorId)
  /** 放技能（quiet 同上） */
  case Cast(skill: Skill, target: Option[ActorId], cell: Cell, quiet: Boolean)
  /** 迈一下：跑两格或走一格（#1622） */
  case Step(stride: Stride)
  /** 捡脚下的这几件 */
  case Collect(items: Set[GroundId])
  /** 在聊天栏提示玩家（红字） */
  case Warn(text: String)

/** 挂机正在做的一件事。 */
enum Chore:
  case Idle
  /** 走过去打这个目标直到它死 */
  case Hunt(target: ActorId)
  /** 持续施法（#1308）：站着对目标一直放这个攻击技能，直到它死、走出施法范围或放不出来 */
  case Barrage(target: ActorId, skill: Skill)
  /** 智能挂机（#1834，法师道士）：打这个目标，每一下照 bot-tactics.tsv「挂机」列的出招先后挑技能 */
  case Tactic(target: ActorId)
  /** 走过去捡这件东西 */
  case Fetch(item: GroundId)

  /** 正在打的目标 */
  def foe: Option[ActorId] = this match
    case Hunt(t)       => Some(t)
    case Barrage(t, _) => Some(t)
    case Tactic(t)     => Some(t)
    case _             => None

  /** 同样的打法换个目标（#1751 还手改打宝宝的主人）；捡东西、闲着不变 */
  def aimAt(id: ActorId): Chore = this match
    case Hunt(_)       => Hunt(id)
    case Barrage(_, k) => Barrage(id, k)
    case Tactic(_)     => Tactic(id)
    case c             => c

/** 发出去、等服务端回音的一条指令：回音是「不行」（Refused）时要停下的那几种。 */
enum Echo:
  /** 持续施法对 target 放的这一下（可能是冷却时补上的别的技能，#1770） */
  case Barrage(target: ActorId, skill: Skill)
  /** 智能挂机打 target 放的这一下（#1834） */
  case Tactic(target: ActorId, skill: Skill)
  case Random
  case Flee

/**
 * 挂机的记忆（客户端一个角色一份，换图、死了照下面的规则清）。全是挂机自己的节奏：上次喝药、每个自动技能上次试的时刻……
 * 服务端不再记这些（#1483 之前在服务端 Player 上）。
 */
final case class Pilot(
    chore: Chore = Chore.Idle,
    /** 玩家亲手走动后的一小段时间里不自动走动（免得和摇杆抢） */
    manualUntil: Millis = Millis.zero,
    /** 上次自动喝普通药 */
    lastPotion: Option[Millis] = None,
    /** 上次自动喝救急药（#1482，和普通药分开计）和那口药喝下去预计的血量（#1600） */
    lastRescue: Option[RescueSip] = None,
    /** 每个自动技能（含自动开烈火、逐日）上次尝试的时刻（不管成没成，隔一会儿再试） */
    tried: Map[Skill, Millis] = Map.empty,
    /**
     * 持续施法、智能挂机里因缺东西（没蓝、没符）放不出来的攻击技能和时刻：BarrageRetryMs 内不再拿它打。
     * 和 tried 分开记（#1860）：以前一张表管两件事，自动施毒试一下就把施毒术当成「刚缺东西」。
     */
    starved: Map[Skill, Millis] = Map.empty,
    /** 持续施法最近亲手用的攻击技能：自动打怪、还手时接着用它（#1308） */
    barrageSkill: Option[Skill] = None,
    /** 自动随机（#1350）上次用卷的时刻：之后不久的到达是自己飞来的，落进安全区也接着飞 */
    flewAt: Option[Millis] = None,
    /** 自动随机飞不了之后，到这个时刻前不再试 */
    flyPausedUntil: Millis = Millis.zero,
    /** 血少自动随机（#1482）到这个时刻前不再飞 */
    fleeNextAt: Millis = Millis.zero,
    /** 新挨的打是谁打的（看过就清掉，下次只认新挨的打） */
    hitBy: Option[ActorId] = None,
    /** 因被打还手而在打的那个（#1751）：是人机的宝宝时，它主人一可打就改打主人；亲手出手、换图就清掉 */
    retort: Option[ActorId] = None,
    /** 刚发了捡取的地上物品：等服务端回音期间不再去捡 */
    collecting: Map[GroundId, Millis] = Map.empty,
    /** 下一次闲着挑事做（找怪、找东西要寻路，不用每帧都找） */
    nextLook: Millis = Millis.zero,
    awaiting: Option[(Echo, Millis)] = None,
    /** 刚发出的自动技能和发出时刻：等自己进施法动作的回音，确认服务端放出来了（#1489） */
    castSent: Option[(Skill, Millis)] = None,
    /** 上一次发出后没等到回音的自动技能（服务端正忙丢掉了，或没符等静默不行）：再没回音就照原间隔重试 */
    unechoed: Set[Skill] = Set.empty,
    /** 智能挂机放下的走不到的怪（没招可放、要上去砍却没路）和放下的时刻：BarrageRetryMs 内自动打怪不再挑它（#1839） */
    shunned: Map[ActorId, Millis] = Map.empty
):
  /** 玩家亲手走动、亲手打：挂机手上的事放下，静下 ManualQuietMs 前不自动走动（自动技能不等，见 step） */
  def handMoved(now: Millis): Pilot = copy(chore = Chore.Idle, manualUntil = now + Pilot.ManualQuietMs, awaiting = None, retort = None)

  /** 挨了 by 的打 */
  def struck(by: ActorId): Pilot = copy(hitBy = Some(by))

  /** 换了图（含同图传送）、死了：手上的事都放下 */
  def reset: Pilot = copy(chore = Chore.Idle, hitBy = None, retort = None, collecting = Map.empty, awaiting = None, castSent = None, shunned = Map.empty)

/**
 * 一口救急药：什么时刻喝的、喝下去预计到多少血（当时的血 + 药量）。
 * 服务端回音（EchoMs）到之前客户端看到的还是喝之前的血，这段时间按预计的血判断要不要再喝红药、要不要飞（#1600）。
 */
final case class RescueSip(at: Millis, hpAfter: Int)

object Pilot:
  import AutoRules.{CastRetryMs, HealBelowPercent, HealRetryMs, ReHideAfterMs}

  // 下面这些数在 auto.tsv（#1582），每次现查，页面收到新表马上按新数

  /** 亲手走动、亲手打后多久不自动走动（自动打怪、捡东西、随机） */
  def ManualQuietMs: Long = AutoRules.ManualQuietMs.toLong

  /**
   * 发出指令到服务端回音（改了包裹、被拒）最多等多久：期间同一件事不再发（药、随机卷不重复用，捡过的不再去），
   * 被拒的回音在这段时间里到才算是这条指令的。
   */
  def EchoMs: Long = AutoRules.EchoMs.toLong

  /** 自动随机后多久内到达的算自己飞来的（落进安全区接着飞） */
  def FlightEchoMs: Long = AutoRules.FlightEchoMs.toLong

  /** 闲着时隔多久挑一次下一件事 */
  def LookEveryMs: Long = AutoRules.LookEveryMs.toLong

  /** 自动打怪一次最多试几只怪的路（由近到远），免得周围怪多又都走不到时每次算一堆路 */
  private def HuntTries: Int  = AutoRules.HuntTries
  private def PathNodes: Int  = AutoRules.PathNodes
  private def LootRadius: Int = AutoRules.LootRadius

  /** 这一步攒下的：新的记忆、要发的指令、出过手没有（一步只出一次手） */
  private final case class Turn(m: Pilot, orders: Vector[Order] = Vector.empty, acted: Boolean = false):
    def say(o: Order*): Turn = copy(orders = orders ++ o)
    def act(o: Order*): Turn = copy(orders = orders ++ o, acted = true)
    def mind(f: Pilot => Pilot): Turn = copy(m = f(m))

  /**
   * 挂机走一步（客户端每帧调）：自动喝药、血少随机、自动技能、手上的事（打怪、持续施法、捡东西）、闲着挑下一件事。
   * 照 #1483 之前服务端 AutoPlay 的规则，数值、间隔见 AutoRules。
   */
  def step(s: Sight, m: Pilot, hand: Hand): (Pilot, Vector[Order]) =
    if s.me.dead then (m.reset, Vector.empty)
    else
      val t0 = Turn(
        castEcho(s, m.copy(collecting = m.collecting.filter((_, at) => s.now - at < EchoMs), awaiting = m.awaiting.filter((_, at) => s.now - at < EchoMs)))
      )
      val t1 = chargeUp(s, flee(s, potions(s, t0)))
      // 占动作的自动技能让着亲手操作（#1609）：动作空出来的这一帧玩家要用（hand 不是 Free）就给玩家，
      // 玩家没要用就马上放，不等静下 ManualQuietMs（#1610）；喝药、开烈火、血少随机（捏张卷一下，不站桩）照旧
      val t2 = if s.ready && !t1.acted && hand == Hand.Free then autoCast(s, t1) else t1
      val t3 = if s.ready && !t2.acted && hand == Hand.Free then chore(s, t2) else t2
      (t3.m, t3.orders)

  /**
   * 服务端说「不行」（Refused）：刚发的持续施法因缺东西（没蓝、没符）放不出来就停下、记下时刻（这一阵自动打怪先用普通攻击）；
   * 缺东西的是冷却时补上的那个技能（#1770）就只记下它的时刻（这一阵不再拿它补），持续施法接着等原技能冷却。
   * 别的不行（目标在服务端已经死了、站位差一格太远，客户端看到的比服务端晚一拍）只放下这只目标，下一只照样站着放（#1492）。
   * 刚用的随机卷飞不了（这张图不让随机），提示一次，过 RandomRetryMs 再试。别的不管。
   */
  def refused(why: String, kind: RefuseKind, now: Millis, m: Pilot): (Pilot, Vector[Order]) =
    val retry = s"（${AutoRules.RandomRetryMs / 1000} 秒后再试）"
    m.awaiting.filter((_, at) => now - at < EchoMs).map(_._1) match
      case Some(Echo.Barrage(target, skill)) =>
        val starved = m.starved.updated(skill, now)
        (kind, m.chore) match
          case (RefuseKind.Shortage, Chore.Barrage(_, main)) if main != skill =>
            (m.copy(starved = starved, awaiting = None), Vector.empty)
          case (RefuseKind.Shortage, _) =>
            (m.copy(chore = Chore.Idle, starved = starved, awaiting = None), Vector(Order.Warn(s"持续施法停了：$why")))
          case (RefuseKind.Other, Chore.Barrage(`target`, _)) => (m.copy(chore = Chore.Idle, awaiting = None), Vector.empty)
          case (RefuseKind.Other, _)                          => (m.copy(awaiting = None), Vector.empty)
      // 智能挂机（#1834）：缺东西只记下这个技能（BarrageRetryMs 内不再挑它，接着试下一招）；
      // 别的不行（目标刚死、差一格太远、被挡住）放下这只目标，这一阵自动打怪不再挑它（#1860：以前闲下来又挑上同一只、反复放反复被拒）
      case Some(Echo.Tactic(target, skill)) =>
        val m1 = m.copy(awaiting = None)
        (kind, m.chore) match
          case (RefuseKind.Shortage, _)              => (m1.copy(starved = m.starved.updated(skill, now)), Vector.empty)
          case (RefuseKind.Other, Chore.Tactic(`target`)) => (avoid(now, m1.copy(chore = Chore.Idle), Seq(target)), Vector.empty)
          case (RefuseKind.Other, _)                 => (avoid(now, m1, Seq(target)), Vector.empty)
      case Some(Echo.Random) =>
        (m.copy(flyPausedUntil = now + AutoRules.RandomRetryMs, awaiting = None), Vector(Order.Warn(s"自动随机停了：$why$retry")))
      case Some(Echo.Flee) =>
        (m.copy(fleeNextAt = now + AutoRules.RandomRetryMs, awaiting = None), Vector(Order.Warn(s"血少自动随机没飞：$why$retry")))
      case None => (m, Vector.empty)

  /**
   * 亲手放了一个技能：开着持续施法、是攻击技能、对着能打的目标，就转成对它持续施法（取代原来在打的）。
   * 别的技能（治愈、加防、施毒……）不打断正在进行的持续施法。被拒由 refused 停下。
   */
  def castByHand(s: Sight, m: Pilot, skill: Skill, target: Option[ActorId]): Pilot =
    target.flatMap(actor(s, _)).filter(t => s.view.settings.sustainCast && AutoRules.Sustained(skill) && s.canAttack(t)) match
      case Some(t) => m.copy(chore = Chore.Barrage(t.id, skill), barrageSkill = Some(skill), awaiting = Some(Echo.Barrage(t.id, skill) -> s.now), retort = None)
      case None    => m

  /**
   * 一个蓄力技能的「冷却好了自动开」：哪个设置开关管它、服务端发来的剑术状态里怎么看它已经蓄好。
   * 烈火剑法（#1514）、逐日剑法（#1764，用户 12-08 要照自动烈火加）。
   */
  private final case class AutoCharge(skill: Skill, on: CharSettings => Boolean, ready: SwordState => Boolean)

  private val autoCharges: List[AutoCharge] = List(
    AutoCharge(Skill.SunSword, _.autoSunSword, _.sunReady),
    AutoCharge(Skill.FireSword, _.autoFireSword, _.fireReady)
  )

  /**
   * 亲手或自动普通攻击前要先开的蓄力技能（战士设置「烈火/逐日冷却好了自动开」）：学会了、没开着、不在冷却。
   * 开蓄力不占动作，和这一刀一起发。
   */
  def chargeFirst(s: Sight): List[Order] =
    autoCharges
      .filter(c => c.on(s.view.settings) && !c.ready(s.view.sword) && knows(s, c.skill) && !s.view.cooldowns.get(c.skill.id).exists(_ > s.now))
      .map(c => Order.Cast(c.skill, None, s.me.cell, quiet = true))

  /**
   * 「烈火（逐日）冷却好了自动开」：冷却一好就开，不管在打怪还是闲着（用户 12-01 #1514 定）。
   * 开着的烈火要贴身那一刀才打出去，隔一格出刺杀时一直留着、冷却照走，贴身用掉后马上又开上（攒双烈火，照原版冷却从开的那一刻算）；
   * 开着的逐日在锁定的目标进了面前一条线里就打出去（见 meleeReach）。
   * 不占动作，但要等上一刀做完（出刀中服务端不收施法）；发出后 EchoMs 内等服务端回状态，不重复发。
   */
  private def chargeUp(s: Sight, t: Turn): Turn =
    if !s.ready then t
    else
      chargeFirst(s).collect { case o @ Order.Cast(k, _, _, _) if t.m.tried.get(k).forall(s.now - _ >= EchoMs) => k -> o }
        .foldLeft(t) { case (acc, (k, o)) => acc.say(o).mind(m => m.copy(tried = m.tried.updated(k, s.now))) }

  /**
   * 近身出刀能打多远（挂机和亲手攻击共用）：刺杀学了且开着是贴身或隔一格直线；逐日剑法蓄好了是面前一条线（SwordRules.SunReach 格，#1764）。
   */
  def meleeReach(view: ViewState): Reach =
    Reach.of(view.sword.longHitOn, view.skills.exists(_.id == Skill.LongHit.id), Option.when(view.sword.sunReady)(SwordRules.SunReach))

  // ---------------- 喝药、血少随机 ----------------

  /**
   * 血蓝低于设定的百分比自动喝药（#1482 分档）：血低于救急线先喝一口回的救急药（太阳水类），
   * 还低于红药线再喝普通红药；红药档只喝普通药。蓝不分档：普通蓝药优先，没有才用救急药。
   * 普通药每 PotionGapMs 最多一次、且待回池快回完了才续（#1728），救急药另计（RescueGapMs）。这张图不许喝的药不喝（试炼房只许蓝药，#1515、#1562）。
   */
  private def potions(s: Sight, t: Turn): Turn =
    val drugs = s.view.map.flatMap(s.catalog.map).fold(DrugRule.Any)(Drugs.at)
    s.view.stats.fold(t) { st =>
      val set  = s.view.settings
      val have = carried(s).collect { case (uid, _, k: ItemKind.Potion) if drugs.permits(k) => uid -> k }
      def low(cur: Int, max: Int, pct: Int): Boolean = pct > 0 && cur * 100 < max * pct
      def since(at: Option[Millis], ms: Long): Boolean = at.forall(s.now - _ >= ms)
      val rescue = Option.when(since(t.m.lastRescue.map(_.at), AutoRules.RescueGapMs) && low(st.hp.value, st.stats.maxHp, set.rescueHpPercent))(
        AutoRules.pickPotion(have, PotionTier.Rescue, _.hp)
      ).flatten
      val t1 = rescue.fold(t) { uid =>
        val after = st.hp.value + have.collectFirst { case (`uid`, k) => k.hp }.getOrElse(0)
        t.say(Order.Use(uid, quiet = true)).mind(_.copy(lastRescue = Some(RescueSip(s.now, after))))
      }
      // 救急药一口就回（服务端 useItem 照药上写的量回）：回音到之前按预计的血算，喝完还低再喝红药
      val hpNow = hpSeen(s, t1.m, st.hp.value)
      if !since(t1.m.lastPotion, AutoRules.PotionGapMs) then t1
      else
        // 普通药只是攒进待回池、不会回得更快：池里还够回一拍以上就先不续（Refill.runningLow，#1728），免得血满时多攒的作废
        val hp = Option.when(Refill.runningLow(st.drugHp, st.level) && low(hpNow, st.stats.maxHp, set.autoHpPercent))(
          AutoRules.pickPotion(have, PotionTier.Regular, _.hp)
        ).flatten
        val mp = Option.when(Refill.runningLow(st.drugMp, st.level) && low(st.mp.value, st.stats.maxMp, set.autoMpPercent))(
          AutoRules.pickPotion(have, PotionTier.Regular, _.mp).orElse(AutoRules.pickPotion(have, PotionTier.Rescue, _.mp))
        ).flatten
        val drinks = List(hp, mp).flatten.distinct
        if drinks.isEmpty then t1 else t1.say(drinks.map(Order.Use(_, quiet = true))*).mind(_.copy(lastPotion = Some(s.now)))
    }

  /**
   * 喝红药前看的血：刚喝的救急药还没传回来时（EchoMs 内）按那口药预计的血算，免得救急药够了还多喝一口红药；过了回音就看真实血量。
   * 每口药按喝时的真实血量重算预计值，所以一直喝也不会一直按老的预计值算（#1600）。
   */
  private def hpSeen(s: Sight, m: Pilot, hp: Int): Int =
    m.lastRescue.filter(r => s.now - r.at < EchoMs).fold(hp)(r => hp max r.hpAfter)

  /**
   * 血少自动随机（#1482）：喝完药血还低于设定就用一张随机传送卷飞走，不要求开着自动打怪；安全区里、不许随机的图（试炼房等，#1560）不飞。
   * 只看现在的血，和喝药各管各的（用户 12-03 #1600 定：以前刚喝过救急药就等它回到血上再看，救急药每秒一口时永远不飞）。
   * 飞完隔 FleeGapMs 才会再飞；身上只有卷包时拆包后只等回音就用卷（#1600）；没卷提示一次，RandomRetryMs 后再试。
   */
  private def flee(s: Sight, t: Turn): Turn =
    val pct = s.view.settings.fleeHpPercent
    val low = s.view.stats.exists(st => st.hp.value * 100 < st.stats.maxHp * pct)
    if pct <= 0 || !low || s.now < t.m.fleeNextAt || s.inSafeZone(s.me.cell) || s.randomRefusal.isDefined then t
    else
      randomScroll(s) match
        case Some(Flight(uid, unpack)) =>
          val gap = if unpack then EchoMs else AutoRules.FleeGapMs.toLong
          t.act(Order.Use(uid, quiet = false))
            .mind(_.copy(fleeNextAt = s.now + gap, chore = Chore.Idle, awaiting = Some(Echo.Flee -> s.now)))
        case None =>
          t.say(Order.Warn(s"血少自动随机没飞：包里没有随机传送卷（${AutoRules.RandomRetryMs / 1000} 秒后再试）"))
            .mind(_.copy(fleeNextAt = s.now + AutoRules.RandomRetryMs))

  // ---------------- 手上的事 ----------------

  private def chore(s: Sight, t0: Turn): Turn =
    val t = toMaster(s, t0)
    t.m.chore match
      case Chore.Hunt(target)           => hunt(s, t, target)
      case Chore.Barrage(target, skill) => barrage(s, t, target, skill)
      case Chore.Tactic(target)         => tactic(s, t, target)
      case Chore.Fetch(item)            => fetch(s, t, item)
      case Chore.Idle                   => idle(s, t)

  private def free(s: Sight, m: Pilot): Boolean = s.now >= m.manualUntil

  private def idleNow(t: Turn): Turn = t.mind(_.copy(chore = Chore.Idle))

  private def hunt(s: Sight, t: Turn, id: ActorId): Turn =
    actor(s, id).filter(still(s, t.m)).fold(idleNow(t))(melee(s, t, _))

  /**
   * 自动打怪、智能挂机接着打 a：还能打，而且没归别人（打的过程中被别人抢到归属就放手，同挑怪时的 prey，#1860）；
   * 还手打的（它先打我）不管归属。
   */
  private def still(s: Sight, m: Pilot)(a: ActorView): Boolean =
    s.canAttack(a) && (m.retort.contains(a.id) || a.claim.forall(ours(s, _)))

  /**
   * 普通攻击 a 一下：贴身，或开着刺杀时隔一格直线、蓄着逐日时一条线上，就地出刀；都不是才走（#1264、#1764）。
   * 走不到出刀的位置、或要绕太远（route）就放下这只（#1839；#1854 起战士也一样，以前站在墙边等）。
   */
  private def melee(s: Sight, t: Turn, a: ActorView): Turn =
    if MeleeReach.canStrike(reach(s), s.me.cell, a.cell, s.walkable) then t.act(chargeFirst(s) :+ Order.Strike(s.me.cell.dirTo(a.cell), a.id)*)
    else if free(s, t.m) then route(s, a, Aim.Strike).fold(shun(s, t, a))(p => walk(t, Some(p)))
    else t

  /**
   * 自动打怪走去打 a 的路（#1854，用户 12-09 定，三个职业一样）：走到能打到它的地方——砍的走到出刀的格子，放魔法的走到施法范围内。
   * 要真能走到（不像 Path.find 走不到就走近，那样会站在墙边），而且比直着走多绕不超过 auto.tsv huntDetourSteps 步；否则 None。
   * 每走一步重算，一到能打的地方就停下打，所以放魔法的只走到施法范围边上。
   */
  private def route(s: Sight, a: ActorView, aim: Aim): Option[List[Dir]] =
    val r = reach(s)
    val (goal, cells) = aim match
      case Aim.Strike => ((c: Cell) => MeleeReach.canStrike(r, c, a.cell, s.walkable), r.cells)
      case _          => ((c: Cell) => c.chebyshev(a.cell) <= SpellRules.CastRange, SpellRules.CastRange)
    // 离能打到的地方至少还要几步（不高估，寻路才找得到最短路）；也就是直着走的步数
    def direct(c: Cell): Int = math.max(0, c.chebyshev(a.cell) - cells)
    val roads = roam(s)
    // 超过「直走 + huntDetourSteps」的路不搜（#1860：走不到的怪以前要把 PathNodes 格搜满）
    Path.findAny(c => roads(c) && c != a.cell, s.me.cell, goal, direct, PathNodes, maxSteps = direct(s.me.cell) + AutoRules.HuntDetourSteps)

  /**
   * 持续施法（#1308）：站着对目标接着放，目标死了、没了、超出施法范围就停；蓝不够也停并告诉玩家，
   * 记下时刻让自动打怪这一阵先用普通攻击；服务端回的 Refused 由 refused 按种类处理（没符才停，目标刚死、太远只放下这只，#1492）。
   * 技能在冷却（灭天火、流星火雨这种冷却几秒的）就先用别的放得出的攻击技能补上（按 DefaultBarrage 的先后），
   * 冷却好了再放回这个技能（#1770）。都放不出就站着等，不上去砍（用户 12-08 14:26：持续施法不管有没有技能放都不该上去砍，发呆都行）。
   */
  private def barrage(s: Sight, t: Turn, id: ActorId, skill: Skill): Turn =
    def cast(a: ActorView, k: Skill): Turn =
      t.act(Order.Cast(k, Some(a.id), a.cell, quiet = false)).mind(_.copy(awaiting = Some(Echo.Barrage(a.id, k) -> s.now)))
    actor(s, id).filter(a => s.canAttack(a) && s.me.cell.chebyshev(a.cell) <= SpellRules.CastRange) match
      case None => idleNow(t)
      case Some(a) =>
        readiness(s, skill) match
          case Readiness.Blocked(why) =>
            t.say(Order.Warn(s"持续施法停了：$why")).mind(m => m.copy(chore = Chore.Idle, starved = m.starved.updated(skill, s.now)))
          case Readiness.Busy    => t
          case Readiness.Ready   => cast(a, skill)
          case Readiness.Cooling => fillIn(s, t.m, skill).fold(t)(cast(a, _))

  /**
   * 智能挂机打一下（#1834，用户 12-09 定；#1851 起按分挑）：bot-tactics.tsv「挂机」列这个职业的攻击招池里，学会了、刚才没因缺东西放不出来过、
   * 此刻放得出的每一招 × 每个落点按预计伤害打分（CastScore，和人机共用），放分最高的那一下（落点可以不是当前这只，比如流星火雨砸在怪堆中间）。
   *  - 目标死了、没了、被别人抢到归属、跑出找怪范围（auto.tsv castHuntRadius）：放下，闲着再挑；
   *  - 挨了别人的打（开着自动打怪就还手）：打我的是人（人机）、或者我还在走近目标的路上，正打着的又不是还手的对象，就改打打我的那个
   *    （#1860：以前只在闲着时才看，打着小怪时被强盗打不理）；还手打人时只瞄他（PilotBoard.aims）。
   *    打怪堆时别的怪打我不换目标、不禁范围招（怪堆里个个都打我，换来换去反而打不死，正打着的那只靠 focusEdgePct 咬住）；
   *  - 用魔法打、目标在施法范围外（#1854，用户 12-09 定）：走近到施法范围内就停下放，没路就放下它；
   *    走近途中施法范围里有别的能打的就先就地打（#1860）；
   *  - 有招放得出但算出来都不值分（打不动，预计伤害为 0）：站着放最省蓝的远程攻击魔法，不上去砍（#1860）；
   *  - 没招可放，但池里有远程攻击魔法只是冷却、施法间隔没到：站着等；
   *  - 都放不了（没蓝没符、没学会）：照以前一样走过去普通攻击，有蓝了再放回技能。
   */
  private def tactic(s: Sight, t: Turn, id: ActorId): Turn =
    actor(s, id).filter(still(s, t.m)) match
      case None => idleNow(t)
      case Some(a) =>
        val (t1, hitter) = takeHitter(s, t)
        val closing      = s.me.cell.chebyshev(a.cell) > SpellRules.CastRange
        hitter match
          // 改打打我的那个（正在还手的不换，免得被几个轮流打着来回切）
          case Some(h) if h.id != a.id && !t.m.retort.contains(a.id) && (person(h) || closing) =>
            chore(s, t1.mind(_.copy(chore = engage(s, t1.m)(h))))
          case Some(_) => strike(s, t.mind(_.copy(hitBy = None)), a)
          case None    => strike(s, t1, a)

  private def person(a: ActorView): Boolean = a.look.isInstanceOf[Look.Human]

  /** 智能挂机对 a 出一下（tactic 定好打它之后） */
  private def strike(s: Sight, t: Turn, a: ActorView): Turn =
    given BotTactics = BotTactics.of(BotParams.Autopilot)
    val plays = autopilotPlays(s)
    def cast(skill: Skill, target: ActorView, cell: Cell): Turn =
      t.act(Order.Cast(skill, Some(target.id), cell, quiet = false)).mind(_.copy(awaiting = Some(Echo.Tactic(target.id, skill) -> s.now)))
    def fire(pk: mir.rules.Pick[ActorView]): Turn = cast(pk.skill, pk.target.getOrElse(a), pk.cell)
    if s.me.cell.chebyshev(a.cell) > SpellRules.CastRange && ranged(s, t.m) then
      if s.me.cell.chebyshev(a.cell) > AutoRules.CastHuntRadius then idleNow(t)
      else
        CastScore.best(plays, PilotBoard(s, t.m, a)) match
          case Some(pk)              => fire(pk)
          case None if !free(s, t.m) => t
          case None                  => route(s, a, Aim.Approach).fold(shun(s, t, a))(p => walk(t, Some(p)))
    else
      CastScore.best(plays, PilotBoard(s, t.m, a)) match
        case Some(pk) => fire(pk)
        case None =>
          plainShot(s, t.m, plays, a) match
            case Some(k)                        => cast(k, a, a.cell)
            case None if waiting(s, t.m, plays) => t
            // 没招可放只能上去砍，却砍不到也没路（隔水隔墙）：放下它、一阵子不再挑，免得站着不动（#1839）
            case None => melee(s, t, a)

  /**
   * 打分都不值（打不动、预计伤害为 0）时站着放的：池里此刻放得出、对得上 a（@人/@怪）的远程单体攻击魔法里最省蓝的（#1860：以前这时上去砍）。
   * 打一片的不算：它们没分可能是因为落点范围里有路人（Board.spared），不能绕过打分硬放
   */
  private def plainShot(s: Sight, m: Pilot, plays: Vector[BotPlay], a: ActorView): Option[Skill] =
    plays.filter(p => p.move.ranged && p.admits(person(a))).flatMap(_.move.spell).filterNot(CastScore.splash)
      .filter(k => knows(s, k) && fresh(s, m, k) && readiness(s, k) == Readiness.Ready)
      .minByOption(k => manaOf(s, k))

  /** 放一次 k 耗多少蓝（没学会为 0） */
  private def manaOf(s: Sight, k: Skill): Int =
    (for
      l <- s.view.skills.find(_.id == k.id)
      d <- s.catalog.skill(k.id)
    yield SkillCost.mana(d, l.level)).getOrElse(0)

  /** 池里有学会了、有蓝有符的远程攻击魔法，只是冷却或施法间隔没到：站着等它 */
  private def waiting(s: Sight, m: Pilot, plays: Vector[BotPlay]): Boolean =
    plays.map(_.move).filter(_.ranged).flatMap(_.spell).exists { k =>
      knows(s, k) && fresh(s, m, k) && (readiness(s, k) match { case Readiness.Busy | Readiness.Cooling => true; case _ => false })
    }

  /** 放下走不到的目标 a，BarrageRetryMs 内自动打怪不再挑它（#1839） */
  private def shun(s: Sight, t: Turn, a: ActorView): Turn =
    idleNow(t).mind(avoid(s.now, _, Seq(a.id)))

  /** 记下这几只 BarrageRetryMs 内自动打怪不再挑（走不到、被服务端拒了，#1839、#1860）；顺手清掉过期的 */
  private def avoid(now: Millis, m: Pilot, ids: Seq[ActorId]): Pilot =
    m.copy(shunned = ids.foldLeft(m.shunned.filter((_, at) => now - at < AutoRules.BarrageRetryMs))(_.updated(_, now)))

  private def shunning(s: Sight, m: Pilot, a: ActorView): Boolean =
    m.shunned.get(a.id).exists(s.now - _ < AutoRules.BarrageRetryMs)

  /** 刚才没因缺东西（没蓝、没符）放不出来过：BarrageRetryMs 内不再挑它 */
  private def fresh(s: Sight, m: Pilot, k: Skill): Boolean = m.starved.get(k).forall(s.now - _ >= AutoRules.BarrageRetryMs)

  /** 智能挂机的攻击招池（#1834、#1851）：法师、道士取 bot-tactics.tsv「挂机」列那一行；战士没有（沿用原来的挂机） */
  private def autopilotPlays(s: Sight): Vector[BotPlay] =
    myJob(s).flatMap(BotParams.spells).fold(Vector.empty[BotPlay])(BotTactics.of(BotParams.Autopilot)(_))

  /** 这个角色挂机按职业出招表打（法师、道士，#1834） */
  private def smart(s: Sight): Boolean = autopilotPlays(s).nonEmpty

  /**
   * 当前打法站着用魔法打（挑怪、还手改打主人时按施法范围算够不够得着）：智能挂机看出招表里有没有学会、有蓝有符的远程攻击魔法
   * （BotMove.ranged，同人机 BotAi.shot 的口径：下毒、火墙、地狱雷光只打身边或不伤血，不算，#1839），否则看有没有持续施法用的技能。
   */
  private def ranged(s: Sight, m: Pilot): Boolean =
    if smart(s) then
      autopilotPlays(s).map(_.move).filter(_.ranged).flatMap(_.spell).exists(k => knows(s, k) && fresh(s, m, k) && (readiness(s, k) match { case Readiness.Blocked(_) => false; case _ => true }))
    else barrageSpell(s, m).isDefined

  /**
   * 玩家挂机看到的局面（#1834；#1851 打分）：视野里的东西，给和人机共用的挑招 CastScore。
   * 能瞄的：正打着的这只，加上自动打怪会挑的（野怪、没归别人、不是刚放下的）；价值都是「挂机」列的 worthMonster，别的（别人的怪、路人）为 0，
   * 范围招顺带打到不加分；范围里有打得到却不是敌人的（开全体、编组、行会模式时的路人、自己的宝宝，spared）不放那里（#1860）。
   * 别的玩家魔防看不到，按 0 算。
   */
  private final class PilotBoard(s: Sight, m: Pilot, tg: ActorView)(using t: BotTactics) extends Board[ActorView]:
    def me: Cell                         = s.me.cell
    def cellOf(a: ActorView): Cell       = a.cell
    def isPerson(a: ActorView): Boolean  = a.look.isInstanceOf[Look.Human]
    def isSlowed(a: ActorView): Boolean  = a.afflictions(Affliction.Slowed)
    def canPoison(a: ActorView): Boolean = !poisonProof(s, a) && powders(s).exists(k => !a.afflictions(poisonMark(k)))
    lazy val foes: Iterable[ActorView]   = s.actors.filter(a => !a.dead && a.id != s.me.id && s.isEnemy(a)).toVector
    lazy val spared: Iterable[ActorView] = s.actors.filter(a => !a.dead && a.id != s.me.id && s.harms(a) && !s.isEnemy(a)).toVector
    // 还手打人时只瞄打我的那个（用户 12-09 #1860）
    private def grudge                   = m.retort.contains(tg.id) && person(tg)
    lazy val aims: Iterable[ActorView]   = foes.filter(a => a.id == tg.id || (!grudge && prey(s, m)(a))).toVector
    private lazy val aimIds              = aims.map(_.id).toSet
    def burning(c: Cell): Boolean        = s.view.fields.values.exists(_.cell == c)
    // 正在打的那只比别的值钱 focusEdgePct%（#1860：咬住一只打到死再换）
    def worth(a: ActorView): Int         =
      if !aimIds(a.id) then 0
      else if a.id == tg.id then t(BotParams.worthMonster)
      else CastScore.unfocused(t(BotParams.worthMonster))
    def hp(a: ActorView): Int            = a.hp.value
    def maxHp(a: ActorView): Int         = a.maxHp.value
    def damage(k: Skill, a: ActorView): Int =
      val (vs, mac) = a.look match
        case l: Look.Monster => s.catalog.monster(l.kind).fold((Versus.Common, Span.zero))(d => (SpellRules.versusOf(d), d.mac))
        case _               => (Versus.Human, Span.zero)
      spell(k).fold(0)((d, _) => CastScore.hit(d, power(k), vs, mac))
    lazy val poisonDamage: Int           =
      (spell(Skill.Poisoning), stats) match
        case (Some((d, lv)), Some(st)) => CastScore.poisonTotal(d, lv, st.stats.sc)
        case _                         => 0
    lazy val bloodHeal: Int              = stats.fold(0)(st => math.max(0, math.min(st.stats.maxHp - st.hp.value, CastScore.drain(power(Skill.BloodBite)))))
    def ready(k: Skill): Boolean         = knows(s, k) && fresh(s, m, k) && readiness(s, k) == Readiness.Ready
    def mana(k: Skill): Int              = spell(k).fold(0)((d, lv) => SkillCost.mana(d, lv))
    def cooldown(k: Skill): Int          = spell(k).flatMap((d, _) => SkillCost.cooldownMs(k, d, 0)).getOrElse(0)
    lazy val rng: Rng                    = Rng.seeded(s.now - Millis.zero)
    // 挂机的辅助走设置里的自动开关（AutoCast），不打分；「挂机」列的出招池换表时查过只有攻击招（BotParams.check，#1852）
    def allies: Iterable[ActorView]                = Nil
    def wards: Iterable[ActorView]                 = Nil
    def level(a: ActorView): Int                   = 0
    def mending(a: ActorView): Int                 = 0
    def armored(k: Skill, a: ActorView): Boolean   = false
    def healAmount: Int                            = 0
    def enhancePct: Int                            = 0
    def canSummon(k: Skill): Boolean               = false
    def myMaxHp: Int                               = stats.fold(1)(_.stats.maxHp)

    private def stats = s.view.stats

    /** 学会的这个技能：技能表那一行和等级 */
    private def spell(k: Skill): Option[(mir.data.SkillDef, Int)] =
      for
        l <- s.view.skills.find(_.id == k.id)
        d <- s.catalog.skill(k.id)
      yield (d, l.level)

    private def power(k: Skill): Int =
      (spell(k), stats) match
        case (Some((d, lv)), Some(st)) => CastScore.power(k, d, lv, st.stats.mc, st.stats.sc, st.stats.luck)
        case _                         => 0

  /** main 冷却时拿来补的攻击技能（#1770）：DefaultBarrage 里学会了、此刻放得出、刚才没因缺东西放不出来过的第一个 */
  private def fillIn(s: Sight, m: Pilot, main: Skill): Option[Skill] =
    AutoRules.DefaultBarrage.find(k => k != main && fresh(s, m, k) && readiness(s, k) == Readiness.Ready)

  private def fetch(s: Sight, t: Turn, id: GroundId): Turn =
    s.view.ground.get(id).filterNot(g => t.m.collecting.contains(g.id)) match
      case None => idleNow(t)
      case Some(g) if g.cell == s.me.cell =>
        // 同一格常叠着别的掉落，只捡勾了的种类（#1235）
        val here = s.view.ground.values.filter(h => h.cell == g.cell && worth(s, h)).map(_.id).toSet
        t.act(Order.Collect(here)).mind(m => m.copy(chore = Chore.Idle, collecting = m.collecting ++ here.map(_ -> s.now)))
      // 有人（怪）站上去了捡不了，先放下，别原地干等
      case Some(g) if occupied(s, g.cell) => idleNow(t)
      case Some(g) =>
        // 捡东西路上被打，开着还手就先回头打它（#1337）
        val (t1, hitter) = takeHitter(s, t)
        hitter match
          case Some(a) => t1.mind(_.copy(chore = engage(s, t1.m)(a)))
          case None    => if free(s, t1.m) then walk(t1, Path.find(roam(s), s.me.cell, g.cell, PathNodes, adjacent = false)) else t1

  /** 沿算好的路迈一下（前两步同向就跑，Stride）；没路就原地等（下一步再算） */
  private def walk(t: Turn, path: Option[List[Dir]]): Turn =
    path.flatMap(Stride.along).fold(t)(s => t.act(Order.Step(s)))

  /**
   * 最近打过自己、开着自动打怪、还活着、离得够近（auto.tsv 的 fightBackRange）的敌人；看过就清掉，下次只认新挨的打。
   * 「被打还手」单独的开关 12-09 去掉了（#1834，用户定）：开着自动打怪就还手，关着就是亲手操作、不替玩家出手。
   * 宝宝打我算它主人打我（#1751，用户 12-07：还手打强盗道士的宝宝很尴尬）：主人能还手（见 fightable）就打主人，不能才打宝宝。
   * 玩家的宝宝、雇佣兵 PK 打人时主人不是敌人，照旧打打我的那个。
   */
  private def takeHitter(s: Sight, t: Turn): (Turn, Option[ActorView]) =
    val hitter = t.m.hitBy.flatMap(actor(s, _)).filter(_ => s.view.settings.autoHunt)
      .flatMap(a => masterToHit(s, t.m, a).orElse(Some(a).filter(fightable(s))))
    (t.mind(m => m.copy(hitBy = None, retort = hitter.map(_.id).orElse(m.retort))), hitter)

  /** 还手够得着的：看得见的敌人（安全区停战的不算），在 fightBackRange 格内 */
  private def fightable(s: Sight)(a: ActorView): Boolean =
    s.isEnemy(a) && s.me.cell.chebyshev(a.cell) <= AutoRules.FightBackRange

  /**
   * a 的主人（人机的宝宝、有主人的人机），还手够得着、也打得到时（#1751）：用技能打在施法范围内，普通攻击真能走到出刀的位置。
   * 隔墙、被围住走不到的主人不换，照旧打贴身咬人的宝宝（免得在墙这边站着挨咬）。
   */
  private def masterToHit(s: Sight, m: Pilot, a: ActorView): Option[ActorView] =
    def hittable(o: ActorView): Boolean =
      if ranged(s, m) then s.me.cell.chebyshev(o.cell) <= SpellRules.CastRange
      else MeleeReach.canReach(reach(s), roam(s), s.walkable, s.me.cell, o.cell, PathNodes)
    a.look.master.flatMap(actor(s, _)).filter(o => fightable(s)(o) && hittable(o))

  /**
   * 还手正打着宝宝，它主人此刻够得着了（走进视野、走近、出了安全区）就改打主人（#1751）。
   * 要寻路，所以和闲着挑事一样隔 LookEveryMs 才看一次。
   */
  private def toMaster(s: Sight, t: Turn): Turn =
    val retorting = t.m.chore.foe.filter(t.m.retort.contains)
    if retorting.isEmpty || s.now < t.m.nextLook then t
    else
      val t1 = t.mind(_.copy(nextLook = s.now + LookEveryMs))
      retorting.flatMap(actor(s, _)).flatMap(masterToHit(s, t1.m, _)) match
        case Some(o) => t1.mind(m => m.copy(chore = m.chore.aimAt(o.id), retort = Some(o.id)))
        case None    => t1

  /**
   * 闲着时挑下一件事：先还手；然后默认附近能打的怪都打完才捡东西（用户 11-26 #1337）；
   * 开着「自动打怪先捡东西」（#1354）就反过来。都没有就看要不要自动随机。
   */
  private def idle(s: Sight, t: Turn): Turn =
    if !free(s, t.m) || s.now < t.m.nextLook then t
    else
      val (t1, hitter) = takeHitter(s, t.mind(_.copy(nextLook = s.now + LookEveryMs)))
      val set   = s.view.settings
      val fight = engage(s, t1.m)
      // 找怪要寻路，用到才找；试过走不到的记进 shunned（#1860：最近几只都走不到时，以前后面的永远挑不到）
      lazy val hunted = if set.autoHunt then nearestPrey(s, t1.m, aim(s, t1.m)) else Prey.none
      def loot  = Option.when(set.autoPickup)(nearestLoot(s, t1.m)).flatten.map(g => Chore.Fetch(g.id))
      def prey  = hunted.found.map(fight)
      val (next, lost) = hitter match
        case Some(h)                => (Some(fight(h)), Nil)
        case None if set.pickupFirst => loot.fold((prey, hunted.lost))(c => (Some(c), Nil))
        case None                   => (prey.orElse(loot), hunted.lost)
      val t2 = if lost.isEmpty then t1 else t1.mind(avoid(s.now, _, lost.map(_.id)))
      next match
        case Some(c) => chore(s, t2.mind(_.copy(chore = c)))
        case None    => autoRandom(s, t2)

  /**
   * 自动随机（#1350）：开着自动打怪和自动随机、没怪可打也没东西可捡，且落地、上次出手、亲手走动之后都已静下 RandomQuietMs，
   * 就用一张随机传送卷（只剩卷包就先拆一包）。站在安全区里不飞（城里买东西时别把人飞走），但自己飞来刚好落进安全区的接着飞。
   * 没卷提示一次，RandomRetryMs 后再试；不许随机的图（Sight.randomRefusal，试炼房等 #1560）不飞、不提示，
   * 万一服务端还是回了 Refused 由 refused 停下。
   */
  private def autoRandom(s: Sight, t: Turn): Turn =
    def quiet(at: Millis): Boolean = s.now - at >= AutoRules.RandomQuietMs
    val set = s.view.settings
    val flewHere = t.m.flewAt.exists(f => s.arrivedAt >= f && s.arrivedAt - f <= FlightEchoMs)
    val ready = set.autoHunt && set.autoRandom && s.now >= t.m.flyPausedUntil && t.m.flewAt.forall(s.now - _ >= EchoMs) &&
      quiet(s.arrivedAt) && quiet(t.m.manualUntil) && s.revealedAt.forall(quiet) && (!s.inSafeZone(s.me.cell) || flewHere) &&
      s.randomRefusal.isEmpty
    if !ready then t
    else
      randomScroll(s) match
        case Some(Flight(uid, _)) => t.act(Order.Use(uid, quiet = false)).mind(_.copy(flewAt = Some(s.now), awaiting = Some(Echo.Random -> s.now)))
        case None =>
          t.say(Order.Warn(s"自动随机停了：包里没有随机传送卷（${AutoRules.RandomRetryMs / 1000} 秒后再试）"))
            .mind(_.copy(flyPausedUntil = s.now + AutoRules.RandomRetryMs))

  /**
   * 自动打怪、还手怎么打：法师道士按职业出招表（智能挂机 #1834，不再看持续施法开关和最近亲手放的技能）；
   * 战士照旧：有持续施法用的技能就站着放它，否则走过去普通攻击。
   */
  private def engage(s: Sight, m: Pilot)(a: ActorView): Chore =
    if smart(s) then Chore.Tactic(a.id)
    else barrageSpell(s, m).fold(Chore.Hunt(a.id))(Chore.Barrage(a.id, _))

  /**
   * 自动打怪、还手用的攻击技能（#1308）：开着持续施法时，最近亲手持续放过的那个，没有就按 DefaultBarrage 取学会的；
   * 刚放不出来过（BarrageRetryMs 内）的跳过。
   */
  private def barrageSpell(s: Sight, m: Pilot): Option[Skill] =
    Option.when(s.view.settings.sustainCast)((m.barrageSkill.toList ++ AutoRules.DefaultBarrage).find { k =>
      knows(s, k) && fresh(s, m, k)
    }).flatten

  /** 自动打怪怎么够着怪：走过去砍；站着放魔法（持续施法，只打施法范围内的）；放魔法，施法范围外的走近再放（智能挂机，#1854） */
  private enum Aim:
    case Strike, Stand, Approach

  private def aim(s: Sight, m: Pilot): Aim =
    if !ranged(s, m) then Aim.Strike
    else if smart(s) then Aim.Approach
    else Aim.Stand

  /**
   * 自动打怪（#1307）挑的怪：附近看得见的野怪（不是宝宝、没钻地或变石像），不归别人（别人正在打的不抢，队友的可以），
   * 打得着、不是刚放下的走不到的（#1839）；取最近的。打得着：普通攻击能出刀或 route 走得到出刀的位置；持续施法在施法范围内；
   * 智能挂机放魔法的在找怪范围 castHuntRadius 内，施法范围内或 route 走得到施法范围内（#1854；绕太远的不挑）。
   * 试过走不到的（站着放的持续施法不算：怪走进施法范围就能打）一并返回，由 idle 记进 shunned（#1860）。
   */
  private def nearestPrey(s: Sight, m: Pilot, aim: Aim): Prey =
    val me = s.me.cell
    val r  = reach(s)
    def inCast(a: ActorView): Boolean = me.chebyshev(a.cell) <= SpellRules.CastRange
    val (radius, reachable) = aim match
      case Aim.Strike   => (AutoRules.HuntRadius, (a: ActorView) => MeleeReach.canStrike(r, me, a.cell, s.walkable) || route(s, a, aim).isDefined)
      case Aim.Stand    => (AutoRules.HuntRadius, inCast)
      case Aim.Approach => (AutoRules.CastHuntRadius, (a: ActorView) => inCast(a) || route(s, a, aim).isDefined)
    val near = s.actors.iterator
      .filter(a => prey(s, m)(a) && me.chebyshev(a.cell) <= radius)
      .toVector.sortBy(a => me.chebyshev(a.cell)).take(HuntTries)
    val (lost, rest) = near.span(a => !reachable(a))
    Prey(rest.headOption, if aim == Aim.Stand then Nil else lost)

  /** 挑怪的结果：found 挑中的，lost 试过走不到的 */
  private final case class Prey(found: Option[ActorView], lost: Seq[ActorView])

  private object Prey:
    val none: Prey = Prey(None, Nil)

  /** 自动打怪会挑的：看得见的野怪（不是宝宝、没钻地或变石像）、是敌人、不归别人（队友的可以）、不是刚放下的走不到的 */
  private def prey(s: Sight, m: Pilot)(a: ActorView): Boolean =
    val wild = a.look match
      case Look.Monster(_, Cover.Open, None, _) => true
      case _                                    => false
    wild && !a.dead && s.isEnemy(a) && a.claim.forall(ours(s, _)) && !shunning(s, m, a)

  /** 附近最近的、设置里勾了这一类、包裹放得下、捡得起（不在别人保护期内）、没人站着、不在门上的地上物品（#1178、#1158、#1510）。 */
  private def nearestLoot(s: Sight, m: Pilot): Option[GroundView] =
    s.view.ground.values.filter { g =>
      !m.collecting.contains(g.id) && s.me.cell.chebyshev(g.cell) <= LootRadius && !occupied(s, g.cell) && !s.doors(g.cell) && worth(s, g)
    }.minByOption(g => s.me.cell.chebyshev(g.cell))

  /**
   * 自动捡物要不要这件：捡得起（保护期内只有归属者和队友）、设置里勾了这一类，且包裹放得下。装备还要过它所属职业那一行的
   * 档位门槛（#1301、#1485，GearTiers.picks）；过了「自动捡小极品」拖动条那一挡的小极品（AutoRules.smallSpecial，#1662）不管档位、不管勾没勾
   * 「装备」都捡（#1628，用户 12-03 定；同时去掉了 11-25 定的「比身上强的不管档位都捡」）。
   * 金币、药品不捡（#1762，CharSettings.picks）。「特殊」名单里的东西（#1715）只看「特殊」勾没勾，不看原来的类别和档位（小极品照上一条仍捡）。
   */
  private def worth(s: Sight, g: GroundView): Boolean =
    val set = s.view.settings
    g.ward.forall(_.admits(myName(s), s.view.group.members, s.now)) && (g.thing match
      case GroundThing.Coins(_) => set.picks(PickupKind.Gold)
      case GroundThing.Item(name, bonus) =>
        (for
          job <- myJob(s)
          d   <- s.catalog.item(name)
        yield
          def special = AutoRules.smallSpecial(set.smallSpecialAt, bonus).isDefined
          val wanted = AutoRules.pickupClass(d) match
            case PickupClass.Special        => set.pickupSpecial
            case PickupClass.Ordinary(kind) => set.picks(kind) && (kind != PickupKind.Equip || GearTiers.picks(d, set.pickupTiers, job))
          (wanted || special) && Room.has(s.view.bag, s.view.belt, d)
        ).getOrElse(false))

  // ---------------- 自动技能 ----------------

  /**
   * 一个自动技能：哪个设置开关管它、放不出来隔多久再试（每次现查 auto.tsv）、现在要不要放、放给谁（aim 返回 None 就是不用放）。
   * 照常发施法指令：耗蓝、护身符、施法间隔和手动放一样，服务端判；没学会、在冷却、蓝不够就跳过。
   */
  private final case class AutoCast(skill: Skill, on: CharSettings => Boolean, retryMs: () => Int)(val aim: (Sight, Pilot) => Option[(Option[ActorId], Cell)])

  private def onSelf(s: Sight): Option[(Option[ActorId], Cell)] = Some(None -> s.me.cell)

  /** 自己身上没有这个状态（到期时刻还没到就是有）就给自己放 */
  private def keepUp(until: SelfStatusUntil)(s: Sight, m: Pilot): Option[(Option[ActorId], Cell)] =
    if until(s.view.status).exists(_ > s.now) then None else onSelf(s)

  private type SelfStatusUntil = mir.protocol.SelfStatus => Option[Millis]

  /** 自动技能，按先后：保命的治愈最先，隐身最后（放别的技能会现身）。每次只放一个。 */
  private val autoCasts: List[AutoCast] = List(
    AutoCast(Skill.Healing, _.autoHeal, () => HealRetryMs)(woundedFriend),
    AutoCast(Skill.MagicShield, _.autoMagicShield, () => CastRetryMs)(keepUp(_.shieldUntil)),
    AutoCast(Skill.HolyArmor, _.autoHolyArmor, () => CastRetryMs)(keepUp(_.acUpUntil)),
    AutoCast(Skill.SoulShield, _.autoSoulShield, () => CastRetryMs)(keepUp(_.macUpUntil)),
    AutoCast(Skill.UltEnhancer, _.autoUltEnhancer, () => CastRetryMs)(keepUp(_.scUpUntil)),
    AutoCast(Skill.Poisoning, _.autoPoison, () => AutoRules.PoisonRetryMs)(unpoisonedFoe),
    AutoCast(Skill.SummonSkeleton, _.autoSummonSkeleton, () => CastRetryMs)(shortOf(SpellRules.SkeletonPet)),
    AutoCast(Skill.SummonShinsu, _.autoSummonShinsu, () => CastRetryMs)(shortOf(SpellRules.ShinsuPet)),
    AutoCast(Skill.Invisible, _.autoInvisible, () => CastRetryMs)(hideAgain)
  )

  /** 自动技能：只在玩家这一帧没要用动作时调（step 里判），所以这里不看亲手在做什么 */
  private def autoCast(s: Sight, t: Turn): Turn =
    autoCasts.iterator
      .filter(a => a.on(s.view.settings) && t.m.tried.get(a.skill).forall(s.now - _ >= a.retryMs()) && readiness(s, a.skill) == Readiness.Ready)
      .flatMap(a => a.aim(s, t.m).map(a.skill -> _))
      .nextOption()
      .fold(t) { case (skill, (target, cell)) =>
        t.act(Order.Cast(skill, target, cell, quiet = true))
          .mind(m => m.copy(tried = m.tried.updated(skill, s.now), castSent = Some(skill -> s.now)))
      }

  /**
   * 自动技能发出去后看回音（#1489）：EchoMs 内自己进了施法动作就是放出来了；没有就是服务端丢掉了
   * （客户端以为空了、服务端还在忙，或没符这类静默的不行）。头一回没回音马上可以再试，不白等 retryMs；
   * 连着没回音（多半是没符）才照原间隔，免得每次都空占一个出手。
   */
  private def castEcho(s: Sight, m: Pilot): Pilot = m.castSent match
    case Some((skill, at)) if s.me.action.kind == ActKind.Spell && at - s.me.action.startedAt <= EchoLagMs =>
      m.copy(castSent = None, unechoed = m.unechoed - skill)
    case Some((skill, at)) if s.now - at >= EchoMs =>
      if m.unechoed(skill) then m.copy(castSent = None)
      else m.copy(castSent = None, unechoed = m.unechoed + skill, tried = m.tried - skill)
    case _ => m

  /** 服务端施法动作的开始时刻可能比客户端发出时刻早一点（对时误差、服务端按上一步的时刻处理） */
  private def EchoLagMs: Long = AutoRules.CastEchoLagMs.toLong

  /**
   * 自动治愈术的对象：施法范围内自己这边的（自己、队友、自己和队友的宝宝）里，
   * 血加上还没回完的治疗量仍低于 HealBelowPercent 的，取最缺血的（按比例）。
   * 没开「治疗宝宝」（#1367/#1370，默认关）就只看玩家（自己和队友），宝宝缺血不管。
   */
  private def woundedFriend(s: Sight, m: Pilot): Option[(Option[ActorId], Cell)] =
    def ratio(a: ActorView): Double = (a.hp.value + a.mending).toDouble / math.max(1, a.maxHp.value)
    def wanted(a: ActorView): Boolean = a.look match
      case _: Look.Human   => ours(s, a.id)
      case _: Look.Monster => s.view.settings.autoHealPets && ours(s, a.id)
      case _               => false
    s.actors
      .filter(a => !a.dead && wanted(a) && s.me.cell.chebyshev(a.cell) <= SpellRules.CastRange && ratio(a) * 100 < HealBelowPercent)
      .minByOption(ratio)
      .map(a => Some(a.id) -> a.cell)

  /**
   * 自动施毒（#1308）：挂机正在打的目标（自动打怪、还手、亲手起头的持续施法）在施法范围内，身上带的药粉里有它还没中的毒就放；
   * 下哪种由施毒术自己挑（缺哪个补哪个）。亲手砍的不补：亲手按住攻击时动作都给亲手的刀，自动技能不放（#1609）。
   */
  private def unpoisonedFoe(s: Sight, m: Pilot): Option[(Option[ActorId], Cell)] =
    // 智能挂机在打的目标下不下毒照挂机出招表（#1838，用户 12-09「以挂机为准」），开关不另补
    m.chore match
      case Chore.Tactic(_) => None
      case chore           => openFoe(s, chore)

  private def openFoe(s: Sight, chore: Chore): Option[(Option[ActorId], Cell)] =
    chore.foe.flatMap(actor(s, _))
      .filter(t => s.canAttack(t) && !poisonProof(s, t) && s.me.cell.chebyshev(t.cell) <= SpellRules.CastRange && powders(s).exists(k => !t.afflictions(poisonMark(k))))
      .map(t => Some(t.id) -> t.cell)

  /** 怪物表「免疫 中毒」的怪（火龙神）：自动施毒跳过，免得白发被拒的施毒（#1775） */
  private def poisonProof(s: Sight, t: ActorView): Boolean = t.look match
    case m: Look.Monster => s.catalog.monster(m.kind).exists(_.wards(mir.data.Ward.Poison))
    case _               => false

  /**
   * 自动召唤：这种宝宝不满 SummonsEach 只（变了身的大神兽也算神兽）。按服务端发来的名额数（含视野外、落在身后的），
   * 不数视野里的：宝宝离主人 20 格内不飞回、视野只有 14 格，数视野会反复发被拒的召唤、卡住走路（#1511）。
   */
  private def shortOf(pet: MonsterName)(s: Sight, m: Pilot): Option[(Option[ActorId], Cell)] =
    if s.view.status.summoned.count(_ == pet) < SpellRules.SummonsEach then onSelf(s) else None

  /** 自动隐身：没隐身、不在安全区（不白费护身符）、挂机没在打（亲手要用动作时根本不放自动技能）、上次出手已过 ReHideAfterMs */
  private def hideAgain(s: Sight, m: Pilot): Option[(Option[ActorId], Cell)] =
    val hidden = s.view.status.invisibleUntil.exists(_ > s.now)
    if !hidden && !s.inSafeZone(s.me.cell) && m.chore == Chore.Idle && s.revealedAt.forall(s.now - _ >= ReHideAfterMs) then onSelf(s)
    else None

  // ---------------- 看自己 ----------------

  /** 一个技能此刻能不能放 */
  private enum Readiness:
    /** 放不了，why 是原因（蓝不够、没符） */
    case Blocked(why: String)
    /** 等一下：没学会，或离上一个魔法还不够施法间隔 */
    case Busy
    /** 施法间隔够了，只是这个技能自己在冷却（别的技能此刻放得出，#1770） */
    case Cooling
    case Ready

  private def readiness(s: Sight, skill: Skill): Readiness =
    (s.view.skills.find(_.id == skill.id), s.catalog.skill(skill.id)) match
      case (Some(known), Some(d)) =>
        val mp = s.view.stats.fold(0)(_.mp.value)
        if mp < SkillCost.mana(d, known.level) then Readiness.Blocked("魔法值不够")
        // 没护符就不发：服务端反正拒，发了只会白占出手、卡住亲手走路（#1511）
        else if !hasReagent(s.view, s.catalog, skill) then Readiness.Blocked(lacking(skill))
        else if !s.spellReady then Readiness.Busy
        else if s.view.cooldowns.get(skill.id).exists(_ > s.now) then Readiness.Cooling
        else Readiness.Ready
      case _ => Readiness.Busy

  private def knows(s: Sight, k: Skill): Boolean = s.view.skills.exists(_.id == k.id)

  private def reach(s: Sight): Reach = meleeReach(s.view)

  /** 快捷栏、包裹里的物品和它的种类 */
  private def carried(s: Sight): Vector[(ItemUid, ItemDef, ItemKind)] =
    (s.view.belt.iterator ++ s.view.bag.iterator).flatten.flatMap(it => s.catalog.item(it.name).map(d => (it.uid, d, d.kind))).toVector

  /** 要用的随机卷：unpack = 是卷包（这一下只是拆开，回音到了才有散卷） */
  private final case class Flight(uid: ItemUid, unpack: Boolean)

  /** 身上的随机传送卷；没有就取一包随机传送卷包（用它就是拆开） */
  private def randomScroll(s: Sight): Option[Flight] =
    val flies = ItemKind.Scroll(ScrollEffect.Random)
    val have  = carried(s)
    have.collectFirst { case (uid, _, k) if k == flies => Flight(uid, unpack = false) }
      .orElse(have.collectFirst { case (uid, d, _) if s.catalog.bundleContent(d).exists(_.kind == flies) => Flight(uid, unpack = true) })

  /** 身上带的药粉（左手镯位和包裹，还有次数的）是哪几种毒 */
  private def powders(s: Sight): Set[PoisonKind] =
    amulets(s.view, s.catalog).collect { case Some(k) => k }.toSet

  /** 身上带的护符（左手镯位和包裹，还有次数的，和服务端 Amulets.find 同样的找法）：None 护身符，Some(毒) 药粉 */
  private def amulets(view: ViewState, catalog: Catalog): Iterator[Option[PoisonKind]] =
    (view.worn.get(EquipSlot.BraceletL).iterator ++ view.bag.iterator.flatten)
      .filter(_.count > 0)
      .flatMap(it => catalog.item(it.name).map(_.kind))
      .collect { case ItemKind.Amulet(k) => k }

  /** 这个技能要的护符（Skill.reagent）身上有没有；不要护符的总是有（#1511，挂机和客户端发指令前共用） */
  def hasReagent(view: ViewState, catalog: Catalog, skill: Skill): Boolean = skill.reagent match
    case None                 => true
    case Some(Reagent.Amulet) => amulets(view, catalog).contains(None)
    case Some(Reagent.Powder) => amulets(view, catalog).exists(_.isDefined)

  /** 缺护符时告诉玩家的话（和服务端拒绝的说法一致） */
  private def lacking(skill: Skill): String = skill.reagent match
    case Some(Reagent.Powder) => "身上没有灰色或黄色药粉"
    case _                    => "身上没有护身符"

  private def poisonMark(k: PoisonKind): Affliction = k match
    case PoisonKind.Green => Affliction.GreenPoison
    case PoisonKind.Red   => Affliction.RedPoison

  /** 视野里活着的对象 */
  private def actor(s: Sight, id: ActorId): Option[ActorView] = s.actors.find(a => a.id == id && !a.dead)

  /**
   * 挂机自己走路（追怪、捡东西）能走进去的格子：此刻能走，且不是门——踩上门就被传到别的图（#1510，和人机 BotAi 一样躲开）。
   * 亲手走照旧能进门。
   */
  private def roam(s: Sight): Cell => Boolean =
    val ok = s.passable
    c => ok(c) && !s.doors(c)

  /** 别人（怪、人）站着的格子 */
  private def occupied(s: Sight, c: Cell): Boolean = s.actors.exists(a => a.cell == c && !a.dead && a.id != s.me.id)

  private def myJob(s: Sight): Option[Job] = s.me.look match
    case h: Look.Human => Some(h.job)
    case _             => None

  private def myName(s: Sight): String = s.me.look match
    case h: Look.Human => h.name
    case _             => ""

  /**
   * id 是不是自己这边的（自己、队友、自己和队友的宝宝；和服务端 Hostility.allied 同一口径，队友按名字认）。
   * 看不见的对象认不出，当不是。
   */
  private def ours(s: Sight, id: ActorId): Boolean =
    def mate(name: String) = s.view.group.members.contains(name)
    id == s.me.id || s.actors.find(_.id == id).exists(_.look match
      case h: Look.Human                     => mate(h.name)
      case Look.Monster(_, _, Some(pv), _)   => pv.master == s.me.id || mate(pv.masterName)
      case _                                 => false
    )
