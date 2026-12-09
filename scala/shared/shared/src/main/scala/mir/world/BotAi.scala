package mir.world

import mir.core.*
import mir.model.Job
import mir.rules.{Board, BotSquads, BotTactics, CastScore, Rng, SafeZone, SkillCost, SpellRules}
import mir.model.Skill
import mir.terrain.{MeleeReach, Path, Reach, Stride}
import mir.tuning.{BotMove, BotParams, BotPlay, BotRuleParams, Percent, SupplyUse, Tuning, WorldParams}
import mir.world.skills.Amulets

/**
 * 中心思想（用户 12-01 16:42 #1519）：打伤害，不因为自己的血量改变打法（残血不逃、不缩）。自己的血只用来决定喝不喝药。
 *
 * 人机怎么打（#1440）：每个人机隔 botThinkMs 想一次，用和真人一样的规则出手（Combat.attack / Combat.cast、PlayerOps.useItem、
 * Placement.move），所以伤害、冷却、耗蓝、护身符、施法动作都和玩家一样，不作弊。
 * 各种旋钮和出招先后都在 bot-tactics.tsv，一种风格一列（#1707）；用哪一列看这个人机那一档在人机档表的「风格」，每次想事情现取。
 *
 * 这里是个人打法层（#1714）：所有人机都一样，不认识组；同伴是谁、警戒多大、守点还是游走、没目标时去哪都问组层 Crew（见 BotCrew.scala）。
 *
 * 选目标（#1710 起是可换的策略 Targeting，见 BotTargeting.scala；用哪种由组层按来路给，Crew.aim）：
 *  - 谁「能打」是策略的硬规矩（守点警戒：警戒圈和记仇的追打范围；护主：主人 escortLeash 格内；追杀：整张图）；
 *  - 能打的里面先打谁按对象价值（#1851，用户 12-09 定：职业/随从/野怪的基础价值 + 残血 + 威胁 + 策略另加的，Valuer），
 *    分 = 价值 ÷（走过去 + 出手的时间），换目标看冷却和粘性（Targeting.choose）；
 *  - 没目标时干什么问组层（Crew.errand，idle 照着走）。
 *
 * 出招（#1851 分层，用户 12-09 定）：每次想事情
 *  1. 喝药（Sips）；
 *  2. 「先做的事」（这一列的 warriorMoves / wizardMoves / taoistMoves）从头试，第一招放出去就停：战士全部出招（逐日 烈火 砍 冲撞，暂不打分）、
 *     法师的魔法盾这类硬规则，和写在这里的出招池招式（= 必放，盖过打分）；
 *  2½. 法师道士有目标、在施法距离内时按分挑站位（#1853 走位打分，BotSteps：原地和挪一步比「能放的最好一招 − 预计挨的打」，
 *     代替 #1716 的「躲近战」招），挪了就是这一下做的事；
 *  3. 法师道士的出招池（wizardSpells / taoistSpells）里此刻放得出的每招 × 每个落点按预计效果打分（mir.rules.CastScore，攻击招和玩家智能挂机共用），
 *     按锐度挑一下；#1852 起道士的补召、治愈、加防、无极真气也在池里，和攻击招同一把尺子比（没目标时只看它们）；
 *     bot-rules.tsv castLog 开着时记一条「人机挑招」日志；
 *  4. 兜底：有目标「够得着砍、够不着走过去」（fallback）：战士砍得到就砍、砍不到走过去；法师道士超出施法距离走过去，
 *     贴身就砍，两层里的远程攻击魔法都放不出了（没蓝、没符，#1737）就走上去砍，放得出只是冷却、施法间隔没到就等（#1562）；
 *     退不退步、躲不躲火墙由走位打分和这一列的 safetyPct 定（标准列 0 = 照 #1562 不退不躲）；走过去的路 safetyPct 大于 0 时绕开火墙；
 *     没目标照组层的差事走（idle）。
 *  - 道士有目标时辅助和攻击轮流：放完一个辅助，下一招必须是攻击（用户 12-03 #1604）；
 *  - 看门狗（watchdog）：有目标、botStallMs 内没走动没出手就打一条「人机发呆」日志并强行走向目标。
 * 喝药照这一列的门槛一条条看（见 Sips）；带什么只看档表，不管这张图许不许喝（用户 12-07 #1707；试炼房对手现在只配蓝药）；药喝完了也不逃，打到死（#1519）。
 * 人机不踩传送点；阵营不碰安全区的不进安全区，有主人的跟主人站一边（主人在城里它跟进城，同宝宝，#1712）（allowed）。
 */
object BotAi:

  /**
   * 人机能站的格子：不是传送点；shuns（阵营不碰安全区，Side.shunsSafeZone，#1743 合成一个开关）时还要不在安全区。
   * 走路时按它站的那一边现查（Hostility.shunsSafeZone：有主人的跟主人，同宝宝）；还没上图的（刷出、追上来的落点）按档表的阵营和来路算（Bots.shuns）。
   */
  def allowed(w: World, c: Cell, shuns: Boolean): Boolean =
    !(shuns && SafeZone.covers(w.mapId, c)) && !w.catalog.routesByMap.getOrElse(w.mapId, Nil).exists(_.at == c)

  /**
   * 离 from near～far 格（切比雪夫距离）、能站、人机能去（安全区外、不是传送点）的随机一格，试 randomSpotTries 次
   * （游荡的下一段 #1722、赏金猎人追上来的落点 #1723）
   */
  private[world] def ringSpot(w: World, from: Cell, near: Int, far: Int, shuns: Boolean): Option[Cell] =
    val rng  = w.rngOf
    val span = far + far + 1
    Iterator.fill(Tuning.current.world(WorldParams.randomSpotTries))(Cell(from.x + rng.random(span) - far, from.y + rng.random(span) - far))
      .find(c => from.chebyshev(c) >= near && w.terrain.inside(c) && w.grid.canSettle(c) && allowed(w, c, shuns))

  /** 这个人机现在用的风格（档表「风格」那一列，现取） */
  private def tactics(p: Bot): BotTactics = p.rank.fold(BotTactics.standard)(BotSquads.tactics)

  /**
   * 想一次（到点了、手不忙时）：crew 是它所在的组层（同伴、警戒、没目标时去哪）。
   * 这一列开了 shieldReflex 时，上次想事情时还有魔法盾、现在没了（打破、到时）就不等到点，手一空就想（#1716，用户 12-07：
   * 「魔法盾破了第一时间补」；仍受施法间隔约束，没到间隔就由下面「施法间隔一到就再想」接上）。
   */
  def think(w: World, p: Bot, mind: BotMind, crew: Crew): Unit =
    def unshielded = mind.shielded && !p.statuses.has(StatusKind.Shield) && tactics(p)(BotParams.shieldReflex)
    if !p.dead && w.now >= p.busyUntil && (w.now >= mind.nextThink || unshielded) then
      given t: BotTactics = tactics(p)
      given aim: Targeting = crew.aim
      mind.nextThink = w.now + t(BotParams.botThinkMs).toLong + w.rngOf.random(t(BotParams.botThinkJitterMs))
      val held  = mind.focus.isDefined
      val mates = crew.allies(p)
      // 威胁算谁挨的打（#1851）：我、同伴（跟着主人的是主人）和他们的宝宝
      val guarded = ((p +: mates) ++ (p +: mates).flatMap(w.retinue.petsOf)).distinctBy(_.id)
      val value = Valuer(w, p, aim, guarded)
      // 看门狗刚报过发呆的目标 botStallMs 内不打，换别的（#1860）
      mind.shunned = mind.shunned.filter((_, at) => w.now - at < t(BotParams.botStallMs))
      val pool  = aim.pool(w, p, mind).filterNot(a => mind.shunned.contains(a.id))
      val focus = aim.pick(w, p, mind, pool, value)
      // 放下目标时怎么收队问组层（守着的追出警戒圈瞬移回站点）
      if focus.isEmpty && held then crew.disengage(w, p)
      // 让神兽知道主人在打谁（神兽变身看主人的目标，MonsterAi）
      p.engaged = focus.map(a => Engaged(a.id, w.now))
      drink(w, p, mind)
      // 喝药占着手（忙）也算在做事
      val step = if w.now >= p.busyUntil then fight(w, p, mind, crew, focus, Scene(pool, value, focus.map(_.id))) else Step.Acted
      watchdog(w, p, mind, focus, step)
      // 施法间隔一到就再想一次，不多等一整轮（不然约 1 秒才放一下，玩家 0.8 秒一下；#1557 用户 12-02 定）
      if p.spellUntil > w.now && p.spellUntil < mind.nextThink then mind.nextThink = p.spellUntil + w.rngOf.random(t(BotParams.botThinkJitterMs))
      mind.shielded = p.statuses.has(StatusKind.Shield)

  // ---------------- 喝药 ----------------

  private def hpPct(p: Player): Int = p.hp * Percent.Whole / math.max(1, p.maxHp)
  private def mpPct(p: Player): Int = p.mp * Percent.Whole / math.max(1, p.stats.maxMp)

  /** 血还是蓝 */
  private enum Gauge:
    case Hp, Mp

  /**
   * 一条喝药规矩：gauge 低于这一列 line 的百分比、包裹里有补给表里这种用途（use）的药就喝一瓶。
   * 慢慢回的药：同一样（血或蓝）的待回池还够回一拍以上时这条不算（Refill.runningLow，#1728）。
   */
  private final case class Sip(use: SupplyUse, gauge: Gauge, line: BotParams.Key[Int])

  /**
   * 喝药的先后（#1707，用户 12-07：一条一条看，门槛到了、包裹里有这种药就喝，没有就跳过看下一条，没有别的兜底和开关）：
   * 急救药（血 < urgentHpPct）→ 太阳水（血 < sunHpPct）→ 太阳水（蓝 < sunMpPct）→ 红药（血 < potionHpPct）→ 蓝药（蓝 < manaPct）。
   * 认哪瓶药看刷出时记在身上的「用途 → 药名」（Bot.drugs，照这一档的补给 bot-supplies.tsv，#1743；换表后在场的照旧认自己带的，#1747）；
   * 门槛在这档风格那一列（卧龙山庄「不满就喝」= 那一列写 100）。
   */
  private val Sips: List[Sip] = List(
    Sip(SupplyUse.Urgent, Gauge.Hp, BotParams.urgentHpPct),
    Sip(SupplyUse.Sun, Gauge.Hp, BotParams.sunHpPct),
    Sip(SupplyUse.Sun, Gauge.Mp, BotParams.sunMpPct),
    Sip(SupplyUse.Hp, Gauge.Hp, BotParams.potionHpPct),
    Sip(SupplyUse.Mp, Gauge.Mp, BotParams.manaPct)
  )

  /** 一样低于上限的百分之 line */
  private def below(p: Player, g: Gauge, line: Int): Boolean = g match
    case Gauge.Hp => p.hp * Percent.Whole < p.maxHp * line
    case Gauge.Mp => p.mp * Percent.Whole < p.stats.maxMp * line

  /** 这一样的药池还够回一拍以上（Refill.runningLow 的反面）：慢回的药先不续 */
  private def mending(p: Player, g: Gauge): Boolean =
    val pools = p.refill.fold(mir.rules.Refill.Pools.empty)(_.pools)
    !mir.rules.Refill.runningLow(g match { case Gauge.Hp => pools.hp; case Gauge.Mp => pools.mp }, p.level)

  /** 照 Sips 从头看，第一条门槛到了、包裹里有这种用途的药（慢回的不在回同一样）的就喝；隔 botPotionGapMs 才喝下一瓶 */
  private def drink(w: World, p: Bot, mind: BotMind)(using t: BotTactics): Unit =
    if w.now - mind.lastPotion >= t(BotParams.botPotionGapMs) then
      val pick = Sips.iterator.filter(s => below(p, s.gauge, t(s.line)) && !(s.use.slow && mending(p, s.gauge))).flatMap { s =>
        p.drugs.get(s.use).flatMap(name => p.bag.iterator.flatten.find(_.name == name))
      }.nextOption()
      pick.foreach { it =>
        if PlayerOps.useItem(w, p, it.uid).isRight then mind.lastPotion = w.now
      }

  // ---------------- 出招 ----------------

  /** 这一下做成了什么：出了手、走了一步（或喝药等占着手），还是没动（等冷却、走不过去；有目标时看门狗按它判发呆） */
  private enum Step:
    case Acted
    case Struck
    case Waited(why: String)

  /** 这一下能瞄的（挑目标策略此刻认的）和对象价值（#1851） */
  private[world] final case class Scene(pool: Vector[Actor], value: Valuer, focus: Option[ActorId])

  /**
   * 有目标没目标都走这里（#1851 分层）：
   *  1. 「先做的事」（这一列的 warriorMoves / wizardMoves / taoistMoves）从头试，第一招放出去就停（道士有目标时上一招是辅助就跳过辅助，#1604）；
   *  2. 法师道士的出招池（wizardSpells / taoistSpells：攻击魔法，#1852 起还有道士的辅助）按分挑一招一个落点放（CastScore）；
   *     没目标时池里只看辅助（没目标也补召、加血加防）；
   *  3. 都没放成：有目标兜底 fallback，没目标 idle。
   */
  private def fight(w: World, p: Player, mind: BotMind, crew: Crew, focus: Option[Actor], scene: Scene)(using t: BotTactics, aim: Targeting): Step =
    val alternates = BotSquads.alternates(p.job)
    val mates = crew.allies(p)
    lazy val board = BotBoard(w, p, scene, mates, crew.wards(p))
    // 放完辅助下一招要先攻击（#1604）：只在此刻真有攻击魔法能对目标放时才跳过辅助（#1860：目标在施法距离外、攻击在冷却时以前一直挡着加血）
    val skipSupport = alternates && mind.owesAttack && focus.exists(tg => attackReady(w, p, tg, board))
    def open(m: BotMove) = !(m.support && skipSupport)
    lazy val pool  = BotParams.spells(p.job).fold(Vector.empty[BotPlay])(t(_)).filter(pl => open(pl.move) && (focus.isDefined || pl.move.support))
    // 放了哪一类招：辅助放完下一招要先攻击（#1604）；挪步（走位）不算出手也不算辅助，不动轮流
    def struck(m: BotMove): Step =
      if alternates then mind.owesAttack = m.support
      Step.Struck
    // 有目标、在施法距离内先按分挑站位（#1853）：挪了就是这一下做的事，留在原地再从出招池挑
    def moved = focus.exists(tg => maneuver(w, p, mind, crew, tg, pool, board, scene))
    t(BotParams.moves(p.job)).find(m => open(m.move) && perform(w, p, mind, crew, m, focus, board)) match
      case Some(m) => struck(m.move)
      case None if moved => Step.Acted
      case None =>
        strike(w, p, pool, board) match
          case Some(m) => struck(m)
          case None =>
            focus match
              case None =>
                idle(w, p, crew)
                Step.Acted
              case Some(tg) =>
                val step = fallback(w, p, tg)
                if alternates && step == Step.Struck then mind.owesAttack = false
                step

  /**
   * 走位打分（#1853，BotSteps）：法师道士在施法距离内、还有放得出的远程攻击魔法（没蓝没符的照兜底走上去砍）、离上次挪步过了 dodgeGapMs 时，
   * 比一次原地和挪一步的分，挪一步高就挪：挪了返回 true。castLog 开着时把这次比过的站位记进服务端日志。
   */
  private def maneuver(w: World, p: Player, mind: BotMind, crew: Crew, tg: Actor, pool: Seq[BotPlay], board: => BotBoard, scene: Scene)(using t: BotTactics, aim: Targeting): Boolean =
    p.job != Job.Warrior && pool.nonEmpty && p.cell.chebyshev(tg.cell) <= SpellRules.CastRange &&
    w.now - mind.lastStep >= t(BotParams.dodgeGapMs) && !spent(w, p, tg) && {
      val mates = (crew.allies(p).filter(_.id != p.id) ++ w.retinue.petsOf(p).filter(m => !m.dead && w.present(m))).map(_.cell)
      val v     = BotSteps.weigh(w, p, tg, pool, board, aim.arena(mind), mates)
      val best = v.best
      if botRule(BotRuleParams.castLog) && v.moves.nonEmpty then
        def show(s: BotSteps.Spot) = s.hop.fold(s"${s.why.label} ${s.score}")(h => s"${s.why.label}→(${h.to.x},${h.to.y}) ${s.score}（招 ${s.cast} 挨打 ${s.harm}）")
        val each = (v.stay +: v.moves.groupBy(_.why).values.map(_.maxBy(_.score)).toVector.sortBy(-_.score)).map(show)
        w.out.chronicle(Chronicle.BotStep(p.charName, rankOf(p), p.cell, show(best), each.mkString("、")))
      best.hop.exists { h =>
        val ok = w.grid.move(p, h.dir, h.run)
        if ok then mind.lastStep = w.now
        ok
      }
    }

  /**
   * 在出招池 plays 里按分挑一下放出去（CastScore），返回放出去的那一招；挑中的放不出（如召唤没地方站）就按分从高到低试别的。
   * bot-rules.tsv castLog 开着时把这次各招的最高分和挑中的记进服务端日志（#1851 调权重用）。
   */
  private def strike(w: World, p: Player, plays: Seq[BotPlay], board: => BotBoard)(using BotTactics): Option[BotMove] =
    if plays.isEmpty then None
    else
      val d = CastScore.decide(plays, board)
      if botRule(BotRuleParams.castLog) && d.options.nonEmpty then
        def name(a: Option[Actor]) = a.fold("脚下") {
          case q: Player  => q.charName
          case m: Monster => w.catalog.displayName(m.defn.name).value
          case _: Npc     => ""
        }
        def show(pk: mir.rules.Pick[Actor]) = s"${w.catalog.skill(pk.skill.id).fold(pk.skill.toString)(_.name)}→${name(pk.target)} ${pk.score}"
        w.out.chronicle(Chronicle.BotCast(p.charName, rankOf(p), p.cell, d.picked.fold("")(show), d.perSkill.map(show).mkString("、")))
      val tries = d.picked.toSeq ++ d.options.filterNot(o => d.picked.contains(o)).sortBy(-_.score)
      tries.find(pk => cast(w, p, pk.skill, pk.target)).map(_.move)

  /** 此刻有攻击魔法能对 tg 放：在施法距离内，先做的事和出招池里对得上它（@人/@怪）的攻击魔法有一个放得出 */
  private def attackReady(w: World, p: Player, tg: Actor, board: BotBoard)(using t: BotTactics): Boolean =
    p.cell.chebyshev(tg.cell) <= SpellRules.CastRange &&
      (t(BotParams.moves(p.job)) ++ BotParams.spells(p.job).fold(Vector.empty[BotPlay])(t(_)))
        .filter(pl => fits(pl, tg) && pl.move.attackSpell).flatMap(_.move.spell).exists(board.ready)

  /** 目标对得上这一招的条件（#1711：人 = 玩家角色，含人机；怪 = 怪物，含宝宝；没写条件 = 不限） */
  private def fits(play: BotPlay, tg: Actor): Boolean = play.admits(tg.isInstanceOf[Player])

  /**
   * 人机看到的局面（#1834；#1851 起给攻击招打分，#1852 起还有辅助）：这里把服务端世界里的东西填进去。
   * 会波及的敌人按挑目标策略认（Targeting.foe，和半月数敌人同一口径），能瞄的是策略此刻认的（Scene.pool），价值是 Scene.value；
   * 加血加防给组层的同伴 mates（含自己），加血的次一档是组层的 wards（#1848）。
   */
  private[world] final class BotBoard(w: World, p: Player, scene: Scene, mates: Vector[Player], others: Vector[Player])(using aim: Targeting, t: BotTactics) extends Board[Actor]:
    def me: Cell                        = p.cell
    def cellOf(a: Actor): Cell          = a.cell
    def isPerson(a: Actor): Boolean     = a.isInstanceOf[Player]
    def isSlowed(a: Actor): Boolean     = a.statuses.has(StatusKind.Slowed)
    def canPoison(a: Actor): Boolean    = Amulets.canAddPoison(w, p, a)
    lazy val foes: Iterable[Actor]      = w.actorsNow.filter(a => a.id != p.id && aim.foe(w, p, a))
    def spared: Iterable[Actor]         = Nil
    def aims: Iterable[Actor]           = scene.pool
    def burning(c: Cell): Boolean       = w.activeFields.exists(_.cell == c)
    // 正锁定的目标比别的敌人值钱 focusEdgePct%（#1860：法术先落在正在打的那个身上，咬住一个打到死再换）
    def worth(a: Actor): Int            =
      val v = scene.value.worth(a)
      if scene.focus.forall(_ == a.id) then v else CastScore.unfocused(v)
    def hp(a: Actor): Int               = a.hp
    def maxHp(a: Actor): Int            = a.maxHp
    def damage(s: Skill, a: Actor): Int =
      damages.getOrElseUpdate((s, a.id), spell(s).fold(0)((d, _) => CastScore.hit(d, power(s), mir.world.skills.SpellCtx.versusOf(a), a.mac)))
    lazy val poisonDamage: Int          = spell(Skill.Poisoning).fold(0)((d, lv) => CastScore.poisonTotal(d, lv, p.stats.sc))
    lazy val bloodHeal: Int             = math.max(0, math.min(p.maxHp - p.hp, CastScore.drain(power(Skill.BloodBite))))
    def ready(s: Skill): Boolean        = readyWithin(s, 0)
    /** 过 ms 毫秒放得出（走位打分问「挪完这一步能放什么」，#1853）：动作、施法间隔、冷却那时都好了，蓝和符按现在的算 */
    def readyWithin(s: Skill, ms: Long): Boolean =
      val at = w.now + ms
      at >= p.busyUntil && at >= p.spellUntil && Combat.affordable(w, p, s) && !p.cooldown.get(s.id).exists(_ > at)
    def mana(s: Skill): Int             = spell(s).fold(0)((d, lv) => SkillCost.mana(d, lv))
    def cooldown(s: Skill): Int         = spell(s).flatMap((d, _) => SkillCost.cooldownMs(s, d, p.stats.skillCutPct)).getOrElse(0)
    def rng: Rng                        = w.rngOf
    def allies: Iterable[Actor]         = mates
    def wards: Iterable[Actor]          = others
    def level(a: Actor): Int            = mir.world.skills.SpellCtx.levelOf(a)
    def mending(a: Actor): Int          = a.mendingLeft
    def armored(s: Skill, a: Actor): Boolean = s match
      case Skill.HolyArmor  => a.statuses.has(StatusKind.ArmorUp)
      case Skill.SoulShield => a.statuses.has(StatusKind.MagicArmorUp)
      case _                => false
    def healAmount: Int                 = power(Skill.Healing)
    def enhancePct: Int                 =
      if p.statuses.has(StatusKind.ScUp) then 0
      else spell(Skill.SoulFireBall).fold(0)((d, lv) => CastScore.boostPct(d, lv, p.stats.sc, p.stats.luck, power(Skill.UltEnhancer)))
    def myMaxHp: Int                    = p.maxHp
    /** 宝宝死了补召（召满骷髅/48 级起白虎和神兽各 SpellRules.SummonsEach 只，用户 11-29 17:35 #1441；开局就带满，#1562）：占谁的名额照宝宝表（同 Taoist.Summon） */
    def canSummon(s: Skill): Boolean   =
      val slot = SpellRules.slotOf(SpellRules.summonBreed(s, p.level))
      p.knows(s) && w.roster.summoned(p).count(_ == slot) < SpellRules.SummonsEach

    /** 学会的这个技能：技能表那一行和等级 */
    private def spell(s: Skill): Option[(mir.data.SkillDef, Int)] =
      for
        l <- p.skill(s.id)
        d <- w.catalog.skill(s.id)
      yield (d, l.level)

    // 一次想事情里走位要算十几遍出招池（BotSteps.weigh），威力和伤害按（技能，对象）缓存（#1860）
    private val damages = scala.collection.mutable.HashMap.empty[(Skill, ActorId), Int]
    private val powers = scala.collection.mutable.Map.empty[Skill, Int]
    private def power(s: Skill): Int =
      powers.getOrElseUpdate(s, spell(s).fold(0)((d, lv) => CastScore.power(s, d, lv, p.stats.mc, p.stats.sc, p.stats.luck)))

  /**
   * 「先做的事」里的一招：放出去了返回 true。能进出招池的招（攻击魔法、道士的辅助）写在这里 = 必放：
   * 只在这一招里按分挑落点（CastScore，分大于 0 才放：没有要加的人、名额满了就不放），攻击魔法要有目标；
   * 其余招（战士招、魔法盾）见 performOwn 和 BotMove 的注释；对敌人的招另看表里写的「@人/@怪」（#1711）。
   */
  private def perform(w: World, p: Player, mind: BotMind, crew: Crew, play: BotPlay, focus: Option[Actor], board: => BotBoard)(using t: BotTactics, aim: Targeting): Boolean =
    if play.move.scored then (focus.isDefined || play.move.support) && strike(w, p, Vector(play), board).isDefined
    else performOwn(w, p, mind, crew, play, focus)

  /** 不进出招池的招：战士招、魔法盾 */
  private def performOwn(w: World, p: Player, mind: BotMind, crew: Crew, play: BotPlay, focus: Option[Actor])(using t: BotTactics, aim: Targeting): Boolean =
    def atFoe(ok: Actor => Boolean)(act: Actor => Boolean) = focus.exists(tg => fits(play, tg) && ok(tg) && act(tg))
    play.move match
      // 逐日：目标在逐日那条线上就蓄上（蓄好了不用再蓄）、朝他出一刀（Combat.styleOf 蓄好了、线上有能打的就出逐日，比烈火先）
      case BotMove.SunSword =>
        atFoe(tg => p.knows(Skill.SunSword) && Combat.sunLine(w, p, p.cell.dirTo(tg.cell)).exists(_._1.id == tg.id)) { tg =>
          (p.sunReady || cast(w, p, Skill.SunSword, None)) && { swing(w, p, tg); true }
        }
      case BotMove.FireSword =>
        atFoe(tg => canStrike(w, p, tg) && !p.fireReady && p.cell.chebyshev(tg.cell) == 1) { tg =>
          p.wideHitOn = wideFoes(w, p, tg) >= t(BotParams.wideHitFoes)
          cast(w, p, Skill.FireSword, None) && { swing(w, p, tg); true }
        }
      case BotMove.Strike =>
        atFoe(canStrike(w, p, _)) { tg => strike(w, p, tg); true }
      // 冲撞：面前那格要空着、或站着比自己等级低的敌人（墙、同伙挡着就一步都冲不出去，白放还自己撞墙挨一下，#1527）
      case BotMove.Rush =>
        atFoe { tg =>
          val d = p.cell.chebyshev(tg.cell)
          d >= t(BotParams.rushMinDist) && d <= t(BotParams.rushMaxDist) && p.cell.aligned(tg.cell) && rushOpen(w, p, p.cell.step(p.cell.dirTo(tg.cell)))
        }(tg => cast(w, p, Skill.Rush, Some(tg)))
      case BotMove.MagicShield => !p.statuses.has(StatusKind.Shield) && cast(w, p, Skill.MagicShield, None)
      // 进出招池的招（攻击魔法、道士的补召、治愈、加防、无极真气）按分挑（perform），不会到这里
      case _ => false

  /** 招式靠哪个攻击魔法远程打人（法师道士兜底时看还有没有蓝放它们；火墙、地狱雷光只打身边，不算；BotMove.ranged） */
  private def shot(m: BotMove): Option[Skill] = m.spell.filter(_ => m.ranged)

  /**
   * 兜底（所有风格都有）：够得着砍、够不着走过去。
   *  - 战士：砍得到就砍，砍不到沿近身的路走过去；
   *  - 法师道士：超出施法距离走过去，否则 closeIn。
   */
  private def fallback(w: World, p: Player, tg: Actor)(using t: BotTactics, aim: Targeting): Step = p.job match
    case Job.Warrior =>
      if canStrike(w, p, tg) then
        strike(w, p, tg)
        Step.Struck
      else
        val path = MeleeReach.path(reachOf(p), walkable(w, p), w.terrain.walkable, p.cell, tg.cell, botRule(BotRuleParams.botPathNodes))
        walked(follow(w, p, path, tg.cell))
    case Job.Wizard | Job.Taoist =>
      if p.cell.chebyshev(tg.cell) > SpellRules.CastRange then walked(approachClear(w, p, tg.cell)) else closeIn(w, p, tg)

  private def walked(moved: Boolean): Step = if moved then Step.Acted else Step.Waited("路被挡住或找不到路")

  /** 烈火、攻杀蓄好了这一刀只打正前方一格（Combat.swing 先挑它们，不出刺杀），要贴身才砍得到 */
  private def reachOf(p: Player): Reach =
    if p.fireReady || p.powerHitReady then Reach.Adjacent else Reach.of(p.longHitOn, p.knows(Skill.LongHit))

  /** 站在这儿就砍得到 t */
  private def canStrike(w: World, p: Player, t: Actor): Boolean = MeleeReach.canStrike(reachOf(p), p.cell, t.cell, w.terrain.walkable)

  /** 战士砍一刀：身边敌人够数就开半月 */
  private def strike(w: World, p: Player, tg: Actor)(using t: BotTactics, aim: Targeting): Unit =
    p.wideHitOn = wideFoes(w, p, tg) >= t(BotParams.wideHitFoes)
    swing(w, p, tg)

  /** 贴身砍一刀（法师道士没蓝时也这样还手） */
  private def swing(w: World, p: Player, t: Actor): Unit = Combat.attack(w, p, p.cell.dirTo(t.cell)): Unit

  /**
   * 法师道士在施法距离内、这一下没放出招：贴身就砍；列表里的攻击魔法都放不出了（没蓝、没符，或列表里没有）就走上去砍（用户 12-02 #1562；没符 #1737）。
   * 放得出只是冷却、施法间隔没到（#1525 起放完魔法 0.6 秒就能走、0.8 秒才能再放）就站着等下一招。
   */
  private def closeIn(w: World, p: Player, tg: Actor)(using BotTactics, Targeting): Step =
    val ready = w.now >= p.busyUntil && w.now >= p.spellUntil
    if ready && p.cell.chebyshev(tg.cell) <= 1 then
      swing(w, p, tg)
      Step.Struck
    else if ready && spent(w, p, tg) then walked(approach(w, p, tg.cell))
    else Step.Waited("在施法距离内等着放招")

  /**
   * 这一列出招里对这个目标能用的攻击魔法（冰咆哮、雷电、火符；条件对不上的不算，#1711）一个都放不出：
   * 没学、没蓝、没护身符（技能层 Combat.affordable，#1737），或列表里没有
   */
  private def spent(w: World, p: Player, tg: Actor)(using t: BotTactics, aim: Targeting): Boolean =
    !(t(BotParams.moves(p.job)) ++ BotParams.spells(p.job).fold(Vector.empty[BotPlay])(t(_))).filter(fits(_, tg)).map(_.move).flatMap(shot).exists(Combat.affordable(w, p, _))

  /**
   * 看门狗（#1707，用户担心人机发呆罚站）：有目标、botStallMs 内没走动没出手，就报一条「人机发呆」（服务端日志）并强行走向目标；
   * 报过后重新计时（一直发呆就每 botStallMs 报一次）。没目标、或这一下做了事就重新计时。
   */
  private def watchdog(w: World, p: Bot, mind: BotMind, focus: Option[Actor], step: Step)(using t: BotTactics): Unit =
    (focus, step) match
      case (Some(tg), Step.Waited(why)) =>
        if w.now - mind.lastActive >= t(BotParams.botStallMs) then
          w.out.chronicle(Chronicle.BotStalled(p.charName, rankOf(p), p.cell, tg.cell, s"$why，${w.now - mind.lastActive} 毫秒没走动没出手"))
          approach(w, p, tg.cell): Unit
          // 放下它，botStallMs 内不当目标，下次想事情重挑（#1860：以前战士在墙边每 5 秒报一次、一直不放）
          mind.shunned = mind.shunned.updated(tg.id, w.now)
          mind.lastActive = w.now
      case _ => mind.lastActive = w.now

  // ---------------- 出手与走位 ----------------

  /** 日志里的档位名号（不是人机、没档为空） */
  private def rankOf(p: Player): String = p match
    case b: Bot => b.rank.getOrElse("")
    case _      => ""

  /**
   * 放一个技能（目标为空是对自己），放出去了返回 true；没学会、冷却中、没蓝没符、离上一个魔法不够施法间隔都是 false。
   */
  private def cast(w: World, p: Player, s: Skill, target: Option[Actor]): Boolean =
    p.knows(s) && Combat.cast(w, p, s.id, SpellTarget(target.fold(p.cell)(_.cell), target)) == Outcome.Done

  /** 冲撞面前这格冲得过去：空地，或站着推得动的（不钉在原地、比自己等级低的敌人） */
  private def rushOpen(w: World, p: Player, front: Cell)(using aim: Targeting): Boolean =
    w.grid.canEnter(front) || w.occupants(front).exists(a => aim.foe(w, p, a) && !Shove.anchored(w, a) && mir.world.skills.SpellCtx.levelOf(a) < p.level)

  /** 朝 t 砍一刀半月砍得到的敌人（挑目标策略认的敌人，#1710）：和半月实际砍到的格子一致（#1586） */
  private def wideFoes(w: World, p: Player, t: Actor)(using aim: Targeting): Int =
    Combat.wideReach(w, p, p.cell.dirTo(t.cell)).count(a => aim.foe(w, p, a))

  private[world] def walkable(w: World, p: Player)(c: Cell): Boolean = w.walkableFor(p)(c) && allowed(w, c, w.hostility.shunsSafeZone(p))

  /** 走到 to 身边；迈出去了返回 true */
  private def approach(w: World, p: Player, to: Cell): Boolean =
    val path = Path.find(walkable(w, p), p.cell, to, botRule(BotRuleParams.botPathNodes), adjacent = true)
    follow(w, p, path, to)

  /**
   * 走到 to 身边，绕开敲我的火墙（#1853 「绕开火墙」：这个职业的 safetyPct 大于 0 才绕）：绕得过去（不踩火走得到 to 身边）就走绕的路，
   * 绕不过去照直走（从火里过）。迈出去了返回 true。
   */
  private def approachClear(w: World, p: Player, to: Cell)(using t: BotTactics, aim: Targeting): Boolean =
    val burns = if BotParams.safety(p.job).exists(t(_) > 0) then BotSteps.fires(w, p).keySet else Set.empty[Cell]
    val nodes = botRule(BotRuleParams.botPathNodes)
    def arrives(path: List[Dir]) = path.foldLeft(p.cell)(_.step(_)).chebyshev(to) <= 1
    val clear = Option.when(burns.nonEmpty)(Path.find(c => walkable(w, p)(c) && !burns(c), p.cell, to, nodes, adjacent = true)).flatten.filter(arrives)
    clear.fold(approach(w, p, to))(path => follow(w, p, Some(path), to))

  /**
   * 沿路迈一下：前两步同向就跑两格、跑不了改走，否则走一格（和玩家点怪、挂机同一条 Stride，#1622）。
   * 走不了就转过去等一下。迈出去了返回 true。
   */
  private def follow(w: World, p: Player, path: Option[List[Dir]], to: Cell): Boolean =
    val moved = path.flatMap(Stride.along).exists(s => (s.run && w.grid.move(p, s.dir, run = true)) || w.grid.move(p, s.dir, run = false))
    if !moved then
      w.grid.face(p, p.cell.dirTo(to))
      p.busyUntil = w.now + botRule(BotRuleParams.stuckWaitMs).toLong
    moved

  /**
   * 没目标（优先级低于打人，#1593）：照组层给的差事走（Crew.errand）。
   *  - 走向一个格子（跟上组里第一个人、巡逻的下一个点）；
   *  - 守着 home：离远了走回去，在 homeLeash 格内偶尔随便走一步；
   *  - 原地不动。
   */
  private def idle(w: World, p: Player, crew: Crew): Unit =
    val rng: Rng = w.rngOf
    crew.errand(w, p) match
      case Errand.Goto(to) => approach(w, p, to): Unit
      case Errand.Loiter(home) =>
        val leash = botRule(BotRuleParams.homeLeash)
        if p.cell.chebyshev(home) > leash then approach(w, p, home): Unit
        else if rng.random(Percent.Whole) < botRule(BotRuleParams.botWanderPct) then
          val d    = Dir.fromCode(rng.random(Dir.values.length))
          val next = p.cell.step(d)
          if walkable(w, p)(next) && home.chebyshev(next) <= leash then w.grid.move(p, d, run = false): Unit
      case Errand.Stay => ()
