package mir.world

import mir.core.*
import mir.model.Job
import mir.rules.{Board, BotSquads, BotTactics, CastScore, Rng, SafeZone, SkillCost, SpellRules}
import mir.model.Skill
import mir.terrain.{MeleeReach, Path, Reach, Stride}
import mir.tuning.{BotMove, BotParams, BotPlay, BotRuleParams, MoveKind, Percent, SupplyUse, Tuning, WorldParams}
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
 *     法师的魔法盾、躲近战这类硬规则，和写在这里的出招池招式（= 必放，盖过打分）；
 *  3. 法师道士的出招池（wizardSpells / taoistSpells）里此刻放得出的每招 × 每个落点按预计效果打分（mir.rules.CastScore，攻击招和玩家智能挂机共用），
 *     按锐度挑一下；#1852 起道士的补召、治愈、加防、无极真气也在池里，和攻击招同一把尺子比（没目标时只看它们）；
 *     bot-rules.tsv castLog 开着时记一条「人机挑招」日志；
 *  4. 兜底：有目标「够得着砍、够不着走过去」（fallback）：战士砍得到就砍、砍不到走过去；法师道士超出施法距离走过去，
 *     贴身就砍，两层里的远程攻击魔法都放不出了（没蓝、没符，#1737）就走上去砍，放得出只是冷却、施法间隔没到就等（#1562）；不退步、不躲火墙；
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
      val pool  = aim.pool(w, p, mind)
      val focus = aim.pick(w, p, mind, pool, value)
      // 放下目标时怎么收队问组层（守着的追出警戒圈瞬移回站点）
      if focus.isEmpty && held then crew.disengage(w, p)
      // 让神兽知道主人在打谁（神兽变身看主人的目标，MonsterAi）
      p.engaged = focus.map(a => Engaged(a.id, w.now))
      drink(w, p, mind)
      // 喝药占着手（忙）也算在做事
      val step = if w.now >= p.busyUntil then fight(w, p, mind, crew, focus, Scene(pool, value)) else Step.Acted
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
  private final case class Scene(pool: Vector[Actor], value: Valuer)

  /**
   * 有目标没目标都走这里（#1851 分层）：
   *  1. 「先做的事」（这一列的 warriorMoves / wizardMoves / taoistMoves）从头试，第一招放出去就停（道士有目标时上一招是辅助就跳过辅助，#1604）；
   *  2. 法师道士的出招池（wizardSpells / taoistSpells：攻击魔法，#1852 起还有道士的辅助）按分挑一招一个落点放（CastScore）；
   *     没目标时池里只看辅助（没目标也补召、加血加防）；
   *  3. 都没放成：有目标兜底 fallback，没目标 idle。
   */
  private def fight(w: World, p: Player, mind: BotMind, crew: Crew, focus: Option[Actor], scene: Scene)(using t: BotTactics, aim: Targeting): Step =
    val alternates = BotSquads.alternates(p.job)
    val skipSupport = alternates && mind.owesAttack && focus.isDefined
    def open(m: BotMove) = !(m.support && skipSupport)
    val mates = crew.allies(p)
    lazy val board = BotBoard(w, p, scene, mates, crew.wards(p))
    lazy val pool  = BotParams.spells(p.job).fold(Vector.empty[BotPlay])(t(_)).filter(pl => open(pl.move) && (focus.isDefined || pl.move.support))
    // 放了哪一类招：辅助放完下一招要先攻击（#1604）；走位招（躲近战）不算出手也不算辅助，不动轮流（#1716）
    def struck(m: BotMove): Step =
      if alternates && m.kind != MoveKind.Maneuver then mind.owesAttack = m.support
      Step.Struck
    t(BotParams.moves(p.job)).find(m => open(m.move) && perform(w, p, mind, crew, m, focus, board)) match
      case Some(m) => struck(m.move)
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
        val rank = p match
          case b: Bot => b.rank.getOrElse("")
          case _      => ""
        w.out.chronicle(Chronicle.BotCast(p.charName, rank, p.cell, d.picked.fold("")(show), d.perSkill.map(show).mkString("、")))
      val tries = d.picked.toSeq ++ d.options.filterNot(o => d.picked.contains(o)).sortBy(-_.score)
      tries.find(pk => cast(w, p, pk.skill, pk.target)).map(_.move)

  /** 目标对得上这一招的条件（#1711：人 = 玩家角色，含人机；怪 = 怪物，含宝宝；没写条件 = 不限） */
  private def fits(play: BotPlay, tg: Actor): Boolean = play.admits(tg.isInstanceOf[Player])

  /**
   * 人机看到的局面（#1834；#1851 起给攻击招打分，#1852 起还有辅助）：这里把服务端世界里的东西填进去。
   * 会波及的敌人按挑目标策略认（Targeting.foe，和半月数敌人同一口径），能瞄的是策略此刻认的（Scene.pool），价值是 Scene.value；
   * 加血加防给组层的同伴 mates（含自己），加血的次一档是组层的 wards（#1848）。
   */
  private final class BotBoard(w: World, p: Player, scene: Scene, mates: Vector[Player], others: Vector[Player])(using aim: Targeting) extends Board[Actor]:
    def me: Cell                        = p.cell
    def cellOf(a: Actor): Cell          = a.cell
    def isPerson(a: Actor): Boolean     = a.isInstanceOf[Player]
    def isSlowed(a: Actor): Boolean     = a.statuses.has(StatusKind.Slowed)
    def canPoison(a: Actor): Boolean    = Amulets.canAddPoison(w, p, a)
    lazy val foes: Iterable[Actor]      = w.actorsNow.filter(a => a.id != p.id && aim.foe(w, p, a))
    def aims: Iterable[Actor]           = scene.pool
    def burning(c: Cell): Boolean       = w.activeFields.exists(_.cell == c)
    def worth(a: Actor): Int            = scene.value(a)
    def hp(a: Actor): Int               = a.hp
    def maxHp(a: Actor): Int            = a.maxHp
    def damage(s: Skill, a: Actor): Int = spell(s).fold(0)((d, _) => CastScore.hit(d, power(s), mir.world.skills.SpellCtx.versusOf(a), a.mac))
    lazy val poisonDamage: Int          = spell(Skill.Poisoning).fold(0)((d, lv) => CastScore.poisonTotal(d, lv, p.stats.sc))
    lazy val bloodHeal: Int             = math.max(0, math.min(p.maxHp - p.hp, CastScore.drain(power(Skill.BloodBite))))
    def ready(s: Skill): Boolean        =
      w.now >= p.busyUntil && w.now >= p.spellUntil && Combat.affordable(w, p, s) && !p.cooldown.get(s.id).exists(_ > w.now)
    def mana(s: Skill): Int             = spell(s).fold(0)((d, lv) => SkillCost.mana(d, lv))
    def rng: Rng                        = w.rngOf
    def allies: Iterable[Actor]         = mates
    def wards: Iterable[Actor]          = others
    def level(a: Actor): Int            = levelOf(a)
    def mending(a: Actor): Int          = a.mendingLeft
    def peril(a: Actor): Int            = scene.value.peril(a)
    def armored(s: Skill, a: Actor): Boolean = s match
      case Skill.HolyArmor  => a.statuses.has(StatusKind.ArmorUp)
      case Skill.SoulShield => a.statuses.has(StatusKind.MagicArmorUp)
      case _                => false
    def healAmount: Int                 = power(Skill.Healing)
    def enhanceAmount: Int              = if p.statuses.has(StatusKind.ScUp) then 0 else power(Skill.UltEnhancer)
    /**
     * 宝宝死了补召（召满骷髅/48 级起白虎和神兽各 SpellRules.SummonsEach 只，用户 11-29 17:35 #1441；开局就带满，#1562）：
     * 召出哪种、占谁的名额照宝宝表（同 Taoist.Summon）；血按技能等级和道术上限加成（SpellRules.summonedBody）
     */
    def summonHp(s: Skill): Int         =
      val breed = SpellRules.summonBreed(s, p.level)
      val slot  = SpellRules.slotOf(breed)
      if w.roster.summoned(p).count(_ == slot) >= SpellRules.SummonsEach then 0
      else
        (for
          (_, lv) <- spell(s)
          md      <- w.catalog.monster(SpellRules.petOf(breed))
        yield SpellRules.summonedBody(md, lv, p.stats.sc.hi).hp).getOrElse(0)

    /** 学会的这个技能：技能表那一行和等级 */
    private def spell(s: Skill): Option[(mir.data.SkillDef, Int)] =
      for
        l <- p.skill(s.id)
        d <- w.catalog.skill(s.id)
      yield (d, l.level)

    private val powers = scala.collection.mutable.Map.empty[Skill, Int]
    private def power(s: Skill): Int =
      powers.getOrElseUpdate(s, spell(s).fold(0)((d, lv) => CastScore.power(s, d, lv, p.stats.mc, p.stats.sc, p.stats.luck)))

  /**
   * 「先做的事」里的一招：放出去了返回 true。能进出招池的招（攻击魔法、道士的辅助）写在这里 = 必放：
   * 只在这一招里按分挑落点（CastScore，分大于 0 才放：没有要加的人、名额满了就不放），攻击魔法要有目标；
   * 其余招（战士招、魔法盾、躲近战）见 performOwn 和 BotMove 的注释；对敌人的招另看表里写的「@人/@怪」（#1711）。
   */
  private def perform(w: World, p: Player, mind: BotMind, crew: Crew, play: BotPlay, focus: Option[Actor], board: => BotBoard)(using t: BotTactics, aim: Targeting): Boolean =
    if play.move.scored then (focus.isDefined || play.move.support) && strike(w, p, Vector(play), board).isDefined
    else performOwn(w, p, mind, crew, play, focus)

  /** 不进出招池的招：战士招、魔法盾、躲近战 */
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
          d >= t(BotParams.rushMinDist) && d <= t(BotParams.rushMaxDist) && inLine(p.cell, tg.cell) && rushOpen(w, p, p.cell.step(p.cell.dirTo(tg.cell)))
        }(tg => cast(w, p, Skill.Rush, Some(tg)))
      case BotMove.MagicShield => !p.statuses.has(StatusKind.Shield) && cast(w, p, Skill.MagicShield, None)
      case BotMove.Dodge        => dodge(w, p, mind, crew, focus)
      // 进出招池的招（攻击魔法、道士的补召、治愈、加防、无极真气）按分挑（perform），不会到这里
      case _ => false

  // ---------------- 躲近战（#1716 遛人） ----------------

  /**
   * 躲近战（用户 12-07 定，目的是遛人：让己方别的人或宝宝去打他，所以只在有靠山时才躲）：
   *  - 谁算威胁：风格那一列 dodgeFrom 里的职业、我的敌人、dodgeHitMs 内打过我或正盯着我打的玩家；
   *  - 什么时候躲：有威胁够得着我（menaced），而且离上次躲过了 dodgeGapMs；
   *  - 靠山：组层给的人选（Crew.cover）里 coverJobs 的职业；一个都没有就拿自己的宝宝当靠山
   *    （用户定「单个的道士绕着宝宝躲」，mir176 补「成队的战士死了道士改绕宝宝」；人机里只有道士带宝宝，法师没有就不躲；
   *    这条先写在代码里，挪进表另议）；
   *  - 躲到哪：refuge。没有靠山、找不到格子就算没放成，接着试下一招（照常放技能，不发呆）。
   */
  private def dodge(w: World, p: Player, mind: BotMind, crew: Crew, focus: Option[Actor])(using t: BotTactics, aim: Targeting): Boolean =
    lazy val threats = menaces(w, p)
    lazy val cover   = shelter(w, p, crew)
    w.now - mind.lastDodge >= t(BotParams.dodgeGapMs) && threats.exists(a => reaches(a.cell, p.cell)) && cover.nonEmpty &&
      refuge(w, p, threats, cover, focus, aim.arena(mind)).exists { s =>
        val moved = w.grid.move(p, s.dir, s.run)
        if moved then mind.lastDodge = w.now
        moved
      }

  /** 会追着我近战的敌人：dodgeFrom 里的职业、我的敌人，dodgeHitMs 内打过我或正盯着我打 */
  private def menaces(w: World, p: Player)(using t: BotTactics, aim: Targeting): Vector[Player] =
    val jobs = t(BotParams.dodgeFrom).toSet
    val hitter = p.hitBy.filter(g => w.now - g.at <= t(BotParams.dodgeHitMs)).map(_.by)
    w.players.filter { q =>
      q.id != p.id && jobs(q.job) && aim.foe(w, p, q) && (hitter.contains(q.id) || q.foe(w.now).contains(p.id))
    }.toVector

  /** 站在 from 的近战够得着 at：dodgeNear 格内（刺杀），或在一条直线上 dodgeLine 格内（冲撞） */
  private def reaches(from: Cell, at: Cell)(using t: BotTactics): Boolean =
    val d = from.chebyshev(at)
    d <= t(BotParams.dodgeNear) || (inLine(from, at) && d <= t(BotParams.dodgeLine))

  /** 靠山：组层给的人选里 coverJobs 的；没有就自己活着、在本图的宝宝 */
  private def shelter(w: World, p: Player, crew: Crew)(using t: BotTactics): Vector[Actor] =
    val jobs   = t(BotParams.coverJobs).toSet
    val people = crew.cover(p).filter(q => jobs(q.job))
    if people.nonEmpty then people else w.retinue.petsOf(p).filter(m => !m.dead && w.present(m))

  /** 一步：朝 dir 走一格或跑两格，到 to */
  private final case class Hop(dir: Dir, run: Boolean, to: Cell)

  /**
   * 躲到哪：走一格或跑一步（两格）能到的格子里，必须离开所有威胁的攻击范围、离最近的靠山不超过 coverLeash 格、不出 anchor 的圈
   * （挑目标策略给的圈，Targeting.arena：守点的是站点，巡逻的是开打时站的地方，半径是警戒范围，用户 12-07 15:14 测到法师越跑越远；
   * 已经在圈外的不许躲得更远，离中心不超过现在的距离，可以贴着同一距离横着躲；跟着主人、追人的不限圈）；
   * 再挑：靠山挡在我和每个威胁中间的 → 离目标还在施法距离内的 → 离靠山近的 → 走的（一样好就少走）。
   * 离靠山近优先于离敌人远：绕着战士转到他身后，不往外跑（用户 12-07 15:14：原来挑离敌人最远的，法师越跑越远）。
   */
  private def refuge(w: World, p: Player, threats: Vector[Player], cover: Vector[Actor], focus: Option[Actor], anchor: Option[(Cell, Int)])(using t: BotTactics): Option[Hop] =
    def inside(c: Cell) = anchor.forall((at, r) => at.chebyshev(c) <= math.max(r, at.chebyshev(p.cell)))
    val hops = for
      d    <- Dir.values.toVector
      run  <- Vector(false, true)
      first = p.cell.step(d)
      path  = if run then Vector(first, first.step(d)) else Vector(first)
      if path.forall(walkable(w, p))
      to    = path.last
      if threats.forall(a => !reaches(a.cell, to)) && cover.exists(_.cell.chebyshev(to) <= t(BotParams.coverLeash)) && inside(to)
    yield Hop(d, run, to)
    def screened(c: Cell) = threats.forall(a => cover.exists(s => between(c, s.cell, a.cell)))
    def inRange(c: Cell)  = focus.forall(_.cell.chebyshev(c) <= SpellRules.CastRange)
    def near(c: Cell)     = cover.map(_.cell.chebyshev(c)).min
    hops.minByOption(h => (!screened(h.to), !inRange(h.to), near(h.to), h.run))

  /** s 挡在 me 和 foe 中间：s 离 foe 比 me 近，而且绕过 s 走不比直走远多少（至多多一格） */
  private def between(me: Cell, s: Cell, foe: Cell): Boolean =
    s.chebyshev(foe) < me.chebyshev(foe) && me.chebyshev(s) + s.chebyshev(foe) <= me.chebyshev(foe) + 1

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
      if p.cell.chebyshev(tg.cell) > SpellRules.CastRange then walked(approach(w, p, tg.cell)) else closeIn(w, p, tg)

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
          w.out.chronicle(Chronicle.BotStalled(p.charName, p.rank.getOrElse(""), p.cell, tg.cell, s"$why，${w.now - mind.lastActive} 毫秒没走动没出手"))
          approach(w, p, tg.cell): Unit
          mind.lastActive = w.now
      case _ => mind.lastActive = w.now

  // ---------------- 出手与走位 ----------------

  private def levelOf(a: Actor): Int = a match
    case q: Player  => q.level
    case m: Monster => m.defn.level
    case _: Npc     => 0

  /**
   * 放一个技能（目标为空是对自己），放出去了返回 true；没学会、冷却中、没蓝没符、离上一个魔法不够施法间隔都是 false。
   */
  private def cast(w: World, p: Player, s: Skill, target: Option[Actor]): Boolean =
    p.knows(s) && Combat.cast(w, p, s.id, SpellTarget(target.fold(p.cell)(_.cell), target)) == Outcome.Done

  /** 冲撞面前这格冲得过去：空地，或站着推得动的（不钉在原地、比自己等级低的敌人） */
  private def rushOpen(w: World, p: Player, front: Cell)(using aim: Targeting): Boolean =
    w.grid.canEnter(front) || w.occupants(front).exists(a => aim.foe(w, p, a) && !Shove.anchored(w, a) && levelOf(a) < p.level)

  /** 朝 t 砍一刀半月砍得到的敌人（挑目标策略认的敌人，#1710）：和半月实际砍到的格子一致（#1586） */
  private def wideFoes(w: World, p: Player, t: Actor)(using aim: Targeting): Int =
    Combat.wideReach(w, p, p.cell.dirTo(t.cell)).count(a => aim.foe(w, p, a))

  private def inLine(a: Cell, b: Cell): Boolean =
    val dx = b.x - a.x
    val dy = b.y - a.y
    dx == 0 || dy == 0 || math.abs(dx) == math.abs(dy)

  private def walkable(w: World, p: Player)(c: Cell): Boolean = w.walkableFor(p)(c) && allowed(w, c, w.hostility.shunsSafeZone(p))

  /** 走到 to 身边；迈出去了返回 true */
  private def approach(w: World, p: Player, to: Cell): Boolean =
    val path = Path.find(walkable(w, p), p.cell, to, botRule(BotRuleParams.botPathNodes), adjacent = true)
    follow(w, p, path, to)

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
