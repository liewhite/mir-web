package mir.rules

import mir.core.Cell
import mir.data.{SkillDef, Span}
import mir.model.{PoisonKind, Skill}
import mir.tuning.{Aid, AttackSpell, BotMove, BotParams, BotPlay, Percent, PoolMove, Shape, SupportSpell, Versus}

/** 出招的人自己的属性（算威力、吸血、减冷却用）：魔法、道术、幸运、血、血上限、减冷却的百分数 */
final case class Caster(mc: Span, sc: Span, luck: Int, hp: Int, maxHp: Int, skillCutPct: Int)

/** 一个对象挨魔法时看的：技能伤害比例按哪一类（spell-vs.tsv）、魔防 */
final case class Guard(versus: Versus, mac: Span)

/**
 * 攻击局面（#1834；#1851 起给攻击招打分；#1861 只给原始数据，伤害、蓝耗由 CastScore 自己算）：挑攻击魔法要看的东西。
 * A 是「一个对象」在这一边的样子：人机在服务端用世界里的 Actor，玩家智能挂机在客户端用视野里的 ActorView。
 * 两边各自把自己看到的填进来，挑招只有 CastScore 这一份。
 */
trait AttackBoard[A]:
  /** 自己站的格子 */
  def me: Cell
  def cellOf(a: A): Cell
  /** 是人（玩家角色，含人机）；不是人就是怪（含宝宝） */
  def isPerson(a: A): Boolean
  /** 中了寒冰掌减速 */
  def isSlowed(a: A): Boolean
  /** 还能给它下毒：身上带着它还没中的那种药粉、它不免疫中毒 */
  def canPoison(a: A): Boolean
  /** 身边看得见的敌人：范围招会波及的 */
  def foes: Iterable[A]
  /**
   * 范围招打得到、却不该打的（玩家挂机开全体、编组、行会模式时的路人、自己和队友的宝宝，#1860）：
   * 落点范围里有它们，这个落点不算。人机的范围招波及谁按挑目标策略认（foes），这里为空。
   */
  def spared: Iterable[A]
  /** 能瞄的（foes 里挑目标策略认的：人机守点不瞄警戒圈外没惹它的人，挂机不瞄别人的怪） */
  def aims: Iterable[A]
  /** 这一格已经有地上法术（火墙等，谁放的都算） */
  def burning(c: Cell): Boolean
  /** 对象价值（不想打的为 0） */
  def worth(a: A): Worth
  def hp(a: A): Int
  def maxHp(a: A): Int
  /** 它挨魔法时看的类别和魔防 */
  def guard(a: A): Guard
  /** 学会的这个技能：技能表那一行和等级；没学会为空 */
  def learned(s: Skill): Option[(SkillDef, Int)]
  /** 自己的属性；还不知道（挂机还没收到自己的属性）为空，这时威力都按 0 算 */
  def caster: Option[Caster]
  /** 此刻放得出：学会了、蓝够、护符带着、冷却和施法间隔都好了 */
  def ready(s: Skill): Boolean
  /** 抽签用的随机数（挑招锐度，#1851） */
  def rng: Rng

  /**
   * 预计伤害、蓝耗这些从上面的原始数据现算的数（Estimate），缓存在局面上（走位一次要算十几遍出招池，#1860）。
   * 只有 mir.rules 里能换（CastScoreSpec 的假局面直接给数，只测打分）
   */
  private[rules] lazy val estimate: Effects[A] = Estimate(this)

/**
 * 辅助局面（#1852 起道士的辅助进出招池；#1861 从攻击局面拆出来，只有人机有：玩家挂机的辅助走设置里的自动开关、不打分）
 */
trait SupportBoard[A] extends AttackBoard[A]:
  /** 加血加防给谁、各是什么关系（含自己；活着、在本图的）：价值按关系取（Kin，#1965），全部一起按分比 */
  def kin: Iterable[(A, Kin)]
  def level(a: A): Int
  /** 治愈术已经落到身上、还没回完的血 */
  def mending(a: A): Int
  /** 身上已经有这个辅助加的防（神圣战甲术、幽灵盾） */
  def armored(s: Skill, a: A): Boolean
  /** 自己身上已经有无极真气 */
  def enhanced: Boolean
  /** 补召这一种（召唤骷髅 / 召唤神兽）的名额还没满 */
  def canSummon(s: Skill): Boolean

/**
 * 辅助招的对象和我是什么关系（#1965，用户 12-14 16:26 定：「分为主人、自己、队友，优先级依次降低，和打法中其他出招统一计算分数」）：
 * 治愈、加防的价值按关系取，所有自己人一起按「价值 × 效果」比，不再分档——主人只少 1% 血时，残血的队友分更高、先救队友。
 */
enum Kin:
  /** 自己；守点的组里的同伴、追同一份悬赏的猎人（没有主人的组层，自己人都是这一档）：worthAlly */
  case Ally
  /** 雇佣兵的主人：worthAllyMaster */
  case Master
  /** 雇佣兵的队友：主人组队里在本图的玩家、他们的雇佣兵，和同一主人的其他雇佣兵（#1848）：worthAllyMate */
  case Mate

  def worth(using t: BotTactics): Worth = Worth(t(this match
    case Ally   => BotParams.worthAlly
    case Master => BotParams.worthAllyMaster
    case Mate   => BotParams.worthAllyMate))

/** 打分用到的预计数：平时由 Estimate 从局面的原始数据现算 */
private[rules] trait Effects[A]:
  /** 这招打 a 一下的预计伤害；没学会为 0 */
  def damage(s: Skill, a: A): Hp
  /** 下一次毒的预计总伤害 */
  def poison: Hp
  /** 放一下噬血预计吸回多少血（不超过自己少掉的血） */
  def bloodHeal: Hp
  /** 放一下治愈术预计回多少血 */
  def heal: Hp
  /** 自己的血上限（噬血吸回的血按它折算） */
  def myMaxHp: Int
  /** 放一次耗多少蓝 */
  def mana(s: Skill): Int
  /** 放完多久才能再放这一招（毫秒，没有自己的冷却为 0）：分一样时先用省蓝、没冷却的（#1860） */
  def cooldown(s: Skill): Int
  /** 此刻放无极真气，往后攻击魔法平均多打百分之几（enhanced：身上已有，为 0） */
  def enhancePct(enhanced: Boolean): Int

/**
 * 从攻击局面的原始数据现算的预计数（#1861：以前人机、挂机的局面各算一遍），威力按技能、伤害按（技能、对象）缓存
 */
private[rules] final class Estimate[A](b: AttackBoard[A]) extends Effects[A]:
  private val powers  = scala.collection.mutable.HashMap.empty[Skill, Int]
  private val damages = scala.collection.mutable.HashMap.empty[(Skill, A), Int]

  /** 这招的预计威力（攻击魔法是扣魔防前的伤害，治愈术是回的血，无极真气是加的道术上限）；没学会、不知道自己属性为 0 */
  def power(s: Skill): Int =
    powers.getOrElseUpdate(s, (for
      (d, lv) <- b.learned(s)
      c       <- b.caster
    yield CastScore.power(s, d, lv, c.mc, c.sc, c.luck)).getOrElse(0))

  def damage(s: Skill, a: A): Hp =
    Hp(damages.getOrElseUpdate((s, a), b.learned(s).fold(0) { (d, _) =>
      val g = b.guard(a)
      CastScore.hit(d, power(s), g.versus, g.mac)
    }))

  lazy val poison: Hp =
    Hp((for
      (d, lv) <- b.learned(Skill.Poisoning)
      c       <- b.caster
    yield CastScore.poisonTotal(d, lv, c.sc)).getOrElse(0).toLong)

  lazy val bloodHeal: Hp = Hp(b.caster.fold(0)(c => math.max(0, math.min(c.maxHp - c.hp, CastScore.drain(power(Skill.BloodBite))))).toLong)

  def heal: Hp = Hp(power(Skill.Healing).toLong)

  def myMaxHp: Int = b.caster.fold(1)(_.maxHp)

  def mana(s: Skill): Int = b.learned(s).fold(0)((d, lv) => SkillCost.mana(d, lv))

  def cooldown(s: Skill): Int =
    b.learned(s).flatMap((d, _) => SkillCost.cooldownMs(s, d, b.caster.fold(0)(_.skillCutPct))).getOrElse(0)

  /** 拿灵魂火符代表道士的攻击魔法 */
  def enhancePct(enhanced: Boolean): Int =
    if enhanced then 0
    else
      (for
        (d, lv) <- b.learned(Skill.SoulFireBall)
        c       <- b.caster
      yield CastScore.boostPct(d, lv, c.sc, c.luck, power(Skill.UltEnhancer))).getOrElse(0)

/** 一招放在哪：招式 move 放 move.skill，对 target（空 = 对自己脚下），落点 cell；score 是这一下的分 */
final case class Pick[A](move: PoolMove, target: Option[A], cell: Cell, score: Score):
  def skill: Skill = move.skill

/**
 * 出招打分（#1851，用户 12-09 定，人机和玩家智能挂机共用）：出招池里此刻放得出的每一招 × 每个落点算一个分，
 *   分 = 波及的每个对象「价值 × 对它的效果占它血上限的多少」之和 − 蓝耗 × manaWorth（#1852 起按占血上限算，用户 12-09 17:51 定；单位见 Tally）；
 * 效果是预计伤害（不超过它剩下的血；预计打得死的再加 killBonusPct%），各招怎么算见 Shape（攻击）和 Aid（辅助），这里按它们穷举。
 * 放不出来的招（冷却、没蓝、没符、不在距离内）不参与。
 * 辅助招（#1852，用户 12-09 定「和攻击同一把尺子」）同样是「价值 × 效果」：自己人的价值按关系（Kin：自己 worthAlly、主人 worthAllyMaster、队友 worthAllyMate，#1965；治愈残血的另加 worthLowHp）；
 * 谁在打我方（敌人的威胁、自己人正在挨打）只用来决定打谁，不抬高出招的分（用户 12-09 18:5x #1860 定：两边一起涨，治愈永远追不上）。
 * 再按这一列的锐度挑（像大模型的温度，用户 12-09 16:14）：只在分数不低于最高分 castShortlistPct% 的里面按分的 k 次方占比抽，
 * castSharpness 写「最高」= 固定选最高分（分一样先选省蓝的、再选冷却短的，#1860：秒杀小怪时别拿流星火雨、灭天火去打）。
 * 范围招的落点范围里有 AttackBoard.spared 的不算。
 * 人机的出招池有攻击和辅助，用辅助局面（decide）；玩家挂机只有攻击招，用攻击局面（decideAttacks，#1861 类型上分开）。
 */
object CastScore:

  /** 挑了一次：options 是参与的全部（分大于 0 的）落点，picked 是挑中的（调试日志列出各招最高分和挑中的，#1851） */
  final case class Decision[A](options: Seq[Pick[A]], picked: Option[Pick[A]]):
    /** 每招分最高的那个落点，分高的在前 */
    def perSkill: Seq[Pick[A]] = options.groupBy(_.skill).values.map(_.maxBy(_.score)).toSeq.sortBy(p => -p.score.value)

  /** 人机：攻击和辅助一起挑 */
  def decide[A](plays: Seq[BotPlay[PoolMove]], b: SupportBoard[A])(using BotTactics): Decision[A] =
    val opts = scoredAll(plays, b, Stance(b.me, b.ready))
    Decision(opts, choose(opts, b))

  /** 玩家挂机：只有攻击招 */
  def decideAttacks[A](plays: Seq[BotPlay[AttackSpell]], b: AttackBoard[A])(using BotTactics): Decision[A] =
    val opts = attacksAt(plays, b, Stance(b.me, b.ready))
    Decision(opts, choose(opts, b))

  /** 挂机攻击招池里分最高（或抽中）的那一下；一个能放的都没有为空 */
  def best[A](plays: Seq[BotPlay[AttackSpell]], b: AttackBoard[A])(using BotTactics): Option[Pick[A]] = decideAttacks(plays, b).picked

  /**
   * 站在哪、哪些招到时放得出（#1853 走位打分）：at 是站的格子，ready 是到那时放得出的招。
   * 挑招时就是此刻的（AttackBoard.me、AttackBoard.ready）；走位时问「走到 at、走完那一刻能放的最好一招多少分」。
   */
  final case class Stance(at: Cell, ready: Skill => Boolean)

  /** 站成 stance 时出招池里最好一下的分（不抽签、不耗随机数；一个能放的都没有为 0）：走位打分用（#1853） */
  def top[A](plays: Seq[BotPlay[PoolMove]], b: SupportBoard[A], stance: Stance)(using BotTactics): Score =
    scoredAll(plays, b, stance).map(_.score).maxOption.getOrElse(Score.zero)

  /**
   * 站成 stance 时所有分大于 0 的落点，按池里写的先后（choose 遇到分、蓝耗、冷却都一样的取先出现的）；
   * 无极真气的分看这一下最好的攻击招（加了道术，往后几下都多打几成），所以它排最后、等别的算完
   */
  private def scoredAll[A](plays: Seq[BotPlay[PoolMove]], b: SupportBoard[A], stance: Stance)(using BotTactics): Seq[Pick[A]] =
    val spared = b.spared.toVector
    def enhances(pl: BotPlay[PoolMove]) = pl.move match
      case s: SupportSpell => s.aid == Aid.Enhance
      case _: AttackSpell  => false
    def one(strongest: Score)(pl: BotPlay[PoolMove]): Seq[Pick[A]] = pl.move match
      case a: AttackSpell  => attack(BotPlay(a, pl.on), b, stance, spared)
      case s: SupportSpell => aid(s, b, strongest, stance)
    val (enhance, rest) = plays.partition(enhances)
    val others    = rest.flatMap(one(Score.zero))
    val strongest = others.collect { case Pick(_: AttackSpell, _, _, score) => score }.maxOption.getOrElse(Score.zero)
    others ++ enhance.flatMap(one(strongest))

  /** 攻击招在 stance 时所有分大于 0 的落点 */
  private def attacksAt[A](plays: Seq[BotPlay[AttackSpell]], b: AttackBoard[A], stance: Stance)(using BotTactics): Seq[Pick[A]] =
    val spared = b.spared.toVector
    plays.flatMap(attack(_, b, stance, spared))

  /** 按锐度挑（入围门槛外的永远抽不到）；最高分有几个时先取省蓝的、再取冷却短的 */
  private def choose[A](opts: Seq[Pick[A]], b: AttackBoard[A])(using t: BotTactics): Option[Pick[A]] =
    val rng = b.rng
    val est = b.estimate
    opts.minByOption(o => (-o.score.value, est.mana(o.skill), est.cooldown(o.skill))).flatMap { top =>
      t(BotParams.castSharpness) match
        case None => Some(top)
        case Some(k) =>
          val shortlist = opts.filter(_.score * Percent.Whole >= top.score * t(BotParams.castShortlistPct).toLong)
          val weights   = shortlist.map(o => math.pow(o.score.value.toDouble / top.score.value, k))
          val roll      = rng.random(Int.MaxValue).toDouble / Int.MaxValue * weights.sum
          val upTo      = weights.scanLeft(0d)(_ + _).tail
          shortlist.zip(upTo).find(_._2 > roll).map(_._1).orElse(shortlist.lastOption)
    }

  /** 蓝耗扣的分 */
  private def manaCost[A](s: Skill, b: AttackBoard[A])(using t: BotTactics): Score = Score(b.estimate.mana(s).toLong * t(BotParams.manaWorth))

  /** 一个攻击招站成 stance 时分大于 0 的落点；spared（AttackBoard.spared）在范围里的落点不算 */
  private def attack[A](play: BotPlay[AttackSpell], b: AttackBoard[A], stance: Stance, spared: Vector[A])(using t: BotTactics): Seq[Pick[A]] =
    val me   = stance.at
    val move = play.move
    val s    = move.skill
    if !stance.ready(s) then Nil
    else
      val est = b.estimate
      def dist(a: A): Int = b.cellOf(a).chebyshev(me)
      def counted(a: A)   = play.admits(b.isPerson(a))
      val aims = b.aims.filter(a => counted(a) && dist(a) <= SpellRules.CastRange).toVector
      lazy val hurt = b.foes.filter(counted).toVector
      def around(c: Cell, r: Int) = hurt.filter(f => b.cellOf(f).chebyshev(c) <= r)
      def cross(c: Cell)          = hurt.filter(f => b.cellOf(f).manhattan(c) <= 1)
      // 这一片里没有打得到却不该打的（#1860）
      def clear(c: Cell, r: Int)  = !spared.exists(a => b.cellOf(a).chebyshev(c) <= r)
      def clearCross(c: Cell)     = !spared.exists(a => b.cellOf(a).manhattan(c) <= 1)
      lazy val cost = manaCost(s, b)
      def scored(tg: Option[A], at: Cell, value: Score) = Pick(move, tg, at, value - cost)
      def pick(tg: Option[A], at: Cell, victims: Vector[A], hits: Int, extra: Score = Score.zero): Pick[A] =
        scored(tg, at, Score.sum(victims.map(gain(s, _, hits, b))) + extra)
      def single(a: A, extra: Score = Score.zero) = pick(Some(a), b.cellOf(a), Vector(a), 1, extra)
      val picks = move.shape match
        case Shape.Single => aims.map(single(_))
        // 寒冰掌为的是减速（#1773 只减玩家）：只打人（#1775）；没在减速的另算减速的分
        case Shape.Frost =>
          aims.filter(b.isPerson).map { a =>
            val slow = if b.isSlowed(a) then Score.zero else gain(s, a, 1, b) * t(BotParams.slowWorthPct).toLong / Percent.Whole
            single(a, slow)
          }
        // 噬血：吸回自己的血按自己人价值另算
        case Shape.Bite =>
          val drink = Worth(t(BotParams.worthAlly)).of(Share.of(est.bloodHeal.pctOf(t(BotParams.healWorthPct)), est.myMaxHp))
          aims.map(a => single(a, drink))
        case Shape.Poison =>
          aims.filter(b.canPoison).map { a =>
            val hp = est.poison.min(Hp(b.hp(a))).pctOf(t(BotParams.poisonWorthPct))
            scored(Some(a), b.cellOf(a), b.worth(a).of(Share.of(hp, b.maxHp(a))))
          }
        case Shape.Blast =>
          aims.filter(a => clear(b.cellOf(a), SpellRules.BlastRadius)).map(a => pick(Some(a), b.cellOf(a), around(b.cellOf(a), SpellRules.BlastRadius), 1))
        case Shape.Storm =>
          Option.when(clear(me, SpellRules.ThunderStormRadius))(pick(None, me, around(me, SpellRules.ThunderStormRadius), 1)).toSeq
        case Shape.Meteor =>
          aims.filter(a => clear(b.cellOf(a), SpellRules.MeteorRadius))
            .map(a => pick(Some(a), b.cellOf(a), around(b.cellOf(a), SpellRules.MeteorRadius), SpellRules.meteorHitsMs.size))
        case Shape.Wall =>
          aims.filter(a => !b.burning(b.cellOf(a)) && clearCross(b.cellOf(a)))
            .map(a => pick(Some(a), b.cellOf(a), cross(b.cellOf(a)), t(BotParams.fireWallTicks)))
      picks.filter(_.score > Score.zero)

  /** 一个辅助招站成 stance 时分大于 0 的落点；strongest 是同一次里最好的攻击招的分（无极真气用） */
  private def aid[A](move: SupportSpell, b: SupportBoard[A], strongest: Score, stance: Stance)(using t: BotTactics): Seq[Pick[A]] =
    val me = stance.at
    val s  = move.skill
    if !stance.ready(s) then Nil
    else
      val est = b.estimate
      def dist(a: A): Int = b.cellOf(a).chebyshev(me)
      lazy val cost = manaCost(s, b)
      def scored(tg: Option[A], at: Cell, value: Score) = Pick(move, tg, at, value - cost)
      lazy val friends = b.kin.filter((a, _) => dist(a) <= SpellRules.CastRange).toVector
      val allyWorth = Worth(t(BotParams.worthAlly))
      // 自己人的价值按关系（Kin，#1965；正在挨打不另加，#1860）；治愈救急，残血的另加（加防是往后慢慢挡的，不另加）
      def ally(a: A, kin: Kin, hp: Hp, urgent: Boolean = false): Score =
        (if urgent then kin.worth + Worth(lowHp(b.hp(a), b.maxHp(a))) else kin.worth).of(Share.of(hp, b.maxHp(a)))
      val picks = move.aid match
        // 治愈：回得上的血（少掉的血扣掉待回的）；主人、自己、队友一起按分比（#1965 起不再分档）
        case Aid.Heal =>
          val amount = est.heal
          friends.flatMap { (a, kin) =>
            val gap = Hp(math.max(0, b.maxHp(a) - b.hp(a) - b.mending(a)).toLong)
            val hp  = amount.min(gap).pctOf(t(BotParams.healWorthPct))
            Option.when(hp.value > 0)(scored(Some(a), b.cellOf(a), ally(a, kin, hp, urgent = true)))
          }
        // 神圣战甲、幽灵盾：落在哪个自己人身上，周围 DefenceRadius 格内没有这种防的都加上，各按各的关系算价值
        case Aid.Armor =>
          friends.map { (c, _) =>
            val covered = friends.filter((a, _) => b.cellOf(a).chebyshev(b.cellOf(c)) <= SpellRules.DefenceRadius && !b.armored(s, a))
            scored(Some(c), b.cellOf(c), Score.sum(covered.map((a, kin) => ally(a, kin, Hp(SpellRules.defenceUpAmount(b.level(a)).toLong) * t(BotParams.armorHits)))))
          }
        // 无极真气：往后 enhanceHits 下攻击魔法各多打 enhancePct%，按这一下最好的攻击招折
        case Aid.Enhance => Seq(scored(None, me, strongest * est.enhancePct(b.enhanced).toLong * t(BotParams.enhanceHits).toLong / Percent.Whole))
        // 补召：多一个满血的自己人（宝宝）× summonWorthPct%
        case Aid.Summon =>
          Option.when(b.canSummon(s))(scored(None, me, allyWorth.of(Share.percent(t(BotParams.summonWorthPct))))).toSeq
      picks.filter(_.score > Score.zero)

  /** 价值 worth、血上限 maxHp 的对象掉（或回）hp 血值多少分，和各招同一把尺子（走位算自己预计挨的打，#1853） */
  def stake(worth: Worth, hp: Hp, maxHp: Int): Score = worth.of(Share.of(hp, maxHp))

  /** 打 v hits 下的分：伤害不超过它剩下的血，预计打得死再加 killBonusPct%，占它血上限的多少 × 价值 */
  private def gain[A](s: Skill, v: A, hits: Int, b: AttackBoard[A])(using t: BotTactics): Score =
    val dmg = b.estimate.damage(s, v) * hits
    val hp  = Hp(b.hp(v).toLong)
    val eff = if dmg >= hp then hp.pctOf(Percent.Whole + t(BotParams.killBonusPct)) else dmg
    stake(b.worth(v), eff, b.maxHp(v))

  /**
   * 没锁定的敌人出招打分时的价值（#1860，用户 12-09 定「法术优先打正在打的那个」）：按 100 ÷（100 + focusEdgePct）折算，
   * 锁定的目标和自己人不变，所以治愈、加防和打锁定目标的比法不变（人机 BotBoard、挂机 PilotBoard 共用）
   */
  def unfocused(worth: Worth)(using t: BotTactics): Worth =
    Worth((worth.pct * Percent.Whole / (Percent.Whole + t(BotParams.focusEdgePct))).toInt)

  /** 残血（低于 switchLowHpPct）另加的价值 worthLowHp：打敌人（人机挑目标 Valuer）和治自己人同一条线、同一个数 */
  def lowHp(hp: Int, maxHp: Int)(using t: BotTactics): Int =
    if hp.toLong * Percent.Whole < maxHp.toLong * t(BotParams.switchLowHpPct) then t(BotParams.worthLowHp) else 0

  /** 取随机数的最小、最大两头的平均（公式对随机数单调，技能说明同法求上下限，#1165；人机走位估挨打也用） */
  def mean(f: Rng ?=> Int): Int =
    val ends = Seq(Rng.lowest, Rng.highest).map(r => f(using r))
    ends.sum / ends.size

  /** 法师、道士魔法一下的预计威力（攻击魔法是扣魔防前的伤害，治愈术是回的血，无极真气是加的道术上限；人物属性 mc、sc、luck，技能 level 级） */
  def power(s: Skill, d: SkillDef, level: Int, mc: Span, sc: Span, luck: Int): Int = s match
    case Skill.SoulFireBall => mean(SpellRules.scDamage(d, level, sc, luck))
    case Skill.Healing      => mean(SpellRules.heal(d, level, sc, luck))
    case Skill.UltEnhancer  => mean(SpellRules.ultEnhancerAmount(level, sc, luck))
    case Skill.BloodBite    => mean(SpellRules.bloodBiteDamage(d, level, sc, luck))
    case _                  => mean(SpellRules.mcDamage(d, level, mc, luck))

  /** 打一个 vs 类、魔防 mac 的对象一下的预计伤害：威力乘技能伤害比例（spell-vs.tsv），再扣平均魔防（不低于 0） */
  def hit(d: SkillDef, power: Int, vs: Versus, mac: Span): Int =
    mean(Rules.afterMagicArmor(SpellRules.versus(d, vs, power), mac))

  /**
   * 无极真气加 amount 道术上限后，灵魂火符平均多打百分之几（道士的攻击魔法都按道术算，拿火符代表；#1852 无极真气打分用）
   */
  def boostPct(fire: SkillDef, level: Int, sc: Span, luck: Int, amount: Int): Int =
    val base = power(Skill.SoulFireBall, fire, level, Span.zero, sc, luck)
    val up   = power(Skill.SoulFireBall, fire, level, Span.zero, sc.copy(hi = sc.hi + amount), luck)
    ((up - base).toLong * Percent.Whole / math.max(1, base)).toInt

  /** 噬血打出 power 威力时吸回的血 */
  def drain(power: Int): Int = SpellRules.bloodBiteHeal(power)

  /** 下一次绿毒的预计总伤害（每跳掉的血 × 跳数） */
  def poisonTotal(d: SkillDef, level: Int, sc: Span): Int =
    mean {
      val dose = SpellRules.poisonDose(d, level, sc, PoisonKind.Green)
      (dose.power * (dose.secs * 1000L) / math.max(1, SpellRules.PoisonTickMs)).toInt
    }

/** 一个攻击魔法此刻的状态（#1861 收拢「有没有远程魔法可放」：人机兜底、挂机挑怪和站着等都问 Arsenal） */
enum Charge:
  /** 放得出 */
  case Ready
  /** 学会了、有蓝有符，只是冷却或施法间隔没到 */
  case Waiting
  /** 缺东西：没学会、没蓝、没符（挂机：刚因缺东西放不出来过） */
  case Lacking

/** 一串招里对得上目标的远程攻击魔法（AttackSpell.ranged）各自的状态 */
final case class Arsenal(charges: Vector[Charge]):
  /** 一个都放不了（都缺东西，或表里没有）：法师道士只能走上去砍 */
  def spent: Boolean = !charges.exists(_ != Charge.Lacking)
  /** 有一个只是在等冷却、施法间隔：站着等它，不上去砍 */
  def waiting: Boolean = charges.contains(Charge.Waiting)

object Arsenal:
  /**
   * plays 里对得上目标（isPerson：是不是人，看表里写的「@人/@怪」，#1711）的远程攻击魔法，各问一次 charge；
   * 火墙、地狱雷光、下毒只打身边或不伤血，不算（AttackSpell.ranged）
   */
  def of(plays: Seq[BotPlay[BotMove]], isPerson: Boolean, charge: Skill => Charge): Arsenal =
    Arsenal(BotPlay.attacks(plays).filter(p => p.move.ranged && p.admits(isPerson)).map(p => charge(p.move.skill)))
