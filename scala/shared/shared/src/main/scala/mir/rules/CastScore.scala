package mir.rules

import mir.core.Cell
import mir.data.{SkillDef, Span}
import mir.model.{PoisonKind, Skill}
import mir.tuning.{BotMove, BotParams, BotPlay, Percent, Versus}

/**
 * 局面（#1834；#1851 起给攻击招打分）：挑攻击魔法要看的东西。A 是「一个对象」在这一边的样子：人机在服务端用世界里的 Actor，
 * 玩家智能挂机在客户端用视野里的 ActorView。两边各自把自己看到的填进来，挑招只有 CastScore 这一份。
 */
trait Board[A]:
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
  /** 对象价值（百分数，100 = 一只普通的怪；不想打的为 0） */
  def worth(a: A): Int
  def hp(a: A): Int
  def maxHp(a: A): Int
  /** 这招打 a 一下的预计伤害（CastScore.hit）；没学会为 0 */
  def damage(s: Skill, a: A): Int
  /** 下一次毒的预计总伤害（CastScore.poisonTotal） */
  def poisonDamage: Int
  /** 放一下噬血预计吸回多少血（不超过自己少掉的血） */
  def bloodHeal: Int
  /** 此刻放得出：学会了、蓝够、护符带着、冷却和施法间隔都好了 */
  def ready(s: Skill): Boolean
  /** 放一次耗多少蓝 */
  def mana(s: Skill): Int
  /** 放完多久才能再放这一招（毫秒，没有自己的冷却为 0）：分一样时先用省蓝、没冷却的（#1860） */
  def cooldown(s: Skill): Int
  /** 抽签用的随机数（挑招锐度，#1851） */
  def rng: Rng

  // ---- 辅助招要看的（#1852；玩家挂机的辅助走设置里的自动开关、不打分，那边全给空和 0） ----
  /** 加血加防给谁（含自己；活着、在本图的） */
  def allies: Iterable[A]
  /** 加血的次一档：allies 里没有要加的才看（同一主人的其他雇佣兵，#1848） */
  def wards: Iterable[A]
  def level(a: A): Int
  /** 治愈术已经落到身上、还没回完的血 */
  def mending(a: A): Int
  /** 身上已经有这个辅助加的防（神圣战甲术、幽灵盾） */
  def armored(s: Skill, a: A): Boolean
  /** 放一下治愈术预计回多少血 */
  def healAmount: Int
  /** 此刻放无极真气，往后攻击魔法平均多打百分之几（身上已有为 0） */
  def enhancePct: Int
  /** 补召这一种（召唤骷髅 / 召唤神兽）的名额还没满 */
  def canSummon(s: Skill): Boolean
  /** 自己的血上限（噬血吸回的血按它折算） */
  def myMaxHp: Int

/** 一招放在哪：招式 move 放 skill，对 target（空 = 对自己脚下），落点 cell；score 是这一下的分 */
final case class Pick[A](move: BotMove, skill: Skill, target: Option[A], cell: Cell, score: Long)

/**
 * 攻击招打分（#1851，用户 12-09 定，人机和玩家智能挂机共用）：攻击招池里此刻放得出的每一招 × 每个落点算一个分，
 *   分 = 波及的每个对象「价值 × 对它的效果占它血上限的百分数」之和 − 蓝耗 × manaWorth（#1852 起按占血上限算，用户 12-09 17:51 定）；
 * 效果是预计伤害（不超过它剩下的血；预计打得死的再加 killBonusPct%），寒冰掌打没在减速的人另加 slowWorthPct%、下毒按毒的总伤害、噬血另加吸回的血、
 * 火墙按 fireWallTicks 跳、流星火雨按砸几下。放不出来的招（冷却、没蓝、没符、不在距离内）不参与。
 * 辅助招（#1852，用户 12-09 定「和攻击同一把尺子」）同样是「价值 × 效果」：自己人的价值是 worthAlly（治愈残血的另加 worthLowHp）；
 * 谁在打我方（敌人的威胁、自己人正在挨打）只用来决定打谁，不抬高出招的分（用户 12-09 18:5x #1860 定：两边一起涨，治愈永远追不上），
 * 治愈 = 回得上的血（扣掉待回的）× healWorthPct%、神圣战甲 / 幽灵盾 = 落点 DefenceRadius 格内没有这种防的每个自己人 加的防 × armorHits（都占那人血上限的百分数），
 * 无极真气 = 这一下最好的攻击招的分 × 多打的百分数 × enhanceHits 下、补召 = 多一个满血的自己人 × summonWorthPct%。
 * 再按这一列的锐度挑（像大模型的温度，用户 12-09 16:14）：只在分数不低于最高分 castShortlistPct% 的里面按分的 k 次方占比抽，
 * castSharpness 写「最高」= 固定选最高分（分一样先选省蓝的、再选冷却短的，#1860：秒杀小怪时别拿流星火雨、灭天火去打）。
 * 范围招的落点范围里有 Board.spared 的不算。各招打谁、打多大一片见 options。
 */
object CastScore:

  /** 攻击招池里分最高（或抽中）的那一下；一个能放的都没有为空 */
  def best[A](plays: Seq[BotPlay], b: Board[A])(using t: BotTactics): Option[Pick[A]] = decide(plays, b).picked

  /** 挑了一次：options 是参与的全部（分大于 0 的）落点，picked 是挑中的（调试日志列出各招最高分和挑中的，#1851） */
  final case class Decision[A](options: Seq[Pick[A]], picked: Option[Pick[A]]):
    /** 每招分最高的那个落点，分高的在前 */
    def perSkill: Seq[Pick[A]] = options.groupBy(_.skill).values.map(_.maxBy(_.score)).toSeq.sortBy(-_.score)

  def decide[A](plays: Seq[BotPlay], b: Board[A])(using t: BotTactics): Decision[A] =
    val opts = scoredAll(plays, b, Stance(b.me, b.ready))
    Decision(opts, choose(opts, b))

  /**
   * 站在哪、哪些招到时放得出（#1853 走位打分）：at 是站的格子，ready 是到那时放得出的招。
   * 挑招时就是此刻的（Board.me、Board.ready）；走位时问「走到 at、走完那一刻能放的最好一招多少分」。
   */
  final case class Stance(at: Cell, ready: Skill => Boolean)

  /** 站成 stance 时出招池里最好一下的分（不抽签、不耗随机数；一个能放的都没有为 0）：走位打分用（#1853） */
  def top[A](plays: Seq[BotPlay], b: Board[A], stance: Stance)(using BotTactics): Long =
    scoredAll(plays, b, stance).map(_.score).maxOption.getOrElse(0L)

  /** 站成 stance 时所有分大于 0 的落点 */
  private def scoredAll[A](plays: Seq[BotPlay], b: Board[A], stance: Stance)(using BotTactics): Seq[Pick[A]] =
    // 无极真气的分看这一下最好的攻击招（加了道术，往后几下都多打几成），所以先算别的
    val (enhance, rest) = plays.partition(_.move.spell.contains(Skill.UltEnhancer))
    val spared    = b.spared.toVector
    val others    = rest.flatMap(options(_, b, 0L, stance, spared))
    val strongest = others.filter(_.move.attackSpell).map(_.score).maxOption.getOrElse(0L)
    (others ++ enhance.flatMap(options(_, b, strongest, stance, spared))).filter(_.score > 0)

  /** 按锐度挑（入围门槛外的永远抽不到）；最高分有几个时先取省蓝的、再取冷却短的 */
  private def choose[A](opts: Seq[Pick[A]], b: Board[A])(using t: BotTactics): Option[Pick[A]] =
    val rng = b.rng
    opts.minByOption(o => (-o.score, b.mana(o.skill), b.cooldown(o.skill))).flatMap { top =>
      t(BotParams.castSharpness) match
        case None => Some(top)
        case Some(k) =>
          val shortlist = opts.filter(_.score * Percent.Whole >= top.score * t(BotParams.castShortlistPct))
          val weights   = shortlist.map(o => math.pow(o.score.toDouble / top.score, k))
          val roll      = rng.random(Int.MaxValue).toDouble / Int.MaxValue * weights.sum
          val upTo      = weights.scanLeft(0d)(_ + _).tail
          shortlist.zip(upTo).find(_._2 > roll).map(_._1).orElse(shortlist.lastOption)
    }

  /**
   * 一招站成 stance 时所有的落点和分；strongest 是同一次里最好的攻击招的分（只有无极真气用）；
   * spared（Board.spared）在范围里的落点不算
   */
  private def options[A](play: BotPlay, b: Board[A], strongest: Long, stance: Stance, spared: Vector[A])(using t: BotTactics): Seq[Pick[A]] =
    val me = stance.at
    play.move.spell.filter(stance.ready).fold(Seq.empty[Pick[A]]) { s =>
      def dist(a: A): Int = b.cellOf(a).chebyshev(me)
      def counted(a: A)   = play.admits(b.isPerson(a))
      val aims = b.aims.filter(a => counted(a) && dist(a) <= SpellRules.CastRange).toVector
      lazy val hurt = b.foes.filter(counted).toVector
      def around(c: Cell, r: Int) = hurt.filter(f => b.cellOf(f).chebyshev(c) <= r)
      def cross(c: Cell)          = hurt.filter(f => b.cellOf(f).manhattan(c) <= 1)
      // 这一片里没有打得到却不该打的（#1860）
      def clear(c: Cell, r: Int)  = !spared.exists(a => b.cellOf(a).chebyshev(c) <= r)
      def clearCross(c: Cell)     = !spared.exists(a => b.cellOf(a).manhattan(c) <= 1)
      lazy val cost = b.mana(s).toLong * t(BotParams.manaWorth)
      def scored(tg: Option[A], at: Cell, value: Long) = Pick(play.move, s, tg, at, value - cost)
      def pick(tg: Option[A], at: Cell, victims: Vector[A], hits: Int, extra: Long = 0): Pick[A] =
        scored(tg, at, victims.map(gain(s, _, hits, b)).sum + extra)
      def single(a: A, extra: Long = 0) = pick(Some(a), b.cellOf(a), Vector(a), 1, extra)
      lazy val friends = b.allies.filter(dist(_) <= SpellRules.CastRange).toVector
      // 自己人的价值：worthAlly（正在挨打不另加，#1860）；治愈救急，残血的另加（加防是往后慢慢挡的，不另加）
      def ally(a: A, hp: Long, urgent: Boolean = false) =
        valued(t(BotParams.worthAlly).toLong + (if urgent then lowHp(b.hp(a), b.maxHp(a)) else 0), share(hp, b.maxHp(a)))
      s match
        // 治愈：回得上的血（少掉的血扣掉待回的）；allies 里没有要加的才看 wards（#1848 排在主人和自己之后）
        case Skill.Healing =>
          def mend(xs: Vector[A]) = xs.map { a =>
            val gap = math.max(0, b.maxHp(a) - b.hp(a) - b.mending(a))
            a -> math.min(b.healAmount, gap).toLong * t(BotParams.healWorthPct) / Percent.Whole
          }.filter(_._2 > 0)
          val first = mend(friends)
          val heals = if first.nonEmpty then first else mend(b.wards.filter(dist(_) <= SpellRules.CastRange).toVector)
          heals.map((a, hp) => scored(Some(a), b.cellOf(a), ally(a, hp, urgent = true)))
        // 神圣战甲、幽灵盾：落在哪个自己人身上，周围 DefenceRadius 格内没有这种防的都加上
        case Skill.HolyArmor | Skill.SoulShield =>
          friends.map { c =>
            val covered = friends.filter(a => b.cellOf(a).chebyshev(b.cellOf(c)) <= SpellRules.DefenceRadius && !b.armored(s, a))
            scored(Some(c), b.cellOf(c), covered.map(a => ally(a, SpellRules.defenceUpAmount(b.level(a)).toLong * t(BotParams.armorHits))).sum)
          }
        // 无极真气：往后 enhanceHits 下攻击魔法各多打 enhancePct%，按这一下最好的攻击招折
        case Skill.UltEnhancer => Seq(scored(None, me, strongest * b.enhancePct * t(BotParams.enhanceHits) / Percent.Whole))
        // 补召：多一个满血的自己人（宝宝）× summonWorthPct%
        case Skill.SummonSkeleton | Skill.SummonShinsu =>
          Option.when(b.canSummon(s))(scored(None, me, valued(t(BotParams.worthAlly).toLong, share(t(BotParams.summonWorthPct).toLong, Percent.Whole)))).toSeq
        case Skill.ThunderStorm =>
          Option.when(clear(me, SpellRules.ThunderStormRadius))(pick(None, me, around(me, SpellRules.ThunderStormRadius), 1)).toSeq
        case Skill.IceStorm | Skill.FireBang =>
          aims.filter(a => clear(b.cellOf(a), SpellRules.BlastRadius)).map(a => pick(Some(a), b.cellOf(a), around(b.cellOf(a), SpellRules.BlastRadius), 1))
        case Skill.MeteorRain =>
          aims.filter(a => clear(b.cellOf(a), SpellRules.MeteorRadius))
            .map(a => pick(Some(a), b.cellOf(a), around(b.cellOf(a), SpellRules.MeteorRadius), SpellRules.meteorHitsMs.size))
        case Skill.FireWall =>
          aims.filter(a => !b.burning(b.cellOf(a)) && clearCross(b.cellOf(a)))
            .map(a => pick(Some(a), b.cellOf(a), cross(b.cellOf(a)), t(BotParams.fireWallTicks)))
        case Skill.Poisoning =>
          aims.filter(b.canPoison).map { a =>
            val hp = math.min(b.poisonDamage, b.hp(a)).toLong * t(BotParams.poisonWorthPct) / Percent.Whole
            scored(Some(a), b.cellOf(a), valued(b.worth(a), share(hp, b.maxHp(a))))
          }
        // 寒冰掌为的是减速（#1773 只减玩家）：只打人（#1775）；没在减速的另算减速的分
        case Skill.FrostPalm =>
          aims.filter(b.isPerson).map { a =>
            val slow = if b.isSlowed(a) then 0L else gain(s, a, 1, b) * t(BotParams.slowWorthPct) / Percent.Whole
            single(a, slow)
          }
        // 噬血：吸回自己的血按自己人价值另算
        case Skill.BloodBite =>
          val drink = valued(t(BotParams.worthAlly).toLong, share(b.bloodHeal.toLong * t(BotParams.healWorthPct) / Percent.Whole, b.myMaxHp))
          aims.map(a => single(a, drink))
        case _ => aims.map(single(_))
    }

  /**
   * 效果占对方血上限的多少（#1852，用户 12-09 17:51 定）：伤害、回血、挡掉的血都除以那个对象的血上限，
   * 打血厚的人 700 血不到 1%，给 800 血的战士回 90 血是 11%。单位是百万分之一，血再厚也不会把小伤害约成 0。
   */
  private def share(hp: Long, maxHp: Int): Long = hp * Percent.Whole * Percent.Whole * Percent.Whole / math.max(1, maxHp)

  /** 分 = 价值 × 占血上限的多少：价值 100 的对象，效果占它血上限的 1% 算 10000 分 */
  private def valued(worth: Long, part: Long): Long = worth * part / Percent.Whole

  /** 价值 worth、血上限 maxHp 的对象掉（或回）hp 血值多少分，和各招同一把尺子（走位算自己预计挨的打，#1853） */
  def stake(worth: Long, hp: Long, maxHp: Int): Long = valued(worth, share(hp, maxHp))

  /** 打 v hits 下的分：伤害不超过它剩下的血，预计打得死再加 killBonusPct%，占它血上限的百分点 × 价值 */
  private def gain[A](s: Skill, v: A, hits: Int, b: Board[A])(using t: BotTactics): Long =
    val dmg = b.damage(s, v).toLong * hits
    val hp  = b.hp(v).toLong
    val eff = if dmg >= hp then hp * (Percent.Whole + t(BotParams.killBonusPct)) / Percent.Whole else dmg
    valued(b.worth(v), share(eff, b.maxHp(v)))

  /** 打一片的招（落点范围里有 Board.spared 就不放的那些）：不分无差别乱放时（挂机打不动时站着放的那一下）要跳过 */
  def splash(s: Skill): Boolean = s match
    case Skill.ThunderStorm | Skill.IceStorm | Skill.FireBang | Skill.MeteorRain | Skill.FireWall => true
    case _                                                                                    => false

  /**
   * 没锁定的敌人出招打分时的价值（#1860，用户 12-09 定「法术优先打正在打的那个」）：按 100 ÷（100 + focusEdgePct）折算，
   * 锁定的目标和自己人不变，所以治愈、加防和打锁定目标的比法不变（人机 BotBoard、挂机 PilotBoard 共用）
   */
  def unfocused(worth: Int)(using t: BotTactics): Int =
    (worth.toLong * Percent.Whole / (Percent.Whole + t(BotParams.focusEdgePct))).toInt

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
