package mir.rules

import mir.core.Cell
import mir.data.{SkillDef, Span}
import mir.model.{PoisonKind, Skill}
import mir.tuning.{BotParams, BotPlay, Percent, Versus}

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
  /** 抽签用的随机数（挑招锐度，#1851） */
  def rng: Rng

/** 一招放在哪：放 skill，对 target（空 = 对自己脚下），落点 cell；score 是这一下的分 */
final case class Pick[A](skill: Skill, target: Option[A], cell: Cell, score: Long)

/**
 * 攻击招打分（#1851，用户 12-09 定，人机和玩家智能挂机共用）：攻击招池里此刻放得出的每一招 × 每个落点算一个分，
 *   分 = 波及的每个对象「价值 × 对它的效果 ÷ 100」之和 − 蓝耗 × manaWorthPct ÷ 100；
 * 效果是预计伤害（不超过它剩下的血；预计打得死的再加 killBonusPct%），寒冰掌打没在减速的人另加 slowWorthPct%、下毒按毒的总伤害、噬血另加吸回的血、
 * 火墙按 fireWallTicks 跳、流星火雨按砸几下。放不出来的招（冷却、没蓝、没符、不在距离内）不参与。
 * 再按这一列的锐度挑（像大模型的温度，用户 12-09 16:14）：只在分数不低于最高分 castShortlistPct% 的里面按分的 k 次方占比抽，
 * castSharpness 写「最高」= 固定选最高分。各招打谁、打多大一片见 options。
 */
object CastScore:

  /** 攻击招池里分最高（或抽中）的那一下；一个能放的都没有为空 */
  def best[A](plays: Seq[BotPlay], b: Board[A])(using t: BotTactics): Option[Pick[A]] = decide(plays, b).picked

  /** 挑了一次：options 是参与的全部（分大于 0 的）落点，picked 是挑中的（调试日志列出各招最高分和挑中的，#1851） */
  final case class Decision[A](options: Seq[Pick[A]], picked: Option[Pick[A]]):
    /** 每招分最高的那个落点，分高的在前 */
    def perSkill: Seq[Pick[A]] = options.groupBy(_.skill).values.map(_.maxBy(_.score)).toSeq.sortBy(-_.score)

  def decide[A](plays: Seq[BotPlay], b: Board[A])(using t: BotTactics): Decision[A] =
    val opts = plays.flatMap(options(_, b)).filter(_.score > 0)
    Decision(opts, choose(opts, b.rng))

  /** 按锐度挑（入围门槛外的永远抽不到） */
  private def choose[A](opts: Seq[Pick[A]], rng: Rng)(using t: BotTactics): Option[Pick[A]] =
    opts.maxByOption(_.score).flatMap { top =>
      t(BotParams.castSharpness) match
        case None => Some(top)
        case Some(k) =>
          val shortlist = opts.filter(_.score * Percent.Whole >= top.score * t(BotParams.castShortlistPct))
          val weights   = shortlist.map(o => math.pow(o.score.toDouble / top.score, k))
          val roll      = rng.random(Int.MaxValue).toDouble / Int.MaxValue * weights.sum
          val upTo      = weights.scanLeft(0d)(_ + _).tail
          shortlist.zip(upTo).find(_._2 > roll).map(_._1).orElse(shortlist.lastOption)
    }

  /** 一招此刻所有的落点和分 */
  def options[A](play: BotPlay, b: Board[A])(using t: BotTactics): Seq[Pick[A]] =
    play.move.spell.filter(b.ready).fold(Seq.empty[Pick[A]]) { s =>
      def dist(a: A): Int = b.cellOf(a).chebyshev(b.me)
      def counted(a: A)   = play.admits(b.isPerson(a))
      val aims = b.aims.filter(a => counted(a) && dist(a) <= SpellRules.CastRange).toVector
      lazy val hurt = b.foes.filter(counted).toVector
      def around(c: Cell, r: Int) = hurt.filter(f => b.cellOf(f).chebyshev(c) <= r)
      def cross(c: Cell)          = hurt.filter(f => manhattan(b.cellOf(f), c) <= 1)
      def pick(tg: Option[A], at: Cell, victims: Vector[A], hits: Int, extra: Long = 0): Pick[A] =
        Pick(s, tg, at, victims.map(gain(s, _, hits, b)).sum + extra - b.mana(s).toLong * t(BotParams.manaWorthPct) / Percent.Whole)
      def single(a: A, extra: Long = 0) = pick(Some(a), b.cellOf(a), Vector(a), 1, extra)
      s match
        case Skill.ThunderStorm => Seq(pick(None, b.me, around(b.me, SpellRules.ThunderStormRadius), 1))
        case Skill.IceStorm | Skill.FireBang => aims.map(a => pick(Some(a), b.cellOf(a), around(b.cellOf(a), SpellRules.BlastRadius), 1))
        case Skill.MeteorRain => aims.map(a => pick(Some(a), b.cellOf(a), around(b.cellOf(a), SpellRules.MeteorRadius), SpellRules.meteorHitsMs.size))
        case Skill.FireWall =>
          aims.filter(a => dist(a) <= t(BotParams.fireWallNear) && !b.burning(b.cellOf(a)))
            .map(a => pick(Some(a), b.cellOf(a), cross(b.cellOf(a)), t(BotParams.fireWallTicks)))
        case Skill.Poisoning =>
          aims.filter(b.canPoison).map { a =>
            val eff = math.min(b.poisonDamage, b.hp(a)).toLong * t(BotParams.poisonWorthPct) / Percent.Whole
            Pick(s, Some(a), b.cellOf(a), b.worth(a) * eff / Percent.Whole - b.mana(s).toLong * t(BotParams.manaWorthPct) / Percent.Whole)
          }
        // 寒冰掌为的是减速（#1773 只减玩家）：只打人（#1775）；没在减速的另算减速的分
        case Skill.FrostPalm =>
          aims.filter(b.isPerson).map { a =>
            val slow = if b.isSlowed(a) then 0L else gain(s, a, 1, b) * t(BotParams.slowWorthPct) / Percent.Whole
            single(a, slow)
          }
        case Skill.BloodBite => aims.map(a => single(a, b.bloodHeal.toLong * t(BotParams.healWorthPct) / Percent.Whole))
        case _               => aims.map(single(_))
    }

  /** 打 v hits 下的效果 × 价值：伤害不超过它剩下的血，预计打得死再加 killBonusPct% */
  private def gain[A](s: Skill, v: A, hits: Int, b: Board[A])(using t: BotTactics): Long =
    val dmg = b.damage(s, v).toLong * hits
    val hp  = b.hp(v).toLong
    val eff = if dmg >= hp then hp * (Percent.Whole + t(BotParams.killBonusPct)) / Percent.Whole else dmg
    b.worth(v) * eff / Percent.Whole

  private def manhattan(a: Cell, c: Cell): Int = math.abs(a.x - c.x) + math.abs(a.y - c.y)

  /** 取随机数的最小、最大两头的平均（公式对随机数单调，技能说明同法求上下限，#1165） */
  private def mean(f: Rng ?=> Int): Int =
    val ends = Seq(Rng.lowest, Rng.highest).map(r => f(using r))
    ends.sum / ends.size

  /** 法师、道士攻击魔法一下的预计威力（扣魔防前；人物属性 mc、sc、luck，技能 level 级） */
  def power(s: Skill, d: SkillDef, level: Int, mc: Span, sc: Span, luck: Int): Int = s match
    case Skill.SoulFireBall => mean(SpellRules.scDamage(d, level, sc, luck))
    case Skill.BloodBite    => mean(SpellRules.bloodBiteDamage(d, level, sc, luck))
    case _                  => mean(SpellRules.mcDamage(d, level, mc, luck))

  /** 打一个 vs 类、魔防 mac 的对象一下的预计伤害：威力乘技能伤害比例（spell-vs.tsv），再扣平均魔防（不低于 0） */
  def hit(d: SkillDef, power: Int, vs: Versus, mac: Span): Int =
    mean(Rules.afterMagicArmor(SpellRules.versus(d, vs, power), mac))

  /** 噬血打出 power 威力时吸回的血 */
  def drain(power: Int): Int = SpellRules.bloodBiteHeal(power)

  /** 下一次绿毒的预计总伤害（每跳掉的血 × 跳数） */
  def poisonTotal(d: SkillDef, level: Int, sc: Span): Int =
    mean {
      val dose = SpellRules.poisonDose(d, level, sc, PoisonKind.Green)
      (dose.power * (dose.secs * 1000L) / math.max(1, SpellRules.PoisonTickMs)).toInt
    }
