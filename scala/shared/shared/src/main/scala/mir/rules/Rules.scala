package mir.rules

import mir.data.{ItemEffects, Span}
import mir.model.Job
import mir.tuning.{CombatParams, Percent, SkillParams, Tuning}
import zio.json.*
import mir.model.Skill

/**
 * 数值规则：全部照 1.76 服务端（ref/Mir176 OpenMir2）的公式，出处写在每个函数上。
 * 只做计算，不改任何状态；随机数从 Rng 取（服务端给真随机，测试给固定序列）。
 * 取整方式沿用早期单机版（JS 的 Math.round / Math.floor），改了会让属性差 1 点。
 */

/** 随机数来源：Random(n) 取 0..n-1，n ≤ 0 时为 0（原版 Delphi 的 Random）。 */
trait Rng:
  def random(n: Int): Int

object Rng:
  /** 用 java.util.Random 的算法（JVM 和 Scala.js 结果一致），给种子可复现。 */
  def seeded(seed: Long): Rng = fromScala(new scala.util.Random(seed))

  def fromScala(r: scala.util.Random): Rng = n => if n > 0 then r.nextInt(n) else 0

  /** 用 rng 把列表随机打乱（Fisher–Yates，每种排列等可能）。 */
  def shuffle[A](xs: List[A])(using rng: Rng): List[A] =
    val a = xs.toArray[Any]
    (a.length - 1 until 0 by -1).foreach { i =>
      val j = rng.random(i + 1)
      val t = a(i); a(i) = a(j); a(j) = t
    }
    a.toList.asInstanceOf[List[A]]

  /** 每次都取最小值 0：配合单调的公式求下限（技能说明用）。 */
  val lowest: Rng = _ => 0

  /** 每次都取最大值 n-1：配合单调的公式求上限（技能说明用）。 */
  val highest: Rng = n => math.max(0, n - 1)

  /** 测试用：按顺序吐出给定的值（对 n 取模），用完从头再来。 */
  def sequence(values: Int*): Rng =
    require(values.nonEmpty)
    var i = 0
    n =>
      val v = values(i % values.size)
      i += 1
      if n > 0 then Math.floorMod(v, n) else 0

/** 等级带来的基础属性（PlayObject.RecalcLevelAbilitys，配置取默认值）。 */
final case class LevelAbility(
    maxHp: Int,
    maxMp: Int,
    dc: Span,
    mc: Span,
    sc: Span,
    ac: Span,
    mac: Span
)

/** 人物最终属性。不设负重上限（用户 11-23 定：包裹、穿戴、腕力都不限）。 */
final case class Stats(
    maxHp: Int,
    maxMp: Int,
    ac: Span,
    mac: Span,
    dc: Span,
    mc: Span,
    sc: Span,
    hit: Int,
    agility: Int,
    /** 两次普通攻击的最短间隔（毫秒） */
    hitInterval: Int,
    /** 攻速让技能冷却和施法间隔缩短的百分比：攻速档 × skills.tsv skillCutStepPct，封顶 skillCutMaxPct，三职业一样（#1668、#1809；封底在 SpellRules） */
    skillCutPct: Int,
    luck: Int,
    magicAvoid: Int,
    poisonAvoid: Int,
    hpRegen: Int,
    mpRegen: Int
):
  /** 放完一个魔法到能放下一个（毫秒，#1668） */
  def spellInterval: Int = SpellRules.spellInterval(skillCutPct)

object Stats:
  given JsonCodec[Stats] = DeriveJsonCodec.gen

/** 影响属性的被动技能等级（没学为 None）：基本剑术、精神力战法、攻杀剑术。 */
final case class PassiveSkills(oneSword: Option[Int] = None, spiritSword: Option[Int] = None, powerHit: Option[Int] = None)

object Rules:
  /** JS 的 Math.round：四舍五入，.5 向正无穷。 */
  private def round(x: Double): Int = math.floor(x + 0.5).toInt
  /** 战斗参数表 combat.tsv（#1574）：每次现查，换表马上生效 */
  private def c = Tuning.current.combat

  /** 在区间里取一个值：lo + Random(|hi - lo| + 1)。 */
  def roll(r: Span)(using rng: Rng): Int = r.lo + rng.random(math.abs(r.hi - r.lo) + 1)

  /**
   * 各职业 lv 级的血蓝攻防（原版 1.76 的成长公式；曲线的数在 level-vitals.tsv、level-stats.tsv，#1576，每次现查）。
   */
  def levelAbility(job: Job, lv: Int): LevelAbility =
    val t = Tuning.current
    import mir.tuning.LevelVitals.Kind
    import mir.tuning.LevelStats.{Bound, Stat}
    def span(st: Stat): Span = Span(t.levelStats.at(job, st, Bound.Lo, lv), t.levelStats.at(job, st, Bound.Hi, lv))
    LevelAbility(
      maxHp = t.levelVitals(job, Kind.Hp).at(lv),
      maxMp = t.levelVitals(job, Kind.Mp).at(lv),
      dc = span(Stat.Dc),
      mc = span(Stat.Mc),
      sc = span(Stat.Sc),
      ac = span(Stat.Ac),
      mac = span(Stat.Mac)
    )

  private def addCapped(a: Span, b: Span): Span = Span(math.min(255, a.lo + b.lo), math.min(255, a.hi + b.hi))

  /**
   * 汇总：等级属性 + 装备 + 被动技能，最后乘职业加成（职业加成表 jobs.tsv 的攻击防御魔防百分比，Rates.jobBonus）。
   * 准确、各职业敏捷的底数在 combat.tsv（原版准确 5、敏捷 15、道士 +3，PlayObject.RecalcHitSpeed）。
   * 攻速：装备攻速合计 x，x>0 取 x/2，否则 (x-1)/2（向零取整），上限 15；
   * 攻击间隔 = 职业的普攻基础间隔（jobs.tsv，空着 900）- 攻速×60，至少 300；技能冷却每档 −5%（skills.tsv，#1809）。
   */
  def computeStats(job: Job, level: Int, equips: Iterable[ItemEffects], passive: PassiveSkills): Stats =
    computeStats(job, level, equips, passive, Rates.jobBonus(job))

  /**
   * 同上再加自带的属性（人机按档配的，bot-stats.tsv，#1663）：血量、魔法值上限直接加；其余和多穿一件装备一样跟装备一起汇总
   * （同样受装备加成的封顶、乘职业加成、攻速并进装备攻速合计）。
   */
  def computeStats(job: Job, level: Int, equips: Iterable[ItemEffects], passive: PassiveSkills, innate: mir.data.Innate): Stats =
    val s = computeStats(job, level, equips ++ List(innate.gear), passive)
    s.copy(maxHp = s.maxHp + innate.hp, maxMp = s.maxMp + innate.mp)

  /** 同上，按给定的职业加成算（RulesGoldenSpec 和冻结的对照值比时用当时的倍率） */
  def computeStats(job: Job, level: Int, equips: Iterable[ItemEffects], passive: PassiveSkills, bonus: mir.tuning.JobBonus): Stats =
    val base = levelAbility(job, level)
    val start = Stats(
      maxHp = base.maxHp, maxMp = base.maxMp, ac = base.ac, mac = base.mac, dc = base.dc, mc = base.mc, sc = base.sc,
      hit = c(CombatParams.baseHit), agility = baseAgility(job), hitInterval = HitIntervalBaseMs, skillCutPct = 0, luck = 0, magicAvoid = 0,
      poisonAvoid = 0, hpRegen = 0, mpRegen = 0
    )
    val worn = equips.foldLeft(start) { (s, e) =>
      s.copy(
        ac = addCapped(s.ac, e.ac), mac = addCapped(s.mac, e.mac), dc = addCapped(s.dc, e.dc),
        mc = addCapped(s.mc, e.mc), sc = addCapped(s.sc, e.sc),
        hit = s.hit + e.hit, agility = s.agility + e.agility, luck = s.luck + e.luck - e.curse,
        magicAvoid = s.magicAvoid + e.magicAvoid, poisonAvoid = s.poisonAvoid + e.poisonAvoid,
        hpRegen = s.hpRegen + e.hpRegen, mpRegen = s.mpRegen + e.mpRegen
      )
    }
    val passiveHit =
      passive.oneSword.fold(0)(SwordRules.oneSwordHit) +
        passive.spiritSword.fold(0)(SwordRules.spiritSwordHit) +
        passive.powerHit.fold(0)(SwordRules.powerHitHit)
    val speed = hitSpeedLevel(equips.iterator.map(_.attackSpeed).sum)
    worn.copy(
      dc = bonus.body(worn.dc), ac = bonus.body(worn.ac), mac = bonus.body(worn.mac),
      hit = worn.hit + passiveHit, hitInterval = intervalOf(speed, baseHitInterval(bonus)), skillCutPct = SpellRules.skillCutPct(speed)
    )

  /** 各职业敏捷的底数（combat.tsv） */
  private def baseAgility(job: Job): Int = c(job match
    case Job.Warrior => CombatParams.warriorAgility
    case Job.Wizard  => CombatParams.wizardAgility
    case Job.Taoist  => CombatParams.taoistAgility)

  /** 没有攻速加成时两次普通攻击的间隔（毫秒）、每档攻速缩短的毫秒数、间隔下限、攻速档上限（combat.tsv）。 */
  def HitIntervalBaseMs: Int = c(CombatParams.hitIntervalBaseMs)
  def HitIntervalStepMs: Int = c(CombatParams.hitIntervalStepMs)
  def HitIntervalMinMs: Int  = c(CombatParams.hitIntervalMinMs)
  def HitSpeedMaxLevel: Int  = c(CombatParams.hitSpeedMaxLevel)
  /** 全身装备攻速合计每这么多点算一档（combat.tsv hitSpeedDiv；说明用） */
  def HitSpeedDiv: Int       = c(CombatParams.hitSpeedDiv)
  /** 幸运触发机会「N 次里 1 次」里 N 的底数（combat.tsv luckOddsBase；说明用） */
  def LuckOddsBase: Int      = c(CombatParams.luckOddsBase)

  /**
   * 全身装备攻速合计 → 攻速档：合计 ÷ 2 向下取整（原版 PlayObject.RecalcHitSpeed 写成 x>0 取 x/2、否则 (x-1)/2，结果相同；2 在 combat.tsv hitSpeedDiv），上限 15。
   * 只算装备：本服战士的普攻提速 #1809 起是基础间隔本身短（jobs.tsv「普攻间隔」），不算档。
   */
  def hitSpeedLevel(speedSum: Int): Int = math.min(HitSpeedMaxLevel, Math.floorDiv(speedSum, c(CombatParams.hitSpeedDiv)))

  /** 这个职业不穿攻速装时的普攻间隔：jobs.tsv「普攻间隔」，空着照 combat.tsv hitIntervalBaseMs */
  def baseHitInterval(job: Job): Int = baseHitInterval(Rates.jobBonus(job))
  private def baseHitInterval(bonus: mir.tuning.JobBonus): Int = bonus.hitIntervalMs.getOrElse(HitIntervalBaseMs)

  /** 全身装备攻速合计 + 职业 → 两次普通攻击的最短间隔（毫秒）。 */
  def hitInterval(speedSum: Int, job: Job): Int = intervalOf(hitSpeedLevel(speedSum), baseHitInterval(job))

  private def intervalOf(level: Int, baseMs: Int): Int = math.max(HitIntervalMinMs, baseMs - level * HitIntervalStepMs)

  /**
   * 幸运/诅咒触发的机会是「N 次里 1 次」，N = 10 - min(9, |幸运|)（10 在 combat.tsv luckOddsBase）；幸运为 0 时不触发（None）。
   * 幸运触发：这一刀直接打出攻击上限；诅咒（幸运为负）触发：只打出攻击下限。
   */
  def luckOdds(luck: Int): Option[Int] =
    val base = c(CombatParams.luckOddsBase)
    Option.when(luck != 0)(base - math.min(base - 1, math.abs(luck)))

  /**
   * 带幸运的威力（BaseObject.GetAttackPower）：base + Random(spread + 1)，再按幸运/诅咒改成最大值 base + spread / 最小值 base。
   * 普通攻击、法师攻击魔法、灵魂火符、治愈术、幽灵盾/神圣战甲术的持续时间、无极真气加的道术（#1797）都走它（原版 Magic.pas 同样调 GetAttackPower，#1320）。
   */
  def luckyPower(base: Int, spread: Int, luck: Int)(using rng: Rng): Int =
    val s     = math.max(0, spread)
    val power = base + rng.random(s + 1)
    luckOdds(luck).filter(n => rng.random(n) == 0) match
      case Some(_) => if luck > 0 then base + s else base
      case None    => power

  /** 普通攻击的威力：攻击区间里随机，幸运/诅咒触发时打出上限/下限。 */
  def meleePower(dc: Span, luck: Int)(using Rng): Int = luckyPower(dc.lo, dc.hi - dc.lo, luck)

  /** 命中判定：攻方准确 < Random(守方敏捷) 时打空（BaseObject._Attack）。 */
  def hits(attackerHit: Int, defenderAgility: Int)(using rng: Rng): Boolean =
    !(attackerHit < rng.random(defenderAgility))

  /**
   * 魔法躲避（#1608，用户 12-03 定做、定公式）：被魔法打中前判一次，躲开就这一下整下不吃。
   * 被打中的概率 = (magicAvoidKeepPct%)^点数（12-07 #1726 起 95%：0 点 100%、1 点 95%、5 点约 77%、10 点约 60%）：
   * 每点各掷一次，全部没躲开才挨打。原版 Random(10) >= 点数（每点 10%、10 点全躲），用户改成按点数连乘、永不全躲。
   * 原版人人自带 1 点，本服不加（怪没有这项属性，只有装备给的）。
   */
  def evadesMagic(points: Int)(using Rng): Boolean = avoids(points, MagicAvoidKeepPct)

  /** 每点魔法躲避把被打中的概率乘上百分之几 */
  def MagicAvoidKeepPct: Int = c(CombatParams.magicAvoidKeepPct)

  /** 被魔法打中的概率（给说明用）：(magicAvoidKeepPct%)^点数 */
  def magicHitChance(points: Int): Double = keptChance(points, MagicAvoidKeepPct)

  /**
   * 毒物躲避（#1688，用户 12-06 定：算法同魔法躲避，中毒和麻痹都判）：被上毒（绿毒、红毒）或麻痹前判一次，
   * 躲开就这次的毒/麻痹不上（同一下的伤害照吃）。被上的概率 = (poisonAvoidKeepPct%)^点数。
   * 原版施毒术、怪吐毒是 Random(毒物躲避 + 7) <= 6 才中（Magic.pas、ObjMon3.pas，中的概率 7/(点数+7)），用户改成和魔法躲避同一公式。
   * 只有装备给的点数（怪和宝宝没有）。
   */
  def evadesPoison(points: Int)(using Rng): Boolean = avoids(points, PoisonAvoidKeepPct)

  /** 每点毒物躲避把中毒/麻痹的概率乘上百分之几 */
  def PoisonAvoidKeepPct: Int = c(CombatParams.poisonAvoidKeepPct)

  /** 中毒/麻痹的概率（给说明用）：(poisonAvoidKeepPct%)^点数 */
  def poisonHitChance(points: Int): Double = keptChance(points, PoisonAvoidKeepPct)

  /** 每点各掷一次（keepPct% 没躲开），全部没躲开才算中；点数 ≤ 0 不掷 */
  private def avoids(points: Int, keepPct: Int)(using rng: Rng): Boolean =
    !(0 until math.max(0, points)).forall(_ => rng.random(Percent.Whole) < keepPct)

  private def keptChance(points: Int, keepPct: Int): Double =
    math.pow(keepPct.toDouble / Percent.Whole, math.max(0, points).toDouble)

  /** 物理伤害被防御抵消后的值（BaseObject.GetHitStruckDamage）。 */
  def afterArmor(power: Int, ac: Span)(using Rng): Int = math.max(0, power - roll(ac))

  /** 魔法伤害被魔防抵消后的值（GetMagStruckDamage）。 */
  def afterMagicArmor(power: Int, mac: Span)(using Rng): Int = math.max(0, power - roll(mac))

  /**
   * 命中概率（给属性面板用的说明值）：攻方准确 h，守方敏捷 a，
   * 打空当且仅当 h < Random(a)，Random(a) 均匀取 0..a-1，所以命中率 = min(1, (h+1)/a)。
   */
  def hitChance(h: Int, a: Int): Double = if a <= 0 then 1.0 else math.min(1.0, (h + 1).toDouble / a)

  /** 技能威力（MagicManager.GetPower）：按技能等级放大的基础威力（基础 ÷ 技能共几级 × (等级+1)）+ 默认威力随机部分。 */
  def skillPower(base: Int, level: Int, defPower: Span)(using rng: Rng): Int =
    round(base / (Skill.MaxLevel + 1).toDouble * (level + 1)) + defPower.lo + rng.random(defPower.hi - defPower.lo)

  /** MagicManager.GetPower13：n ÷ 3 固定（3 在 skills.tsv power13FixedDiv），其余按技能等级放大 */
  def skillPower13(n: Int, level: Int, defPower: Span)(using rng: Rng): Int =
    val d10 = n / Tuning.current.skills(SkillParams.power13FixedDiv).toDouble
    val d18 = n - d10
    round(d18 / (Skill.MaxLevel + 1) * (level + 1) + d10 + (defPower.lo + rng.random(defPower.hi - defPower.lo)))

  /** MagicManager.MPow */
  def magicBase(power: Span)(using rng: Rng): Int = power.lo + rng.random(power.hi - power.lo)

  /** GetRPow：区间里随机一个值 */
  def rpow(r: Span)(using rng: Rng): Int = if r.hi > r.lo then rng.random(r.hi - r.lo + 1) + r.lo else r.lo

  /** GetAttackPower(base, spread)：base + Random(spread + 1) */
  def attackPower(base: Int, spread: Int)(using rng: Rng): Int = base + rng.random(math.max(0, spread) + 1)

/**
 * 自然回复：每隔 intervalMs 回一次血和蓝。中绿毒期间不回，毒消失后从头计时（原版绿毒每掉一次血就把回血计时清零，
 * ObjBase.pas 2729–2736，#1214）。
 * 间隔和「上限/75」的 75 在数值表 combat.tsv（#1574）。
 * - 玩家：每 IntervalMs 回 max(1, 上限/75) + 装备的体力/魔法恢复（原版 1.76 是每 6 秒回 上限/75+1、
 *   蓝每 16 秒回 上限/18+1，这里沿用早期单机版加快后的规则）。
 * - 怪物和战斗中的宝宝：照原版每 MonsterIntervalMs 回 上限/75+1（ObjBase.pas 2276–2320），没有蓝。
 * - 本服改动（#1376）：野怪挨打后 StruckSlowMs 毫秒内，到点的那一跳只回 StruckHpPct%（向下取整），
 *   之后恢复正常；绿毒自己掉的血不算挨打。宝宝不受影响。
 * - 本服改动（#1399）：宝宝（有主人的怪）PetCalmMs 毫秒内既没挨打（绿毒掉血不算）也没出手，算脱离战斗，
 *   每 PetCalmIntervalMs 回 血上限的 PetCalmHpPct%（向下取整，至少 1）；战斗中照上面怪物的原版节奏回。
 * 这两条的数在数值表 combat.tsv（struckRegen*、petCalm*，#1584 从 rates.tsv 搬过去，数和谁哪天定的写在表里，#1478 迁入）。
 */
object Recovery:
  /** 一次自然回复：隔多久、回多少血和蓝 */
  final case class Tick(intervalMs: Int, hp: Int, mp: Int)

  private def c = Tuning.current.combat
  /** 回复的间隔、每次回上限的几分之一（combat.tsv） */
  def IntervalMs: Int        = c(CombatParams.playerRegenMs)
  def MonsterIntervalMs: Int = c(CombatParams.monsterRegenMs)
  private def share(max: Int): Int = max / c(CombatParams.regenDiv)
  def hpPerTick(s: Stats): Int = math.max(1, share(s.maxHp)) + s.hpRegen
  def mpPerTick(s: Stats): Int = math.max(1, share(s.maxMp)) + s.mpRegen
  def player(s: Stats): Tick   = Tick(IntervalMs, hpPerTick(s), mpPerTick(s))

  def StruckSlowMs: Int = c(CombatParams.struckRegenMs)
  def StruckHpPct: Int  = c(CombatParams.struckRegenPct)

  /** sinceStruck：野怪离上次挨打过了多少毫秒（没挨打过、宝宝为 None） */
  def monster(maxHp: Int, sinceStruck: Option[Long]): Tick =
    val full = share(maxHp) + 1
    val hp   = if sinceStruck.exists(_ < StruckSlowMs) then full * StruckHpPct / Percent.Whole else full
    Tick(MonsterIntervalMs, hp, 0)

  def PetCalmMs: Int         = c(CombatParams.petCalmMs)
  def PetCalmIntervalMs: Int = c(CombatParams.petCalmRegenMs)
  def PetCalmHpPct: Int      = c(CombatParams.petCalmRegenPct)

  /** sinceCombat：宝宝离上次挨打或出手过了多少毫秒（取近的那个） */
  def pet(maxHp: Int, sinceCombat: Long): Tick =
    if sinceCombat >= PetCalmMs then Tick(PetCalmIntervalMs, math.max(1, maxHp * PetCalmHpPct / Percent.Whole), 0)
    else Tick(MonsterIntervalMs, share(maxHp) + 1, 0)

/**
 * 精确概率：把一个用 Rng 的计算的每一种随机取值都走一遍，得出每种结果的概率（技能说明用，#1165）。
 * 只用于分支不多的公式；走的路数超过 limit 时返回 None（不给近似值）。
 */
object Odds:
  def of[A](limit: Int = 200_000)(f: Rng => A): Option[Map[A, Double]] =
    val out   = scala.collection.mutable.HashMap.empty[A, Double]
    var path  = Vector.empty[Int] // 这一路每次取的值
    var sizes = Vector.empty[Int] // 这一路每次的 n
    var runs  = 0
    var more  = true
    while more && runs < limit do
      var i     = 0
      val taken = Vector.newBuilder[Int]
      val ns    = Vector.newBuilder[Int]
      val rng: Rng = n =>
        val k = math.max(1, n)
        val v = if i < path.size then path(i) else 0
        i += 1
        taken += v
        ns += k
        if n > 0 then v else 0
      val a = f(rng)
      path = taken.result()
      sizes = ns.result()
      out(a) = out.getOrElse(a, 0.0) + sizes.foldLeft(1.0)((p, n) => p / n)
      runs += 1
      // 下一路：从最后一次往前找还能加 1 的
      val j = path.indices.lastIndexWhere(k => path(k) + 1 < sizes(k))
      if j < 0 then more = false else path = path.take(j) :+ (path(j) + 1)
    Option.when(!more)(out.toMap)

  /** 条件成立的概率。 */
  def chance(limit: Int = 200_000)(f: Rng => Boolean): Option[Double] = of(limit)(f).map(_.getOrElse(true, 0.0))
