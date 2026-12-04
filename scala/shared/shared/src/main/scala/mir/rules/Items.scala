package mir.rules

import mir.core.ItemUid
import mir.data.{ItemDef, ItemKind, Requirement, dressSex}
import mir.model.*

/**
 * 物品：穿戴检查、喝药、持久、按次叠、买卖。一件东西加什么属性见 mir.data.ItemEffects（#1655 起物品表一列一个属性）。
 */

/** 穿戴检查（服务端穿戴用；高级物品提醒不看它，#1215）。 */
object Wear:
  /** 按要求取人物当前的值：等级或对应属性的上限。 */
  def current(r: Requirement, level: Int, stats: Stats): Int = r match
    case Requirement.Level(_) => level
    case Requirement.Dc(_)    => stats.dc.hi
    case Requirement.Mc(_)    => stats.mc.hi
    case Requirement.Sc(_)    => stats.sc.hi

  /** 这个人穿不上它的原因（等级/属性不够、性别不符；不看负重 #1169），穿得上为空。 */
  def refusal(d: ItemDef, level: Int, stats: Stats, sex: Sex): Option[String] =
    val r    = d.requirement
    val have = current(r, level, stats)
    if have < r.value then Some(s"需要${r.label} ${r.value}（你现在 $have）")
    else if dressSex(d).exists(_ != sex) then Some("性别不符")
    else None

/** 喝药：普通药分 Ticks 跳、每隔 TickMs 毫秒回一跳，每跳回 总量/Ticks（向上取整）；太阳水类（instant）一次回完。两个数在 combat.tsv（#1574）。 */
object PotionRules:
  def Ticks: Int  = mir.tuning.Tuning.current.combat(mir.tuning.CombatParams.potionTicks)
  def TickMs: Int = mir.tuning.Tuning.current.combat(mir.tuning.CombatParams.potionTickMs)
  def perTick(total: Int): Int = math.ceil(total / Ticks.toDouble).toInt

/**
 * 持久：存的是千分之一点（界面显示 存值/PerPoint 向上取整）。
 * 武器每次砍到目标有 1/WeaponWearOdds（数值表 combat.tsv 的 weaponWearOdds，#1535）的机会掉 WeaponWearPerHit；其他装备不掉持久。持久为 0 的装备不加任何属性。
 * 物品表里护身符、药粉的持久是一份的次数×PerUse（身上的按次叠，数量就是次数，见 Charges）。
 */
object Durability:
  val PerPoint         = 1000
  def WeaponWearOdds: Int = mir.tuning.Tuning.current.combat(mir.tuning.CombatParams.weaponWearOdds)
  /** 磨一次掉多少（千分之一点；combat.tsv 的 weaponWearPerHitMilli，#1582） */
  def WeaponWearPerHit: Int = mir.tuning.Tuning.current.combat(mir.tuning.CombatParams.weaponWearPerHitMilli)
  val PerUse           = 100

  /**
   * 这一刀武器磨不磨。原版每刀磨 max(0, Random(5)+2−强度) 点（强度 0 时平均 4；5、2 在 combat.tsv wearRoll*），本服磨损比原版轻得多（每刀 1/WeaponWearOdds 的机会磨一次、一次 WeaponWearPerHit 千分之一点，
   * 现为 1/3 机会掉 0.001 点），强度（#1191 极品武器）按同样的比例减：磨损机会 = 1/WeaponWearOdds × 原版这一刀的磨损点数 ÷ 原版平均点数。
   */
  def weaponWears(strength: Int)(using rng: Rng): Boolean =
    rng.random(WeaponWearOdds * origMeanWear) < origWear(rng.random(wearRollSize), strength)

  /** 上面那个机会的精确值（说明用）。 */
  def weaponWearChance(strength: Int): Double =
    (0 until wearRollSize).map(origWear(_, strength)).sum / wearRollSize.toDouble / (WeaponWearOdds * origMeanWear)

  private def wearRollSize: Int = mir.tuning.Tuning.current.combat(mir.tuning.CombatParams.wearRollSize)
  /** 原版这一刀磨几点：随机数 r 取到 0～wearRollSize−1 时 max(0, r + 底数 − 强度) */
  private def origWear(r: Int, strength: Int): Int =
    math.max(0, r + mir.tuning.Tuning.current.combat(mir.tuning.CombatParams.wearRollBase) - strength)
  /** 原版强度 0 时平均每刀磨几点（表解码时保证是整数） */
  private def origMeanWear: Int = (0 until wearRollSize).map(origWear(_, 0)).sum / wearRollSize

  def shown(raw: Int): Int    = math.ceil(raw / PerPoint.toDouble).toInt
  def usesLeft(raw: Int): Int = math.ceil(raw / PerUse.toDouble).toInt

/**
 * 护身符、药粉按「次」叠（用户 #1213：叠成一格、只显示还能用几次）：一格的数量（ItemInstance.count）就是剩余次数，
 * 用一次数量减 1、减到 0 就没了，和药一样走同一套叠放、拆分、数量框。原版一份符/毒的剩余次数记在持久里（持久 = 次数×PerUse），
 * 新拿到的和旧存档里的都由 settle 换成这种记法：数量 = 份数 × 每份剩余次数，持久固定为 PerUse（于是 settle 再做一次不变）。
 * 其他物品不受影响，一个就是一个。
 */
object Charges:
  /** 一份（物品表里的一个）能用几次：护身符 300、药粉 100–500；其他物品 1。 */
  def perPiece(d: ItemDef): Int = d.kind match
    case ItemKind.Amulet(_) => math.max(1, Durability.usesLeft(d.dura))
    case _                  => 1

  /** 换成按次计数（见上）；持久已用完的变成数量 0，由调用方丢掉。 */
  def settle(d: ItemDef, it: ItemInstance): ItemInstance = d.kind match
    case ItemKind.Amulet(_) =>
      it.copy(count = it.count * Durability.usesLeft(math.max(0, it.dura)), dura = Durability.PerUse, duraMax = Durability.PerUse)
    case _ => it

  /** 新的一份：护身符、药粉直接是「这份的次数」那么多。 */
  def fresh(uid: ItemUid, d: ItemDef): ItemInstance = settle(d, ItemInstance.fresh(uid, d))

/**
 * 商店买卖：买按表价（一份），卖给商店得表价的一半（向下取整）。
 * 表价 = 物品表 tables/items.tsv 的「价钱」列（#1541 起；之前是 item-prices.tsv 盖在 1.76 物品表上，#1518）；修理费也按它（Repair.worth）。
 * 按次叠的护身符、药粉（Charges）卖 n 次得 一份的卖价 × n ÷ 每份次数（向下取整），整份卖和原来一样。
 */
object Pricing:
  /** 表价（一份） */
  def price(d: ItemDef): Int = d.price
  def buy(d: ItemDef): Int  = price(d)
  /** 一份的卖价：表价 × economy.tsv 的 sellPct%（原版一半，向下取整） */
  def sell(d: ItemDef): Int =
    (price(d).toLong * mir.tuning.Tuning.current.economy(mir.tuning.EconomyParams.sellPct) / mir.tuning.Percent.Whole).toInt
  /** 卖 n 个（按次叠的是 n 次）得多少 */
  def sell(d: ItemDef, n: Int): Int = (sell(d).toLong * n / Charges.perPiece(d)).toInt
  /** 界面上写单价：「每个 250」，按次叠的写「每 300 次 250」 */
  def sellUnit(d: ItemDef): String = Charges.perPiece(d) match
    case 1 => s"每个 ${sell(d)}"
    case k => s"每 $k 次 ${sell(d)}"
