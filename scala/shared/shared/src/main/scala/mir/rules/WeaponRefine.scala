package mir.rules

import mir.core.{ItemName, ItemUid}
import mir.data.{ItemDef, Span}
import mir.model.{ItemBonus, ItemInstance, Job}

/**
 * 武器店升级武器（#1286）。照原版 ObjNpc.pas TMerchant.UpgradeWapon（交材料）、GetBackupgWeapon（定结果）和
 * ObjBase.pas CheckWeaponUpgradeStatus（揭晓），参数是 M2Share.pas 的默认配置；本服不用等 1 小时、当场出结果（用户 11-25 定）。
 * - 升级的是手上拿着的武器；交 Price 金币；包裹里全部黑铁矿石和全部「首饰类」物品（原版 ITEM_ACCESSORY：头盔、项链、手镯、戒指等）一并收走，
 *   包裹里至少要有一块黑铁矿石。
 * - 黑铁矿石：纯度最高的 TopOres 块定持久上限怎么变（Recipe.purity）。
 * - 首饰：每件的攻击/魔法/道术（下限+上限，手镯再 +1）各取最高的两件，最高的 ÷5 加第二的 ÷3，得出三项点数；
 *   点数最高的一项就是这次往哪项升（Attempt）。并列时（含不带首饰）本服改为：并列里有升级人职业的主属性就升它（战士攻击、法师魔法、道士道术），
 *   否则道术 > 魔法 > 攻击。原版本意是三项都一样时随机选（n1C:=Random(3)），但后判的盖前面的，实际总是道术（用户 11-25 定修掉）。
 * - 成功率（本服改，数值和谁哪天定的在数值表）：按这次要升到第几级查 refine.tsv 的基础成功率，
 *   再加首饰点数 × economy.tsv 的 refineJewelPct（点数最多算 11），封顶 refineMaxChancePct。等级 = 武器已有的攻击+魔法+道术附加合计（打怪爆的极品附加也算）。
 *   每次成功只加 1（原版成功率 > 63% 时有小机会一次 +2/+3，会跳过难的级别，去掉）。
 *   失败武器碎掉（原版）。等级到了 MaxPoints，不论成败都碎（原版）。
 * - 原版升道术时成功率用的是魔法点数（GetBackupgWeapon 里 n90:=_MIN(11,btMc)），本服改用道术点数（用户 11-25 定）。
 * 原版成功率里另有武器幸运、人物幸运两项，本服按 0 算（#1320 起武器有了祝福油加的幸运，这里仍不算）。
 */
object WeaponRefine:
  private def econ = mir.tuning.Tuning.current.economy
  import mir.tuning.EconomyParams as K

  /** 价钱、附加上限、取几块矿、首饰点数和持久变化的数在经济表 economy.tsv 的 refine*（#1576），每次现查 */
  def Price: Int     = econ(K.refinePrice)
  def MaxPoints: Int = econ(K.refineMaxPoints)
  def TopOres: Int   = econ(K.refineTopOres)
  /** 首饰点数每点加几个百分点（点数最多算 11；表 economy.tsv） */
  def jewelPct: Int = mir.tuning.Tuning.current.economy(mir.tuning.EconomyParams.refineJewelPct)
  /** 成功率最高多少 %（表 economy.tsv） */
  def maxChance: Int = mir.tuning.Tuning.current.economy(mir.tuning.EconomyParams.refineMaxChancePct)
  /** 收的矿石（原版黑铁矿石；表 economy.tsv 的 refineOre，#1580） */
  def BlackIron: ItemName = ItemName(econ(K.refineOre))

  /**
   * 会升级武器的 NPC（#1286，用户 11-25 定「全图任意铁匠都支持」）：原版只有沙巴克铁匠（weapon-upgrade），
   * 本服另加各城的铁匠铺、武器店：收购种类全在 economy.tsv 的 refineShopModes 里的商店（杂货店不算；#1582 从代码搬进表）。
   */
  def offeredBy(m: mir.data.MerchantDef): Boolean = m.service match
    case mir.data.MerchantService.WeaponUpgrade => true
    case mir.data.MerchantService.Shop          => m.itemModes.nonEmpty && m.itemModes.forall(econ(K.refineShopModes).contains)
    case mir.data.MerchantService.Storage | mir.data.MerchantService.Trial | mir.data.MerchantService.Manor |
        mir.data.MerchantService.Guild => false

  /** 一并收走的首饰：原版类型（StdMode）在这个名单里的（原版 LocalDB.pas ITEM_ACCESSORY；表 economy.tsv 的 refineJewelModes，#1580） */
  private def AccessoryModes: Set[Int] = econ(K.refineJewelModes)

  enum Aspect(val label: String):
    case Dc extends Aspect("攻击")
    case Mc extends Aspect("魔法")
    case Sc extends Aspect("道术")

  /** 交给铁匠的材料：包裹里的全部黑铁矿石和首饰。 */
  final case class Materials(ores: Vector[ItemInstance], jewels: Vector[(ItemInstance, ItemDef)]):
    def items: Vector[ItemInstance] = ores ++ jewels.map(_._1)
    def uids: Set[ItemUid]          = items.map(_.uid).toSet

  def materials(bag: Iterable[ItemInstance], item: ItemName => Option[ItemDef]): Materials =
    val all = bag.toVector.flatMap(it => item(it.name).map(it -> _))
    val (ore, jewels) = (BlackIron, AccessoryModes)
    Materials(
      all.collect { case (it, _) if it.name == ore => it },
      all.filter((it, d) => it.name != ore && jewels.contains(d.mode))
    )

  /** 材料折算出的点数（原版 UpgradeInfo.btDc/btMc/btSc/btDura）。 */
  final case class Recipe(dc: Int, mc: Int, sc: Int, purity: Int)

  /** 原版 Delphi 的 Round：银行家舍入 */
  private def round(x: Double): Int = math.rint(x).toInt

  /** 一件首饰在某项上的分量：下限+上限（含极品附加），手镯（StdMode 24、26）再 +1，其他首饰类（头盔等）0。 */
  private def weight(d: ItemDef, it: ItemInstance, pick: ItemEffects => Span): Int =
    val s = pick(ItemEffects.of(d, it.bonus))
    d.mode match
      case 19 | 20 | 21 | 22 | 23 => s.lo + s.hi
      case 24 | 26                => s.lo + s.hi + 1
      case _                      => 0

  /** 最高的 ÷refineJewelTopDiv（原版 5）+ 第二的 ÷refineJewelSecondDiv（原版 3） */
  private def topTwo(xs: Vector[Int]): Int =
    val s = xs.sorted(using Ordering[Int].reverse)
    s.headOption.getOrElse(0) / econ(K.refineJewelTopDiv) + s.lift(1).getOrElse(0) / econ(K.refineJewelSecondDiv)

  /** 没有黑铁矿石为 None。 */
  def recipe(m: Materials): Option[Recipe] =
    Option.when(m.ores.nonEmpty) {
      val top   = m.ores.map(o => round(o.dura / Durability.PerPoint.toDouble)).sorted(using Ordering[Int].reverse).take(TopOres)
      val n     = top.size
      val score = (pick: ItemEffects => Span) => topTwo(m.jewels.map((it, d) => weight(d, it, pick)))
      Recipe(score(_.dc), score(_.mc), score(_.sc), round(n + n * (top.sum.toDouble / n) / econ(K.refinePurityDiv).toDouble))
    }

  /** 这次往哪项升、成功的百分率。 */
  final case class Attempt(aspect: Aspect, chance: Int)

  /** 各职业的主属性 */
  def mainAspect(job: Job): Aspect = job match
    case Job.Warrior => Aspect.Dc
    case Job.Wizard  => Aspect.Mc
    case Job.Taoist  => Aspect.Sc

  def pointsOf(r: Recipe, a: Aspect): Int = a match
    case Aspect.Dc => r.dc
    case Aspect.Mc => r.mc
    case Aspect.Sc => r.sc

  /** 升到第 level 级（从 1 起）的基础成功率（表 refine.tsv，比最后一行高的按最后一行） */
  def levelChance(level: Int): Int = mir.tuning.Tuning.current.refine.chance(level)

  /** job：升级的人的职业（只在点数并列时起作用）；weapon：要升的武器（定升到第几级） */
  def attempt(r: Recipe, job: Job, weapon: ItemInstance): Attempt =
    val best   = Aspect.values.map(pointsOf(r, _)).max
    val tied   = Aspect.values.filter(pointsOf(r, _) == best).toList
    val aspect = if tied.contains(mainAspect(job)) then mainAspect(job) else tied.maxBy(_.ordinal)
    val n      = math.min(econ(K.refineJewelPointsCap), pointsOf(r, aspect))
    Attempt(aspect, math.min(maxChance, levelChance(points(weapon) + 1) + n * jewelPct))

  /** 武器已有的攻击+魔法+道术附加 */
  def points(weapon: ItemInstance): Int = weapon.bonus match
    case Some(b: ItemBonus.Weapon) => b.dc + b.mc + b.sc
    case _                         => 0

  def capped(weapon: ItemInstance): Boolean = points(weapon) >= MaxPoints

  /** 不能升级的原因（客户端确认前和服务端执行时同一套）。 */
  def refusal(weapon: Option[ItemInstance], gold: Int, m: Materials): Option[String] =
    val price = Price
    if weapon.isEmpty then Some("手上没有武器：要升级哪把就先拿在手上")
    else if m.ores.isEmpty then Some(s"包裹里没有${BlackIron.value}")
    else if gold < price then Some(s"金币不够，升级一次要 $price 金币")
    else None

  /** 结果 */
  enum Result:
    /** 成功：升好的武器 */
    case Raised(aspect: Aspect, by: Int, weapon: ItemInstance)
    /** 失败或累计附加到了上限：武器碎了 */
    case Broken

  /** 掷成败：0 失败，1 成功。 */
  private def roll(a: Attempt)(using rng: Rng): Int = if rng.random(mir.tuning.Percent.Whole) < a.chance then 1 else 0

  /**
   * 持久上限怎么变（原始单位，Word 封顶 65535）：纯度低扣、高加（原版 GetBackupgWeapon；几档纯度、扣加几点在 economy.tsv 的 refineCut*、refineRisk*、
   * refineKeepPurity、refineGain*）。
   */
  def duraMaxAfter(duraMax: Int, purity: Int)(using rng: Rng): Int =
    val e = econ
    def pts(k: K.Key[Int]): Int = e(k) * Durability.PerPoint
    val cut  = pts(K.refineCutPoints)
    val risk = pts(K.refineRiskCutPoints)
    if purity <= e(K.refineCutPurity) then (if duraMax > cut then duraMax - cut else duraMax / e(K.refineCutFloorDiv))
    else if purity <= e(K.refineRiskPurity) then (if rng.random(purity) < e(K.refineRiskOdds) && duraMax > risk then duraMax - risk else duraMax)
    else if purity <= e(K.refineKeepPurity) then duraMax
    else
      val gains = List(K.refineGain3At -> K.refineGain3Points, K.refineGain2At -> K.refineGain2Points, K.refineGain1At -> K.refineGain1Points)
      val n     = rng.random(purity - e(K.refineKeepPurity) - 1)
      val add   = gains.collectFirst { case (at, p) if n >= e(at) => pts(p) }.getOrElse(0)
      math.min(WordMax, duraMax + add)

  /** 原版持久存两个字节（Word）的上限 */
  private val WordMax = 65535

  /** 升级一次：先定持久，再定成败。 */
  def refine(weapon: ItemInstance, r: Recipe, job: Job)(using Rng): Result =
    val max = duraMaxAfter(weapon.duraMax, r.purity)
    val a   = attempt(r, job, weapon)
    val by  = roll(a)
    if by == 0 || capped(weapon) then Result.Broken
    else
      val b = weapon.bonus match
        case Some(w: ItemBonus.Weapon) => w
        case _                         => new ItemBonus.Weapon()
      val raised = a.aspect match
        case Aspect.Dc => b.copy(dc = b.dc + by)
        case Aspect.Mc => b.copy(mc = b.mc + by)
        case Aspect.Sc => b.copy(sc = b.sc + by)
      Result.Raised(a.aspect, by, weapon.copy(duraMax = max, dura = math.min(weapon.dura, max), bonus = Some(raised)))

  /**
   * 确认前给玩家看的概率：raised 是加 1/2/3 各自的概率，broken 是碎掉的概率；
   * duraMax 是成功时持久上限变化（原始单位）→ 概率。
   */
  final case class Forecast(attempt: Attempt, capped: Boolean, raised: Map[Int, Double], broken: Double, duraMax: Map[Int, Double])

  def forecast(weapon: ItemInstance, r: Recipe, job: Job): Forecast =
    val a  = attempt(r, job, weapon)
    val raised = if capped(weapon) then Map.empty[Int, Double] else Map(1 -> a.chance / mir.tuning.Percent.Whole.toDouble)
    val dura = Odds.of()(rng => duraMaxAfter(weapon.duraMax, r.purity)(using rng) - weapon.duraMax).getOrElse(Map.empty)
    Forecast(a, capped(weapon), raised, 1 - raised.values.sum, dura)
