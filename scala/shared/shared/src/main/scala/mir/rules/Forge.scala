package mir.rules

import mir.core.{ItemName, ItemUid}
import mir.data.{ItemDef, ItemEffects, ItemKind, MerchantDef, MerchantService}
import mir.model.{EquipSlot, ItemBonus, ItemInstance}
import mir.tuning.{EconomyParams as K, ForgeTable, Percent, Tuning, UpgradeStat}

/**
 * 铁匠强化武器（#1661，用户 12-04 16:04 定，取代 #1286 的武器店升级武器：不要黑铁、失败不碎；20:37 定只强化武器、任意属性）。
 * - 把装备（穿着的或包裹里的，部位在 economy.tsv 的 forgeSlots）交给铁匠、选一项属性（极品那 11 项，不限职业、不限部位）。
 * - 铁匠自动拿走包裹里这项最高的 forgeJewelCount 件首饰（项链、手镯、戒指，这项为 0 的不拿）和金币，成败都收。
 * - 「高出几点」n = 这件装备这项已有的附加（爆出的极品 + 以前强化来的）。成功这项附加 +1（名字里的「极品+N」随之变），失败装备不变。
 * - 成功率（用户 12-04 17:04 定按首饰点数算，各属性需要的点数不同）= 满额成功率 × min(1, 首饰点数 ÷ 需要点数)，再封顶 forgeMaxChancePct；
 *   满额成功率 = forge.tsv 首次满额 × 衰减^n，需要点数 = 首次需要 + 每高 1 点多需 × n；首饰点数 = 收走的首饰这项合计。没有首饰成功率为 0、不能强化。
 *   金币 = 首次金币 × 增长^n。按整数算（万分之），客户端和服务端同一套、不会差一点。
 * 确认框给玩家看的就是 Quote；服务端执行时重算，和玩家确认的不一样（包裹变了、换了表）就拒绝。
 */
object Forge:
  private def econ  = Tuning.current.economy
  private def table = Tuning.current(ForgeTable)

  /**
   * 会强化的 NPC：沙巴克铁匠，和各城收购种类全在 economy.tsv 的 forgeShopModes 里的商店（铁匠铺、武器店；#1286 用户 11-25 定全图铁匠都能，
   * #1582 从代码搬进表）；杂货店、仓库不算。
   */
  def offeredBy(m: MerchantDef): Boolean = m.service match
    case MerchantService.WeaponUpgrade => true
    case MerchantService.Shop          => m.itemModes.nonEmpty && m.itemModes.forall(econ(K.forgeShopModes).contains)
    case MerchantService.Storage | MerchantService.Trial | MerchantService.Manor | MerchantService.Guild => false

  private def slotsOf(d: ItemDef): List[EquipSlot] = d.kind match
    case ItemKind.Equip(s, _) => s
    case _                    => Nil

  /** 能强化的装备（部位在 forgeSlots 里） */
  def forgeable(d: ItemDef): Boolean = slotsOf(d).exists(econ(K.forgeSlots).contains)

  /** 能当首饰收走的（部位在 forgeJewelSlots 里） */
  def isJewel(d: ItemDef): Boolean = slotsOf(d).exists(econ(K.forgeJewelSlots).contains)

  /** 一件物品这项的点数（首饰比高低用）：下限-上限的取上限，含极品；负的（攻速减速）算 0 */
  def statOf(e: ItemEffects, s: UpgradeStat): Int = math.max(0, s match
    case UpgradeStat.Ac          => e.ac.hi
    case UpgradeStat.Mac         => e.mac.hi
    case UpgradeStat.Dc          => e.dc.hi
    case UpgradeStat.Mc          => e.mc.hi
    case UpgradeStat.Sc          => e.sc.hi
    case UpgradeStat.Hit         => e.hit
    case UpgradeStat.Agility     => e.agility
    case UpgradeStat.Speed       => e.attackSpeed
    case UpgradeStat.Luck        => e.luck
    case UpgradeStat.MagicAvoid  => e.magicAvoid
    case UpgradeStat.PoisonAvoid => e.poisonAvoid
  )

  /** 高出几点：这件装备这项已有的附加（负的算 0） */
  def over(it: ItemInstance, s: UpgradeStat): Int = math.max(0, it.bonus.fold(0)(RandomUpgrade.valueOf(_, s)))

  /** 收走的一件首饰和它这项的点数 */
  final case class Jewel(item: ItemInstance, points: Int)

  /**
   * 一次强化的报价：full 是首饰点数够了时的满额成功率，chance 是最终成功率（都按万分之）；need 是满额要的首饰点数。
   */
  final case class Quote(stat: UpgradeStat, over: Int, jewels: Vector[Jewel], gold: Int, full: Int, need: Int, chance: Int):
    def jewelPoints: Int    = jewels.map(_.points).sum
    def uids: Set[ItemUid]  = jewels.map(_.item.uid).toSet

  /** 包裹里这项最高的几件首饰（不含要强化的那件；这项为 0 的不拿；一样高按包裹里的先后） */
  def jewels(target: ItemUid, s: UpgradeStat, bag: Iterable[ItemInstance], item: ItemName => Option[ItemDef]): Vector[Jewel] =
    bag.toVector
      .filter(_.uid != target)
      .flatMap(it => item(it.name).filter(isJewel).map(d => Jewel(it, statOf(ItemEffects.of(d, it), s))))
      .filter(_.points > 0)
      .sortBy(-_.points)
      .take(econ(K.forgeJewelCount))

  /** first × (rate ÷ 100)^n，向下取整（整数精确算，封顶 Int） */
  private def grown(first: Int, rate: Int, n: Int): Int =
    val v = BigInt(first) * BigInt(rate).pow(n) / BigInt(Percent.Whole).pow(n)
    v.min(BigInt(Int.MaxValue)).toInt

  /** 每个百分点是几个万分之 */
  private def perPct: Int = Percent.Basis / Percent.Whole

  def quote(target: ItemInstance, s: UpgradeStat, bag: Iterable[ItemInstance], item: ItemName => Option[ItemDef]): Quote =
    val rule  = table(s)
    val n     = over(target, s)
    val js    = jewels(target.uid, s, bag, item)
    val full  = grown(rule.firstChance, rule.chanceDecay, n)
    val need  = math.max(1L, rule.firstNeed.toLong + rule.needStep.toLong * n)
    val pts   = math.min(js.map(_.points.toLong).sum, need)
    val chance = (BigInt(full) * pts / need).min(BigInt(econ(K.forgeMaxChancePct) * perPct)).toInt
    Quote(s, n, js, grown(rule.firstGold, rule.goldGrowth, n), full, math.min(need, Int.MaxValue.toLong).toInt, chance)

  /** 不能强化的原因（客户端确认前和服务端执行时同一套） */
  def refusal(d: ItemDef, q: Quote, gold: Int): Option[String] =
    if !forgeable(d) then Some(s"${d.name.value}不能强化：能强化的是${econ(K.forgeSlots).map(_.label).distinct.mkString("、")}")
    else if q.jewels.isEmpty then Some(s"包裹里没有带${q.stat.label}的项链、手镯、戒指，强化不了")
    else if q.chance <= 0 then Some(s"${q.stat.label}已经强化到头了，成功率是 0")
    else if gold < q.gold then Some(s"金币不够，强化一次要 ${q.gold} 金币")
    else None

  /** 掷成败：成功返回强化好的装备（这项附加 +1），失败为 None（装备不变） */
  def attempt(target: ItemInstance, q: Quote)(using rng: Rng): Option[ItemInstance] =
    Option.when(rng.random(Percent.Basis) < q.chance) {
      val b = RandomUpgrade.add(target.bonus.getOrElse(ItemBonus.none), q.stat, 1)
      target.copy(bonus = Option.unless(b.isEmpty)(b))
    }

  /** 万分之给人看：「17.28%」「80%」 */
  def shownPct(basis: Int): String =
    val whole = basis / perPct
    val frac  = basis % perPct
    if frac == 0 then s"$whole%" else s"$whole.${f"$frac%02d".stripSuffix("0")}%"
