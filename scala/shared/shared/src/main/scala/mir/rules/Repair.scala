package mir.rules

import mir.data.{ItemDef, MerchantDef, MerchantService}
import mir.model.{ItemInstance, RepairKind}

/**
 * NPC 修理装备（#1411）。照原版 M2Server ObjNpc.pas TMerchant.ClientQueryRepairCost / ClientRepairItem / GetUserItemPrice，
 * 参数是 M2Share.pas 的默认配置（特殊修理价钱倍数 nSuperRepairPriceRate = 3、修理减持久上限 nRepairItemDecDura = 30）。
 * - 谁会修（ref/Mir176 tools/build-classic-content.py merchant_services）：收购种类里有带持久装备的商店会修理，
 *   名字带「铁匠」「修理」的另会特殊修理；只修自己收购的种类（原版 GetItemPrice 查不到价钱就修不了）。
 * - 价钱：先算这件东西现在值多少（Worth），修理费 = 值 ÷3 × 缺的持久 ÷ 持久上限，特殊修理 ×3。
 * - 普通修理：持久上限减 缺的持久 ÷30，再补满；特殊修理：上限不减直接补满。
 * - 原版只修包裹里的；本服身上穿着的也能直接修（手机上不用先脱下，#1411）。
 * 极品附加原版会抬高「值多少」（GetUserItemPrice 的 btValue 合计），本服商店收购价也不看附加，这里同样不算。
 */
object Repair:
  private def econ = mir.tuning.Tuning.current.economy
  import mir.tuning.EconomyParams as K

  /** 特殊修理价钱是普通的几倍（表 economy.tsv，#1576） */
  def SpecialPriceRate: Int = econ(K.repairSpecialPriceRate)
  /** 普通修理：持久上限减 缺的持久 ÷ 这个数 */
  def MaxLossDivisor: Int = econ(K.repairMaxLossDivisor)

  /**
   * 带持久、能修的种类：武器、衣服、头盔、项链、戒指、手镯、勋章类（ref/Mir176 merchant_services 的 durable），
   * 加 1.80 的靴子（52）、腰带（54）。矿石（43）原版明确不修，肉（40）、护身符（25）不算装备。
   * 按原版类型（StdMode）认，因为商人的收购种类（MerchantDef.itemModes）也是这个号。名单在 economy.tsv 的 repairModes（#1580）。
   */
  private def DurableModes: Set[Int] = econ(K.repairModes)
  /** 名字带这些字之一的修理店另会特殊修理（economy.tsv 的 repairSpecialWords，#1580） */
  private def SpecialNameWords: Vector[String] = econ(K.repairSpecialWords)

  /** 这家店会哪几种修理（不会的为空）。 */
  def offered(m: MerchantDef): List[RepairKind] = m.service match
    case MerchantService.Shop if m.itemModes.exists(DurableModes.contains) =>
      RepairKind.Normal :: (if SpecialNameWords.exists(m.name.contains) then List(RepairKind.Special) else Nil)
    case _ => Nil

  /** 这家店修不了这件东西的原因（种类不对、持久是满的、不值钱），修得了为空。 */
  def refusal(m: MerchantDef, kind: RepairKind, d: ItemDef, it: ItemInstance): Option[String] =
    if !offered(m).contains(kind) then Some(s"${m.name}不会${kind.label}")
    else if !DurableModes.contains(d.mode) || !m.itemModes.contains(d.mode) then Some(s"${m.name}修不了${d.name.value}")
    else if it.dura >= it.duraMax then Some(s"${d.name.value}的持久是满的，不用修")
    else if worth(d, it) <= 0 then Some(s"${d.name.value}不值钱，修不了")
    else None

  /**
   * 这件东西现在值多少（原版 GetUserItemPrice 的装备部分）：表价按持久上限占物品表持久的比例折算，
   * 再按缺的持久打折（缺光了值一半），最少 2。表价为 0 的不值钱。
   */
  def worth(d: ItemDef, it: ItemInstance): Int =
    val price = Pricing.price(d)
    if price <= 0 then 0
    else if d.dura <= 0 || it.duraMax <= 0 then price
    else
      val v = math.round(price.toDouble / d.dura * it.duraMax).toDouble
      math.max(econ(K.repairWorthMin).toLong, math.round(v - v / econ(K.repairWornWorthDiv) / it.duraMax * missing(it))).toInt

  /** 修一次要多少金币（持久满的为 0）。 */
  def cost(kind: RepairKind, d: ItemDef, it: ItemInstance): Int =
    if missing(it) <= 0 then 0
    else
      val base = worth(d, it).toLong * priceRate(kind)
      if it.duraMax <= 0 then base.toInt
      else math.round((base / econ(K.repairCostDiv)).toDouble / it.duraMax * missing(it)).toInt

  /** 修好后的样子。 */
  def repaired(kind: RepairKind, it: ItemInstance): ItemInstance =
    val max = kind match
      case RepairKind.Normal  => it.duraMax - missing(it) / MaxLossDivisor
      case RepairKind.Special => it.duraMax
    it.copy(dura = max, duraMax = max)

  /** 普通修理会让持久上限少多少（千分之一点）。 */
  def maxLoss(kind: RepairKind, it: ItemInstance): Int = it.duraMax - repaired(kind, it).duraMax

  /**
   * 修复油单次最多补多少持久（千分之一点；表 economy.tsv 写点数，原版 RepairWeapon 的 _MIN(5000, …) 即 5 点）。
   */
  def OilMaxRestore: Int = econ(K.repairOilMaxPoints) * Durability.PerPoint

  /**
   * 用油修手上的武器（#1412，原版 ObjPlay.pas RepairWeapon / SuperRepairWeapon，物品表 StdMode 3 Shape 9/10）：
   * - 修复油（Normal）：持久上限先减 缺的 ÷30（和 NPC 普通修理一样），再补，单次最多补 5 点；
   * - 战神油（Special）：持久直接补满，上限不减。
   * 持久已满时为空（不生效、不消耗）。原版战神油持久满了也照样吃掉，本服不吃（#1412）。
   */
  def oiled(kind: RepairKind, it: ItemInstance): Option[ItemInstance] =
    Option.when(missing(it) > 0) {
      kind match
        case RepairKind.Normal =>
          val max = it.duraMax - missing(it) / MaxLossDivisor
          it.copy(dura = math.min(max, it.dura + OilMaxRestore), duraMax = max)
        case RepairKind.Special => it.copy(dura = it.duraMax)
    }

  private def priceRate(kind: RepairKind): Int = kind match
    case RepairKind.Normal  => 1
    case RepairKind.Special => SpecialPriceRate

  private def missing(it: ItemInstance): Int = math.max(0, it.duraMax - it.dura)
