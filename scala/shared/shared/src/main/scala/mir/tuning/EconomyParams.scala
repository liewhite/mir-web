package mir.tuning

/**
 * 经济与物品参数表 economy.tsv（#1576，#1572 第 4 批）：键值表（读法见 KeyValueSchema），商店收购价、NPC 修理和修复油、武器店升级、
 * 祝福油、挖矿、玩家交易、怪物爆出极品的总机会（#1584 起本服改过的批量买、武器升级首饰加成和封顶、祝福油反被诅咒、挖矿出矿机会也在这里）。
 * 单位写在键名上：…Points 是界面上的点数，…Milli 是千分之一点（存档单位）。公式的形状在 mir.rules 的 Pricing、Repair、WeaponRefine、BlessOil、Mining、TradeRules、
 * RandomUpgrade 里（每个键用在哪写在表的「说明」列），各部位极品怎么掷在 random-upgrade.tsv。
 * 规则代码现查 `Tuning.current.economy(EconomyParams.键)`，换表后马上生效（已经在场的矿脉、已经爆出的装备不回改）。
 */
object EconomyParams extends KeyValueSchema("economy.tsv"):
  // ---------- 买卖 ----------
  val sellPct = int("sellPct", 0, 100)
  /** 本服改过（#1584 从 rates.tsv 搬来）：商店一次最多买几个 */
  val maxPerBuy = int("maxPerBuy", 1, 100_000)

  // ---------- 修理 ----------
  val repairSpecialPriceRate = int("repairSpecialPriceRate", 1, 100)
  val repairMaxLossDivisor   = int("repairMaxLossDivisor", 1, 100_000)
  val repairWorthMin         = int("repairWorthMin", 0, 1_000_000)
  val repairWornWorthDiv     = int("repairWornWorthDiv", 1, 100)
  val repairCostDiv          = int("repairCostDiv", 1, 100)
  val repairModes            = ints("repairModes", 0, 255, 0)
  val repairSpecialWords     = names("repairSpecialWords", 0)
  val repairOilMaxPoints     = int("repairOilMaxPoints", 1, 65)

  // ---------- 武器店升级 ----------
  val refinePrice          = int("refinePrice", 0, 100_000_000)
  val refineMaxPoints      = int("refineMaxPoints", 1, 255)
  val refineOre            = word("refineOre")
  val refineJewelModes     = ints("refineJewelModes", 0, 255, 0)
  val refineShopModes      = ints("refineShopModes", 0, 255, 1)
  val refineCutFloorDiv    = int("refineCutFloorDiv", 1, 100)
  val refineTopOres        = int("refineTopOres", 1, 100)
  val refineJewelPointsCap = int("refineJewelPointsCap", 0, 255)
  /** 本服改过（#1584 从 rates.tsv 搬来）：首饰点数每点加几个百分点（基础成功率在 refine.tsv） */
  val refineJewelPct       = int("refineJewelPct", 0, 100)
  /** 本服改过（#1584 从 rates.tsv 搬来，原名 refineMaxChance）：成功率最高多少 % */
  val refineMaxChancePct   = int("refineMaxChancePct", 0, 100)
  val refineJewelTopDiv    = int("refineJewelTopDiv", 1, 100)
  val refineJewelSecondDiv = int("refineJewelSecondDiv", 1, 100)
  val refinePurityDiv      = int("refinePurityDiv", 1, 100)
  val refineCutPurity      = int("refineCutPurity", 0, 255)
  val refineCutPoints      = int("refineCutPoints", 0, 65)
  val refineRiskPurity     = int("refineRiskPurity", 0, 255)
  val refineRiskOdds       = int("refineRiskOdds", 0, 255)
  val refineRiskCutPoints  = int("refineRiskCutPoints", 0, 65)
  val refineKeepPurity     = int("refineKeepPurity", 0, 255)
  val refineGain1At        = int("refineGain1At", 1, 255)
  val refineGain1Points    = int("refineGain1Points", 0, 65)
  val refineGain2At        = int("refineGain2At", 1, 255)
  val refineGain2Points    = int("refineGain2Points", 0, 65)
  val refineGain3At        = int("refineGain3At", 1, 255)
  val refineGain3Points    = int("refineGain3Points", 0, 65)

  // ---------- 祝福油 ----------
  /** 本服改过（#1584 从 rates.tsv 搬来）：每瓶先有 1/这个数 的机会反被诅咒 */
  val blessCurseOdds = int("blessCurseOdds", 1, 1_000_000)
  val blessMaxCurse  = int("blessMaxCurse", 0, 100)
  val blessStepWidth = int("blessStepWidth", 1, 1_000)

  // ---------- 挖矿 ----------
  /** 本服改过（#1584 从 rates.tsv 搬来）：有矿的矿壁每挖一下 1/这个数 的机会出一块矿石 */
  val mineOdds            = int("mineOdds", 1, 10_000)
  val mineVeinMax         = int("mineVeinMax", 1, 100_000)
  val mineRefillMax       = int("mineRefillMax", 1, 100_000)
  val mineRefillMs        = long("mineRefillMs", 0, 86_400_000L)
  val mineWearRollMilli        = int("mineWearRollMilli", 1, 100_000)
  val mineWearBaseMilli        = int("mineWearBaseMilli", 0, 100_000)
  val mineOreRoll         = int("mineOreRoll", 1, 100_000)
  val minePurityRollMilli      = int("minePurityRollMilli", 1, 60_000)
  val minePurityBaseMilli      = int("minePurityBaseMilli", 0, 60_000)
  val minePurityBonusOdds = int("minePurityBonusOdds", 1, 100_000)
  val minePurityBonusRollMilli = int("minePurityBonusRollMilli", 1, 60_000)
  val mineHintGapMs       = long("mineHintGapMs", 0, 600_000)

  // ---------- 交易 ----------
  val tradeOpenRange   = int("tradeOpenRange", 1, 30)
  val tradeKeepRange   = int("tradeKeepRange", 1, 30)
  val tradeAskMs       = long("tradeAskMs", 1_000, 600_000)
  val tradeRepeatAskMs = long("tradeRepeatAskMs", 0, 600_000)
  val tradeSettleMs    = long("tradeSettleMs", 0, 60_000)

  // ---------- 极品 ----------
  val upgradeMonOdds     = int("upgradeMonOdds", 1, 1_000_000)
  val upgradeSpeedUpOdds = int("upgradeSpeedUpOdds", 1, 1_000)
  val upgradeDuraCapPoints = int("upgradeDuraCapPoints", 1, 65)

  // 纯度门槛、加持久的档从低到高
  ascending(refineCutPurity, refineRiskPurity, refineKeepPurity)
  ascending(refineGain1At, refineGain2At, refineGain3At)

  override def verify(t: Tables, catalog: mir.data.Catalog): List[String] = check(t.economy, t.items)

  /** 武器店升级收的矿石在物品表里有（矿石各段和 mineOreRoll 对不对得上在 MineOreTable.check） */
  def check(v: Values, items: ItemTable): List[String] =
    Option.when(items.item(mir.core.ItemName(v(refineOre))).isEmpty)(s"$file：refineOre 的「${v(refineOre)}」物品表 ${ItemTable.File} 里没有").toList
