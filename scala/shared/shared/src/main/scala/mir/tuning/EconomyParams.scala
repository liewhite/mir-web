package mir.tuning

/**
 * 经济与物品参数表 economy.tsv（#1576，#1572 第 4 批）：键值表（读法见 KeyValueSchema），商店收购价、NPC 修理和修复油、铁匠强化装备、
 * 祝福油、挖矿、玩家交易、怪物爆出极品的总机会（#1584 起本服改过的批量买、祝福油反被诅咒、挖矿出矿机会也在这里）。
 * 单位写在键名上：…Points 是界面上的点数，…Milli 是千分之一点（存档单位）。公式的形状在 mir.rules 的 Pricing、Repair、Forge、BlessOil、Mining、TradeRules、
 * RandomUpgrade 里（每个键用在哪写在表的「说明」列），极品掷法在 upgrade-points.tsv、upgrade-stats.tsv、upgrade-dura.tsv。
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

  // ---------- 铁匠强化装备（#1661，成功率和金币在 forge.tsv） ----------
  val forgeShopModes    = ints("forgeShopModes", 0, 255, 1)
  val forgeJewelSlots   = choices("forgeJewelSlots", mir.model.EquipSlot.values.toSeq, _.label, 1)
  val forgeJewelCount   = int("forgeJewelCount", 0, 100)

  // ---------- 裁缝铺衣服换性别（#1703，哪些衣服、多少金币在 dress-swap.tsv） ----------
  val dressSwapShopModes = ints("dressSwapShopModes", 0, 255, 1)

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
  val upgradeDuraCapPoints = int("upgradeDuraCapPoints", 1, 65)
  /** #2218：谁都能穿的装备极品里的职业属性，先定一个职业还是混出 */
  val upgradeSharedGearJobs = choice("upgradeSharedGearJobs", SharedGearJobs.values.toSeq, _.label)

