package mir.tuning

/**
 * 经济与物品参数表 economy.tsv（#1576，#1572 第 4 批）：键值表（读法见 KeyValueSchema），商店收购价、NPC 修理和修复油、武器店升级、
 * 祝福油、挖矿、玩家交易、怪物爆出极品的总机会。公式的形状在 mir.rules 的 Pricing、Repair、WeaponRefine、BlessOil、Mining、TradeRules、
 * RandomUpgrade 里（每个键用在哪写在表的「说明」列），各部位极品怎么掷在 random-upgrade.tsv。
 * 规则代码现查 `Tuning.current.economy(EconomyParams.键)`，换表后马上生效（已经在场的矿脉、已经爆出的装备不回改）。
 */
object EconomyParams extends KeyValueSchema("economy.tsv"):
  val File: String = file

  // ---------- 买卖 ----------
  val sellPct = int("sellPct", 0, 100)

  // ---------- 修理 ----------
  val repairSpecialPriceRate = int("repairSpecialPriceRate", 1, 100)
  val repairMaxLossDivisor   = int("repairMaxLossDivisor", 1, 100_000)
  val repairWorthMin         = int("repairWorthMin", 0, 1_000_000)
  val repairWornWorthDiv     = int("repairWornWorthDiv", 1, 100)
  val repairCostDiv          = int("repairCostDiv", 1, 100)
  val repairOilMaxPoints     = int("repairOilMaxPoints", 1, 65)

  // ---------- 武器店升级 ----------
  val refinePrice          = int("refinePrice", 0, 100_000_000)
  val refineMaxPoints      = int("refineMaxPoints", 1, 255)
  val refineTopOres        = int("refineTopOres", 1, 100)
  val refineJewelPointsCap = int("refineJewelPointsCap", 0, 255)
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
  val blessMaxCurse  = int("blessMaxCurse", 0, 100)
  val blessStepWidth = int("blessStepWidth", 1, 1_000)

  // ---------- 挖矿 ----------
  val mineVeinMax         = int("mineVeinMax", 1, 100_000)
  val mineRefillMax       = int("mineRefillMax", 1, 100_000)
  val mineRefillMs        = long("mineRefillMs", 0, 86_400_000L)
  val mineWearRoll        = int("mineWearRoll", 1, 100_000)
  val mineWearBase        = int("mineWearBase", 0, 100_000)
  val mineOreRoll         = int("mineOreRoll", 1, 100_000)
  val mineGoldFrom        = int("mineGoldFrom", 0, 100_000)
  val mineGoldTo          = int("mineGoldTo", 0, 100_000)
  val mineSilverFrom      = int("mineSilverFrom", 0, 100_000)
  val mineSilverTo        = int("mineSilverTo", 0, 100_000)
  val mineIronFrom        = int("mineIronFrom", 0, 100_000)
  val mineIronTo          = int("mineIronTo", 0, 100_000)
  val mineBlackIronFrom   = int("mineBlackIronFrom", 0, 100_000)
  val mineBlackIronTo     = int("mineBlackIronTo", 0, 100_000)
  val minePurityRoll      = int("minePurityRoll", 1, 60_000)
  val minePurityBase      = int("minePurityBase", 0, 60_000)
  val minePurityBonusOdds = int("minePurityBonusOdds", 1, 100_000)
  val minePurityBonusRoll = int("minePurityBonusRoll", 1, 60_000)
  val mineHintGapMs       = long("mineHintGapMs", 0, 600_000)

  // ---------- 交易 ----------
  val tradeKeepRange   = int("tradeKeepRange", 1, 30)
  val tradeAskMs       = long("tradeAskMs", 1_000, 600_000)
  val tradeRepeatAskMs = long("tradeRepeatAskMs", 0, 600_000)
  val tradeSettleMs    = long("tradeSettleMs", 0, 60_000)

  // ---------- 极品 ----------
  val upgradeMonOdds     = int("upgradeMonOdds", 1, 1_000_000)
  val upgradeSpeedUpOdds = int("upgradeSpeedUpOdds", 1, 1_000)
  val upgradeDuraCapPoints = int("upgradeDuraCapPoints", 1, 65)

  /** 矿石的掷骰段：（矿石名，从，到），其余落点出铜矿 */
  def oreBands(v: Values): List[(String, Int, Int)] = List(
    ("金矿", v(mineGoldFrom), v(mineGoldTo)), ("银矿", v(mineSilverFrom), v(mineSilverTo)),
    ("铁矿", v(mineIronFrom), v(mineIronTo)), ("黑铁矿石", v(mineBlackIronFrom), v(mineBlackIronTo))
  )

  def decode(s: Sheet): Either[List[String], Values] =
    decodeWith(s)(identity).flatMap { v =>
      val roll  = v(mineOreRoll)
      val bands = oreBands(v)
      val bandErrs = bands.collect {
        case (n, from, to) if from > to       => s"$file：${n}的段 $from～$to 起点大于终点"
        case (n, _, to) if to >= roll          => s"$file：${n}的段到 $to，掷骰只有 0～${roll - 1}（mineOreRoll = $roll）"
      }
      val overlap = bands.combinations(2).collect {
        case List((a, af, at), (b, bf, bt)) if af <= bt && bf <= at => s"$file：${a}（$af～$at）和${b}（$bf～$bt）的段重叠"
      }
      val purity = Option.when(!(v(refineCutPurity) <= v(refineRiskPurity) && v(refineRiskPurity) <= v(refineKeepPurity)))(
        s"$file：纯度门槛要 refineCutPurity ≤ refineRiskPurity ≤ refineKeepPurity"
      )
      val gains = Option.when(!(v(refineGain1At) <= v(refineGain2At) && v(refineGain2At) <= v(refineGain3At)))(
        s"$file：加持久的档要 refineGain1At ≤ refineGain2At ≤ refineGain3At"
      )
      val errs = bandErrs ++ overlap ++ purity ++ gains
      Either.cond(errs.isEmpty, v, errs)
    }
