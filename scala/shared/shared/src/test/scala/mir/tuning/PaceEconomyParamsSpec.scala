package mir.tuning

import mir.core.{ItemName, ItemUid}
import mir.data.{Catalog, ItemDef, ItemKind, Span}
import mir.model.{ItemBonus, ItemInstance, Job, RepairKind}
import mir.rules.*
import mir.testkit.TestFiles
import zio.test.*

/**
 * 第 4 批（#1576）：动作节奏 pace.tsv、经济与物品 economy.tsv、成长 growth.tsv、极品 random-upgrade.tsv、每级血蓝攻防 level-vitals.tsv / level-stats.tsv。
 * 内置的数和搬表前代码里写死的一样；改了写法的公式和搬表前的原写法逐点（随机的用同一串随机数逐次）一样；换表后规则立刻读新值；坏表整份不要。
 */
object PaceEconomyParamsSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  private val good = Builtin.files
  private def errs(files: Map[String, String]): List[String] = Tables.decode(files).left.getOrElse(Nil)

  /** 把 file 这张键值表里这些键的值改掉 */
  private def setKeys(file: String, kv: (String, String)*): Map[String, String] =
    good.updated(file, good(file).split("\n", -1).map { line =>
      val cells = line.split("\t", -1)
      kv.find((k, _) => cells.head == k).fold(line)((k, v) => (Array(k, v) ++ cells.drop(2)).mkString("\t"))
    }.mkString("\n"))

  /** 把 file 里以 prefix 开头的那一行换成 line（line 为空就删掉） */
  private def setLine(file: String, prefix: String, line: String): Map[String, String] =
    good.updated(file, good(file).split("\n", -1).toList.flatMap(l => if l.startsWith(prefix) then Option.when(line.nonEmpty)(line) else Some(l)).mkString("\n"))

  /** #1580 加进 economy.tsv 的非数字键（名单、物品名），在 NamesParamsSpec 比对 */
  private val Since1580 = Set("refineOre", "refineJewelModes", "repairModes", "repairSpecialWords", "refineShopModes") // refineShopModes：#1582，在 LeftoverParamsSpec 比对
  private def tsvValues(file: String): Map[String, Int] =
    good(file).split("\n").toList.filterNot(l => l.startsWith("#") || l.startsWith("键\t") || l.trim.isEmpty)
      .map(_.split("\t", -1)).filterNot(c => Since1580(c(0))).map(c => c(0) -> c(1).toInt).toMap

  /** 搬表前 Pace 里写死的数 */
  private val oldPace = Map(
    "walkMs" -> 600, "runMs" -> 600, "hitAnimMs" -> 510, "spellAnimMs" -> 600, "earlyMs" -> 300,
    // 冲一格、后退一格原是跑/走的一半（300 毫秒），#1584 改回写成「÷ 2」，算出来仍是 300（见下面 Pace.RushStepMs、BackstepMs）
    "rushStepDiv" -> 2, "rushDizzyMs" -> 300, "backstepDiv" -> 2, "pushedPauseMs" -> 800, "npcRange" -> 6
  )
  /** 搬表前 Pricing、Repair、WeaponRefine、BlessOil、Mining、Quarry、TradeRules、RandomUpgrade 里写死的数（持久写成点数） */
  private val oldEconomy = Map(
    "sellPct" -> 50,
    "repairSpecialPriceRate" -> 3, "repairMaxLossDivisor" -> 30, "repairWornWorthDiv" -> 2, "repairWorthMin" -> 2, "repairCostDiv" -> 3,
    "repairOilMaxPoints" -> 5,
    "refinePrice" -> 10000, "refineMaxPoints" -> 20, "refineTopOres" -> 5, "refineJewelPointsCap" -> 11, "refineJewelTopDiv" -> 5,
    "refineJewelSecondDiv" -> 3, "refinePurityDiv" -> 5, "refineCutPurity" -> 8, "refineCutPoints" -> 3, "refineRiskPurity" -> 15,
    "refineRiskOdds" -> 6, "refineRiskCutPoints" -> 1, "refineKeepPurity" -> 17, "refineGain1At" -> 1, "refineGain1Points" -> 1,
    "refineGain2At" -> 5, "refineGain2Points" -> 2, "refineGain3At" -> 8, "refineGain3Points" -> 4,
    "blessMaxCurse" -> 10, "blessStepWidth" -> 5,
    "mineVeinMax" -> 200, "mineRefillMax" -> 80, "mineRefillMs" -> 600_000, "mineWearRollMilli" -> 15, "mineWearBaseMilli" -> 5, "mineOreRoll" -> 120,
    "minePurityRollMilli" -> 13000, "minePurityBaseMilli" -> 3000, "minePurityBonusOdds" -> 20,
    "minePurityBonusRollMilli" -> 10000, "mineHintGapMs" -> 10_000,
    "tradeKeepRange" -> 2, "tradeOpenRange" -> 1, "refineCutFloorDiv" -> 2, "tradeAskMs" -> 30_000, "tradeRepeatAskMs" -> 3_000, "tradeSettleMs" -> 1_000,
    "upgradeMonOdds" -> 10, "upgradeSpeedUpOdds" -> 3, "upgradeDuraCapPoints" -> 65,
    // #1584 从 rates.tsv 搬来（数没变）
    "maxPerBuy" -> 999, "refineJewelPct" -> 2, "refineMaxChancePct" -> 95, "blessCurseOdds" -> 100, "mineOdds" -> 2
  )

  private val seeds = 0L until 300L
  private def sameDraws[A](newer: Rng => A, older: Rng => A): Boolean =
    seeds.forall(s => newer(Rng.seeded(s)) == older(Rng.seeded(s)))

  // ---------- 搬表前的原写法 ----------
  private def round(x: Double): Int = math.floor(x + 0.5).toInt

  private def oldLevelAbility(job: Job, lv: Int): LevelAbility =
    val l  = lv.toDouble
    val n7 = lv / 7
    job match
      case Job.Taoist =>
        val n6 = round(l / 6)
        LevelAbility(14 + round((l / 6 + 2.5) * l), 13 + round((l / 8) * 2.2 * l), Span(math.max(n7 - 1, 0), math.max(1, n7)), Span.zero,
          Span(math.max(n7 - 1, 0), math.max(1, n7)), Span.zero, Span(n6 / 2, n6 + 1))
      case Job.Wizard =>
        LevelAbility(14 + round((l / 15 + 1.8) * l), 13 + round((l / 5 + 2) * 2.2 * l), Span(math.max(n7 - 1, 0), math.max(1, n7)),
          Span(math.max(n7 - 1, 0), math.max(1, n7)), Span.zero, Span.zero, Span.zero)
      case Job.Warrior =>
        LevelAbility(14 + round((l / 4 + 4.5 + l / 20) * l), 11 + round(l * 3.5), Span(math.max(lv / 5 - 1, 1), math.max(1, lv / 5)),
          Span.zero, Span.zero, Span(0, n7), Span.zero)

  private def oldWorth(d: ItemDef, it: ItemInstance): Int =
    val price = d.price
    if price <= 0 then 0
    else if d.dura <= 0 || it.duraMax <= 0 then price
    else
      val v = math.round(price.toDouble / d.dura * it.duraMax).toDouble
      math.max(2, math.round(v - v / 2 / it.duraMax * math.max(0, it.duraMax - it.dura))).toInt
  private def oldCost(kind: RepairKind, d: ItemDef, it: ItemInstance): Int =
    val missing = math.max(0, it.duraMax - it.dura)
    if missing <= 0 then 0
    else
      val base = oldWorth(d, it).toLong * (if kind == RepairKind.Special then 3 else 1)
      if it.duraMax <= 0 then base.toInt else math.round((base / 3).toDouble / it.duraMax * missing).toInt
  private def oldOiled(kind: RepairKind, it: ItemInstance): Option[ItemInstance] =
    val missing = math.max(0, it.duraMax - it.dura)
    Option.when(missing > 0) {
      kind match
        case RepairKind.Normal =>
          val max = it.duraMax - missing / 30
          it.copy(dura = math.min(max, it.dura + 5_000), duraMax = max)
        case RepairKind.Special => it.copy(dura = it.duraMax)
    }

  private def oldDuraMaxAfter(duraMax: Int, purity: Int)(using rng: Rng): Int =
    if purity <= 8 then (if duraMax > 3000 then duraMax - 3000 else duraMax >> 1)
    else if purity <= 15 then (if rng.random(purity) < 6 && duraMax > 1000 then duraMax - 1000 else duraMax)
    else if purity <= 17 then duraMax
    else
      val add = rng.random(purity - 18) match
        case n if n >= 8 => 4000
        case n if n >= 5 => 2000
        case n if n >= 1 => 1000
        case _           => 0
      math.min(65535, duraMax + add)

  private def oldOre(using rng: Rng): String =
    val n = rng.random(120)
    List(("金矿", 1, 2), ("银矿", 3, 20), ("铁矿", 21, 45), ("黑铁矿石", 46, 56)).find((_, a, b) => n >= a && n <= b).fold("铜矿")(_._1)
  private def oldPurity(using rng: Rng): Int =
    val base = rng.random(13000) + 3000
    if rng.random(20) == 0 then base + rng.random(10000) else base

  /** 搬表前的 RandomUpgrade（GameItemSystem.cs UpgradeRandom*） */
  private object OldUpgrade:
    private def tier(count: Int, ran: Int)(using rng: Rng): Int =
      Iterator.continually(rng.random(ran) == 0).take(count).takeWhile(identity).size
    private final case class Roll(count: Int, ran: Int, odds: Int, value: Int => Int = 1 + _):
      def apply()(using rng: Rng): Int =
        val t = tier(count, ran)
        if rng.random(odds) == 0 then value(t) else 0
    private final case class DuraRoll(count: Int, ran: Int, num: Int, den: Int, step: Int):
      def apply()(using rng: Rng): Int =
        val t = tier(count, ran)
        if rng.random(den) < num then (1 + t) * step else 0
    private final case class GearTable(ac: Option[Roll], mac: Option[Roll], dc: Roll, mc: Roll, sc: Roll, dura: DuraRoll):
      def apply()(using Rng): (ItemBonus, Int) =
        val g = ItemBonus.Gear(ac.fold(0)(_()), mac.fold(0)(_()), dc(), mc(), sc())
        (g, dura())
    private def r(count: Int, ran: Int, odds: Int) = Roll(count, ran, odds)
    private val dress      = GearTable(Some(r(6, 15, 30)), Some(r(6, 15, 30)), r(6, 20, 40), r(6, 20, 40), r(6, 20, 40), DuraRoll(6, 10, 6, 8, 2000))
    private val necklace   = GearTable(Some(r(6, 30, 60)), Some(r(6, 30, 60)), r(6, 20, 30), r(6, 20, 30), r(6, 20, 30), DuraRoll(6, 12, 15, 20, 1000))
    private val necklace19 = GearTable(Some(r(6, 20, 40)), Some(r(6, 20, 40)), r(6, 20, 30), r(6, 20, 30), r(6, 20, 30), DuraRoll(6, 10, 3, 4, 1000))
    private val bracelet   = GearTable(Some(r(6, 20, 20)), Some(r(6, 20, 20)), r(6, 20, 30), r(6, 20, 30), r(6, 20, 30), DuraRoll(6, 12, 15, 20, 1000))
    private val ring       = GearTable(None, None, r(6, 20, 30), r(6, 20, 30), r(6, 20, 30), DuraRoll(6, 12, 3, 4, 1000))
    private val ring23     = GearTable(Some(r(6, 20, 40)), Some(r(6, 20, 40)), r(6, 20, 30), r(6, 20, 30), r(6, 20, 30), DuraRoll(6, 12, 3, 4, 1000))
    private val helmet     = GearTable(Some(r(6, 20, 40)), Some(r(6, 20, 30)), r(6, 20, 30), r(6, 20, 30), r(6, 20, 30), DuraRoll(6, 12, 3, 4, 1000))
    private def weapon()(using rng: Rng): (ItemBonus, Int) =
      val dc    = r(12, 15, 15)()
      val speed = Roll(12, 15, 20, t => (1 + t) / 3)() match
        case 0 => 0
        case n => if rng.random(3) != 0 then -n else n
      val mc       = r(12, 15, 15)()
      val sc       = r(12, 15, 15)()
      val hit      = Roll(12, 15, 24, t => 1 + t / 2)()
      val dura     = DuraRoll(12, 12, 2, 3, 2000)()
      val strength = Roll(12, 15, 10, t => 1 + t / 2)()
      (ItemBonus.Weapon(dc, mc, sc, hit, speed, strength), dura)
    def roll(d: ItemDef)(using Rng): Option[(Option[ItemBonus], Int)] =
      val table: Option[() => (ItemBonus, Int)] = d.mode match
        case 5 | 6        => Some(() => weapon())
        case 10 | 11      => Some(() => dress())
        case 19           => Some(() => necklace19())
        case 20 | 21 | 24 => Some(() => necklace())
        case 26           => Some(() => bracelet())
        case 22           => Some(() => ring())
        case 23           => Some(() => ring23())
        case 15           => Some(() => helmet())
        case _            => None
      table.map { t =>
        val (b, dura) = t()
        val empty = b match
          case w: ItemBonus.Weapon => w == ItemBonus.Weapon()
          case g: ItemBonus.Gear   => g == ItemBonus.Gear()
        (Option.when(!empty)(b), dura)
      }
    def monsterDrop(it: ItemInstance, d: ItemDef)(using rng: Rng): ItemInstance =
      if rng.random(10) != 0 then it
      else roll(d).fold(it)((bonus, dura) => it.copy(bonus = bonus, duraMax = math.min(65000, it.duraMax + dura), dura = math.min(65000, it.dura + dura)))

  private def items: Vector[ItemDef] = Tuning.current.items.all
  private def inst(d: ItemDef, dura: Int, duraMax: Int): ItemInstance = ItemInstance(ItemUid(1L), d.name, dura, duraMax)

  def spec = suite("动作节奏、经济与物品、成长、极品表（#1576）")(
    test("内置键值表的键和值和搬表前代码里写死的一样") {
      assertTrue(
        PaceParams.keyNames.toSet == oldPace.keySet,
        EconomyParams.keyNames.toSet -- Since1580 == oldEconomy.keySet,
        tsvValues(PaceParams.File) == oldPace,
        tsvValues(EconomyParams.File) == oldEconomy,
        tsvValues(GrowthParams.File) == Map("expLinearFrom" -> 46, "starterGold" -> 300, "startLevel" -> 10), // startLevel：#1584 从 rates.tsv 搬来
        Pace.WalkMs == 600, Pace.RunMs == 600, Pace.HitAnimMs == 510, Pace.SpellAnimMs == 600, Pace.EarlyMs == 300,
        Pace.RushStepMs == 300, Pace.RushDizzyMs == 300, Pace.BackstepMs == 300, Pace.PushedPauseMs == 800, Pace.NpcRange == 6,
        Leveling.LinearFrom == 46, BlessOil.MaxCurse == 10, WeaponRefine.Price == 10000, WeaponRefine.MaxPoints == 20, WeaponRefine.TopOres == 5,
        Repair.SpecialPriceRate == 3, Repair.MaxLossDivisor == 30, Repair.OilMaxRestore == 5_000, Mining.VeinMax == 200, Mining.RefillMax == 80,
        Mining.RefillMs == 600_000L, TradeRules.KeepRange == 2, TradeRules.AskMs == 30_000L, TradeRules.RepeatAskMs == 3_000L,
        TradeRules.SettleMs == 1_000L, RandomUpgrade.MonOdds == 10
      )
    },
    test("各职业每级的血蓝攻防和搬表前的公式逐级一样（1～2000 级）") {
      assertTrue(Job.values.forall(j => (0 to 2000).forall(lv => Rules.levelAbility(j, lv) == oldLevelAbility(j, lv))))
    },
    test("卖价、修理费、修好的样子、修复油和搬表前一样") {
      val gear = items.filter(d => d.dura > 0 && d.price > 0)
      val cases = for
        d    <- gear
        max  <- List(d.dura, d.dura / 2 + 1, d.dura + 7_000)
        dura <- List(0, 1, max / 3, max / 2, max - 1, max)
      yield (d, inst(d, dura, max))
      assertTrue(
        items.forall(d => Pricing.sell(d) == d.price / 2),
        cases.nonEmpty,
        cases.forall((d, it) => Repair.worth(d, it) == oldWorth(d, it)),
        cases.forall((d, it) => RepairKind.values.forall(k => Repair.cost(k, d, it) == oldCost(k, d, it))),
        cases.forall((_, it) => RepairKind.values.forall(k => Repair.oiled(k, it) == oldOiled(k, it))),
        cases.forall((_, it) => Repair.repaired(RepairKind.Normal, it).duraMax == it.duraMax - math.max(0, it.duraMax - it.dura) / 30)
      )
    },
    test("武器升级：成功率、黑铁纯度分、持久上限变化和搬表前一样") {
      val weapon = ItemInstance(ItemUid(1L), ItemName("炼狱"), 20_000, 20_000)
      val recipes = for dc <- 0 to 30 by 3; mc <- 0 to 30 by 5; sc <- 0 to 30 by 7 yield WeaponRefine.Recipe(dc, mc, sc, 10)
      def oldChance(r: WeaponRefine.Recipe, job: Job): Int =
        val a = WeaponRefine.attempt(r, job, weapon).aspect
        math.min(WeaponRefine.maxChance, WeaponRefine.levelChance(1) + math.min(11, WeaponRefine.pointsOf(r, a)) * WeaponRefine.jewelPct)
      val ores = (1 to 9).map(i => ItemInstance(ItemUid(i.toLong), WeaponRefine.BlackIron, i * 2_700 + 3_100, 30_000)).toVector
      def oldPurity(os: Vector[ItemInstance]): Int =
        val top = os.map(o => math.rint(o.dura / 1000.0).toInt).sorted(using Ordering[Int].reverse).take(5)
        val n   = top.size
        math.rint(n + n * (top.sum.toDouble / n) / 5.0).toInt
      val purities = (1 to ores.size).map(k => ores.take(k))
      assertTrue(
        recipes.forall(r => Job.values.forall(j => WeaponRefine.attempt(r, j, weapon).chance == oldChance(r, j))),
        purities.forall(os => WeaponRefine.recipe(WeaponRefine.Materials(os, Vector.empty)).map(_.purity) == Some(oldPurity(os))),
        (0 to 40).forall(p => List(500, 2_999, 3_001, 20_000, 64_000, 65_535).forall(m =>
          sameDraws(r => WeaponRefine.duraMaxAfter(m, p)(using r), r => oldDuraMaxAfter(m, p)(using r))))
      )
    },
    test("祝福油的武器档、挖矿的矿石纯度磨损矿脉和搬表前用同一串随机数掷出来一样") {
      val weapons = items.filter(d => ItemKind.slots(d.kind).contains(mir.model.EquipSlot.Weapon))
      assertTrue(
        weapons.nonEmpty,
        weapons.forall(d => BlessOil.steps(d) == math.abs(d.dc.hi - d.dc.lo) / 5),
        sameDraws(r => Mining.ore()(using r).item.value, r => oldOre(using r)),
        sameDraws(r => Mining.purity()(using r), r => oldPurity(using r)),
        sameDraws(r => Mining.wear()(using r), r => r.random(15) + 5),
        sameDraws(r => Mining.Vein.fresh(0)(using r), r => Mining.Vein(r.random(200), r.random(80), 0)),
        (0 to 40_000 by 997).forall(d => Mining.shownPurity(d) == math.rint(d / 1000.0).toInt)
      )
    },
    test("怪物爆出的装备随机升级（极品）和搬表前用同一串随机数掷出来一样（每种装备）") {
      val gear = items.filter(d => d.dura > 0)
      assertTrue(
        gear.exists(_.mode == 22), gear.exists(_.mode == 5),
        gear.forall(d => sameDraws(r => RandomUpgrade.roll(d)(using r), r => OldUpgrade.roll(d)(using r))),
        gear.forall { d =>
          val it = inst(d, d.dura, d.dura)
          sameDraws(r => RandomUpgrade.monsterDrop(it, d)(using r), r => OldUpgrade.monsterDrop(it, d)(using r))
        }
      )
    },
    test("换表后规则立刻读新值，换回来复原") {
      val edited = Tables.decode(
        setKeys(PaceParams.File, "walkMs" -> "500", "npcRange" -> "4") ++
          Map(EconomyParams.File -> setKeys(EconomyParams.File, "sellPct" -> "40", "refinePrice" -> "20000", "tradeKeepRange" -> "3",
            "mineOreRoll" -> "60", "upgradeMonOdds" -> "5")(EconomyParams.File)) ++
          Map(GrowthParams.File -> setKeys(GrowthParams.File, "expLinearFrom" -> "40")(GrowthParams.File)) ++
          Map(LevelVitals.File -> setLine(LevelVitals.File, "战士\t血", "战士\t血\t100\t\t0\t\t0")(LevelVitals.File)) ++
          Map(LevelStats.File -> setLine(LevelStats.File, "战士\t防御\t上限", "战士\t防御\t上限\t\t\t5\t1\t0")(LevelStats.File)) ++
          Map(RandomUpgradeTable.File -> setLine(RandomUpgradeTable.File, "戒指(22)\t攻击", "戒指(22)\t攻击\t0\t1\t1\t1\t7\t1\t1")(RandomUpgradeTable.File))
      ).fold(e => throw new AssertionError(e.mkString("；")), identity)
      val ring = items.find(_.mode == 22).get
      val sword = items.find(d => d.price >= 100).get
      def snapshot = (
        Pace.WalkMs, Pace.NpcRange, Pricing.sell(sword), WeaponRefine.Price, TradeRules.KeepRange, Leveling.LinearFrom,
        Rules.levelAbility(Job.Warrior, 30).maxHp, Rules.levelAbility(Job.Warrior, 30).ac,
        RandomUpgrade.roll(ring)(using Rng.lowest).flatMap(_._1), RandomUpgrade.MonOdds
      )
      val before = snapshot
      val during = Tuning.withTables(edited)(snapshot)
      assertTrue(
        before.take(6) == (600, 6, sword.price / 2, 10000, 2, 46),
        before(6) == oldLevelAbility(Job.Warrior, 30).maxHp, before(7) == Span(0, 4),
        during.take(6) == (500, 4, sword.price * 40 / 100, 20000, 3, 40),
        during(6) == 100, during(7) == Span(0, 5),
        during(8).collect { case g: ItemBonus.Gear => g.dc } == Some(7), during(9) == 5,
        snapshot == before
      )
    },
    test("坏表整份不要") {
      def drop(file: String, prefix: String) = setLine(file, prefix, "")
      val early   = errs(setKeys(PaceParams.File, "earlyMs" -> "600"))
      // 冲撞一格、被推后退一格不能短过 50 毫秒（#1586：原来 rushStepMs、backstepMs 的下限）
      val rush     = errs(setKeys(PaceParams.File, "rushStepDiv" -> "13"))
      val back     = errs(setKeys(PaceParams.File, "backstepDiv" -> "13"))
      val rushEdge = errs(setKeys(PaceParams.File, "rushStepDiv" -> "12", "backstepDiv" -> "12"))
      val purity  = errs(setKeys(EconomyParams.File, "refineCutPurity" -> "16"))
      val gains   = errs(setKeys(EconomyParams.File, "refineGain2At" -> "9"))
      val noHp    = errs(drop(LevelVitals.File, "法师\t血"))
      val dupStat = errs(good.updated(LevelStats.File, good(LevelStats.File) + "道士\t魔防\t上限\t6\t四舍五入\t1\t1\t0\t\n"))
      val badRnd  = errs(setLine(LevelStats.File, "法师\t防御\t上限", "法师\t防御\t上限\t7\t进位\t0\t1\t0\t"))
      val noItem  = errs(drop(RandomUpgradeTable.File, "武器(5,6)\t攻速"))
      val badItem = errs(good.updated(RandomUpgradeTable.File, good(RandomUpgradeTable.File) + "戒指(22)\t准确\t6\t20\t1\t30\t1\t1\t1\t\n"))
      val numDen  = errs(setLine(RandomUpgradeTable.File, "头盔(15)\t攻击", "头盔(15)\t攻击\t6\t20\t31\t30\t1\t1\t1"))
      val level   = Tables.load(setKeys(GrowthParams.File, "expLinearFrom" -> "999"), catalog).left.getOrElse(Nil)
      assertTrue(
        early.exists(_.contains("earlyMs")),
        rush.exists(_.contains("冲撞一格 = runMs ÷ rushStepDiv（600 ÷ 13 = 46）不能小于 50 毫秒")), !rush.exists(_.contains("被推")),
        back.exists(_.contains("被推后退一格 = walkMs ÷ backstepDiv（600 ÷ 13 = 46）不能小于 50 毫秒")), rushEdge.isEmpty,
        purity.exists(_.contains("refineCutPurity")),
        gains.exists(_.contains("refineGain1At")),
        noHp.exists(_.contains("缺 法师血")),
        dupStat.exists(_.contains("道士魔防上限 写了 2 行")),
        badRnd.exists(_.contains("「取整」是「进位」")),
        noItem.exists(_.contains("武器(5,6)缺 攻速")),
        badItem.exists(_.contains("戒指(22)没有「准确」")),
        numDen.exists(_.contains("机会分子 31 大于分母 30")),
        level.exists(_.contains("expLinearFrom = 999"))
      )
    }
  )
