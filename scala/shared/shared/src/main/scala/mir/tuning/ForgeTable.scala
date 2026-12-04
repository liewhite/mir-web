package mir.tuning

/**
 * 一种属性的强化难度（forge.tsv 的一行，#1661）：「高出几点」n = 装备这项已有的附加。
 * 成功率 = firstChance × (chanceDecay ÷ 100)^n（再乘首饰加成、封顶，见 mir.rules.Forge）；金币 = firstGold × (goldGrowth ÷ 100)^n。
 * firstChance 是万分之（表里写百分数，最多两位小数）；chanceDecay、goldGrowth 是百分之（表里写倍数，最多两位小数）；jewelPerPoint 是万分之（表里写百分数）。
 */
final case class ForgeRule(firstChance: Int, chanceDecay: Int, firstGold: Int, goldGrowth: Int, jewelPerPoint: Int)

/** 强化表 forge.tsv：每种属性一行 */
final case class ForgeTable(rules: Map[UpgradeStat, ForgeRule]):
  def apply(s: UpgradeStat): ForgeRule = rules(s)

object ForgeTable extends TableOf[ForgeTable]:
  val File = "forge.tsv"
  private val StatCol   = "属性"
  private val ChanceCol = "首次成功率%"
  private val DecayCol  = "每高1点成功率乘"
  private val GoldCol   = "首次金币"
  private val GrowCol   = "每高1点金币乘"
  private val JewelCol  = "首饰每点加成%"
  private val Columns   = Vector(StatCol, ChanceCol, DecayCol, GoldCol, GrowCol, JewelCol)
  private val MaxGold   = 100_000_000L
  private val MaxGrowth = 100.0

  def decode(s: Sheet): Either[List[String], ForgeTable] =
    val r = Reader()
    if s.dataColumns != Columns then
      r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    val rules = Sheet.rowPerKey(s, File, StatCol, UpgradeStat.values.toSeq, _.label, r) { row =>
      def hundredths(col: String, lo: Double, hi: Double): Int = r.take(Sheet.hundredths(row, File, col, lo, hi), 0)
      ForgeRule(
        hundredths(ChanceCol, 0, Percent.Whole),
        hundredths(DecayCol, 0, 1),
        r.take(Sheet.int(row, File, GoldCol, 0, MaxGold), 0L).toInt,
        hundredths(GrowCol, 1, MaxGrowth),
        hundredths(JewelCol, 0, Percent.Whole)
      )
    }
    r.result(ForgeTable(rules))
