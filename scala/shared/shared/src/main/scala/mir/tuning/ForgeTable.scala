package mir.tuning

/**
 * 一种属性的强化难度（forge.tsv 的一行，#1661）：「高出几点」n = 装备这项已有的附加。
 * 满额成功率 = firstChance × (chanceDecay ÷ 100)^n；需要的首饰点数 = firstNeed + needStep × n（用户 12-04 17:04 定按首饰点数算）；
 * 金币 = firstGold × (goldGrowth ÷ 100)^n。规则见 mir.rules.Forge。
 * firstChance 是万分之（表里写百分数，最多两位小数）；chanceDecay、goldGrowth 是百分之（表里写倍数，最多两位小数）。
 */
final case class ForgeRule(firstChance: Int, chanceDecay: Int, firstNeed: Int, needStep: Int, firstGold: Int, goldGrowth: Int)

/** 强化表 forge.tsv：每种属性一行 */
final case class ForgeTable(rules: Map[UpgradeStat, ForgeRule]):
  def apply(s: UpgradeStat): ForgeRule = rules(s)

object ForgeTable extends TableOf[ForgeTable]:
  val File = "forge.tsv"
  private val StatCol   = "属性"
  private val ChanceCol = "首次满额成功率%"
  private val DecayCol  = "每高1点成功率乘"
  private val NeedCol   = "首次需要点数"
  private val StepCol   = "每高1点多需点数"
  private val GoldCol   = "首次金币"
  private val GrowCol   = "每高1点金币乘"
  private val Columns   = Vector(StatCol, ChanceCol, DecayCol, NeedCol, StepCol, GoldCol, GrowCol)
  private val MaxGold   = 100_000_000L
  private val MaxGrowth = 100.0
  private val MaxNeed   = 10_000L

  def decode(s: Sheet): Either[List[String], ForgeTable] =
    val r = Reader()
    if s.dataColumns != Columns then
      r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    val rules = Sheet.rowPerKey(s, File, StatCol, UpgradeStat.values.toSeq, _.label, r) { row =>
      def hundredths(col: String, lo: Double, hi: Double): Int = r.take(Sheet.hundredths(row, File, col, lo, hi), 0)
      def int(col: String, lo: Long, hi: Long): Int           = r.take(Sheet.int(row, File, col, lo, hi), lo).toInt
      ForgeRule(
        hundredths(ChanceCol, 0, Percent.Whole),
        hundredths(DecayCol, 0, 1),
        int(NeedCol, 1, MaxNeed),
        int(StepCol, 0, MaxNeed),
        int(GoldCol, 0, MaxGold),
        hundredths(GrowCol, 1, MaxGrowth)
      )
    }
    r.result(ForgeTable(rules))
