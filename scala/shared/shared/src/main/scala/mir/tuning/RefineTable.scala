package mir.tuning

/**
 * 武器店升级武器的基础成功率表 refine.tsv：纵轴要升到第几级（从 1 起连续），横轴基础成功率%。
 * levels(i) 是升到第 i+1 级的；比最后一行更高的级别按最后一行。首饰加成、封顶在 economy.tsv（refineJewelPct、refineMaxChancePct）。
 */
final case class RefineTable(levels: Vector[Int]):
  /** 升到第 level 级（从 1 起）的基础成功率；解码保证至少一行 */
  def chance(level: Int): Int = levels(math.max(0, math.min(level, levels.size) - 1))

object RefineTable extends TableOf[RefineTable]:
  val File = "refine.tsv"
  private val LevelCol  = "升到第几级"
  private val ChanceCol = "基础成功率%"
  private val Columns   = Vector(LevelCol, ChanceCol)

  def decode(s: Sheet): Either[List[String], RefineTable] =
    val r = Reader()
    if s.dataColumns != Columns then
      r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    val levels = Sheet.ladder(s, File, LevelCol, from = 1, upTo = 100, r) { row => r.take(Sheet.int(row, File, ChanceCol, 0, 100), 0L).toInt }
    r.result(RefineTable(levels))
