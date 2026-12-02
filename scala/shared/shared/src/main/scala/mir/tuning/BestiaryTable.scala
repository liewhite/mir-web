package mir.tuning

import mir.model.MonsterPick

/** 怪物图鉴的一栏（bestiary.tsv 的一行）：栏目名、列哪些怪 */
final case class BestiaryShelf(line: Int, label: String, pick: MonsterPick)

/**
 * 怪物图鉴的栏目 bestiary.tsv（#1580，#1572 第 6 批；原 mir.rules.Bestiary.Shelves 写死的栏目名单）：一行一栏，按表里的先后排。
 * 哪些图归哪一栏写在地图表 maps.tsv 的「图鉴」列（MapTable.check 对着这张表查栏目名）。
 */
final case class BestiaryTable(shelves: Vector[BestiaryShelf]):
  def labels: Vector[String] = shelves.map(_.label)

object BestiaryTable extends TableOf[BestiaryTable]:
  val File = "bestiary.tsv"
  private val ShelfCol = "栏目"
  private val PickCol  = "列哪些怪"
  val Columns: Vector[String] = Vector(ShelfCol, PickCol)

  def pickLabel(p: MonsterPick): String = p match
    case MonsterPick.All    => "全部"
    case MonsterPick.Bosses => "只列boss"

  def decode(s: Sheet): Either[List[String], BestiaryTable] =
    val r = Reader()
    if s.dataColumns != Columns then
      r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    val rows = s.rows.flatMap { row =>
      if row(ShelfCol).isEmpty then r.fail(s"$File 第 ${row.line} 行「$ShelfCol」：没写栏目名")
      val pick = MonsterPick.values.find(pickLabel(_) == row(PickCol))
      if pick.isEmpty then r.fail(s"$File 第 ${row.line} 行「$PickCol」：「${row(PickCol)}」要是 ${MonsterPick.values.map(pickLabel).mkString("、")} 之一")
      pick.filter(_ => row(ShelfCol).nonEmpty).map(BestiaryShelf(row.line, row(ShelfCol), _))
    }
    rows.groupBy(_.label).collect { case (l, rs) if rs.size > 1 => r.fail(s"$File：栏目「$l」写了 ${rs.size} 行（第 ${rs.map(_.line).mkString("、")} 行）") }
    r.result(BestiaryTable(rows))
