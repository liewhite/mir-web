package mir.tuning

import mir.core.Exp

import scala.collection.immutable.SortedMap

/**
 * 经验表 exp.tsv（#1651，用户 12-04 定）：纵轴等级，横轴从这一级升到下一级要的经验。
 * 没写的等级按它下面最近一个写了的算（如只写 46 和 78：47～77 都按 46 那行，79 起都按 78 那行），所以没有等级上限；
 * 也可以每级都写。必须写第 1 级（再低没有可借的行）。原来的「原版经验表 + growth.tsv 的 expLinearFrom」并进这张表。
 * mir.rules.Leveling 现查，换表后下次得经验、刷新经验条就按新数。
 */
final case class ExpTable(rows: SortedMap[Int, Exp]):
  /** 从 level 升到下一级要的经验：level 及以下最近写了的那行（低于 1 级按第 1 级；解码保证有第 1 级） */
  def toNext(level: Int): Exp = rows.maxBefore(level + 1).getOrElse(rows.head)._2

object ExpTable extends TableOf[ExpTable]:
  val File = "exp.tsv"
  private val LevelCol = "等级"
  private val NeedCol  = "升下一级经验"
  private val Columns  = Vector(LevelCol, NeedCol)
  /** 等级写到多少：比这还高的照样按最后一行算，只是不许写行 */
  private val MaxLevel = 10_000
  /** 一级最多要多少经验：远小于 Long 上限，经验加倍率、攒几级都不会溢出 */
  private val MaxNeed = 1_000_000_000_000_000L

  def decode(s: Sheet): Either[List[String], ExpTable] =
    val r = Reader()
    if s.dataColumns != Columns then
      r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    val keyed = s.rows.flatMap { row =>
      Sheet.int(row, File, LevelCol, 1, MaxLevel) match
        case Left(e) => r.fail(e); None
        case Right(lv) => Some((lv.toInt, row, Exp(r.take(Sheet.int(row, File, NeedCol, 1, MaxNeed), 1L))))
    }
    keyed.groupBy(_._1).collect { case (lv, rows) if rows.size > 1 =>
      r.fail(s"$File：「$LevelCol」$lv 写了 ${rows.size} 行（第 ${rows.map(_._2.line).mkString("、")} 行）")
    }
    if !keyed.exists(_._1 == 1) then r.fail(s"$File：要写第 1 级（没写的等级按下面最近一个写了的算，第 1 级下面没有可借的）")
    r.result(ExpTable(SortedMap.from(keyed.map((lv, _, need) => lv -> need))))
