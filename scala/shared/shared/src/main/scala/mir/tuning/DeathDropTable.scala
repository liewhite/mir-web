package mir.tuning

import mir.model.KillerKind
import mir.rules.DeathDrop

/**
 * 死亡掉落表 death-drop.tsv（#1573）：纵轴凶手类别（KillerKind，每类正好一行），横轴包裹%、身上%（每件独立判，最多两位小数，存万分之几）。
 * 竞技地图、攻沙巴克参战时死了不掉（那是场合，Justice.died 判，不在这张表）；金币不掉；人机自己死了的掉落在 bots.tsv。
 */
final case class DeathDropTable(byKiller: Map[KillerKind, DeathDrop]):
  /** 被这一类凶手杀死掉什么（解码保证每类都有） */
  def apply(k: KillerKind): DeathDrop = byKiller(k)

object DeathDropTable:
  val File = "death-drop.tsv"
  private val KillerCol = "凶手"
  private val BagCol    = "包裹%"
  private val WornCol   = "身上%"
  private val Columns   = Vector(KillerCol, BagCol, WornCol)

  def decode(s: Sheet): Either[List[String], DeathDropTable] =
    val r = Reader()
    if s.dataColumns != Columns then
      r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    val rows = Sheet.rowPerKey(s, File, KillerCol, KillerKind.values.toSeq, _.label, r) { row =>
      DeathDrop(
        bagPerTenThousand = r.take(Sheet.hundredths(row, File, BagCol, 0, 100), 0),
        wornPerTenThousand = r.take(Sheet.hundredths(row, File, WornCol, 0, 100), 0)
      )
    }
    r.result(DeathDropTable(rows))
