package mir.tuning

/**
 * 祝福油从某个幸运点加 1 点的机会（祝福油表 bless-oil.tsv 的一行）：平均 tenths ÷ 10 瓶中 1 次，
 * scaled 的再乘 max(1, k)（k = 武器攻击上下限之差 ÷ 5，见 BlessOil.steps）。
 */
final case class BlessStep(tenths: Int, scaled: Boolean):
  /** 对攻击档 k 的武器：outOf 瓶里中 hits 瓶（约过分，概率不变） */
  def chance(k: Int): (Int, Int) =
    val outOf = tenths.toLong * (if scaled then math.max(1, k) else 1)
    val g     = BigInt(10).gcd(BigInt(outOf)).toLong
    ((10 / g).toInt, math.min(Int.MaxValue.toLong, outOf / g).toInt)

/** 祝福油表 bless-oil.tsv：纵轴武器现在祝福来的幸运（从 0 起连续），一行一档；行数就是祝福幸运上限。 */
final case class BlessOilTable(steps: Vector[BlessStep]):
  /** 祝福幸运最多加到几 */
  def maxLuck: Int = steps.size
  /** 从 luck 加到 luck + 1 的那一档；已到上限为 None */
  def apply(luck: Int): Option[BlessStep] = steps.lift(math.max(0, luck))

object BlessOilTable extends TableOf[BlessOilTable]:
  val File = "bless-oil.tsv"
  private val LuckCol   = "现在幸运"
  private val OddsCol   = "几瓶中1次"
  private val ScaledCol = "乘武器档k"
  private val Columns   = Vector(LuckCol, OddsCol, ScaledCol)
  private val Yes       = "是"
  private val No        = "否"

  def decode(s: Sheet): Either[List[String], BlessOilTable] =
    val r = Reader()
    if s.dataColumns != Columns then
      r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    val steps = Sheet.ladder(s, File, LuckCol, from = 0, upTo = 100, r) { row =>
      val tenths = r.take(Sheet.tenths(row, File, OddsCol, 1, 100_000), 10)
      val scaled = row(ScaledCol) match
        case Yes => true
        case No  => false
        case x   => r.fail(s"$File 第 ${row.line} 行「$ScaledCol」：「$x」要写「$Yes」或「$No」"); false
      BlessStep(tenths, scaled)
    }
    r.result(BlessOilTable(steps))
