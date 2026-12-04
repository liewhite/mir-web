package mir.tuning

import mir.model.Job

/**
 * 各职业每级的血、蓝（level-vitals.tsv，#1576，#1572 第 4 批；原版 1.76 的成长公式，三个职业的曲线不一样，都用同一个形状写）：
 * 血（蓝）= 基数 + 四舍五入((等级 ÷ 除数1 + 加数 + 等级 ÷ 除数2) × 乘数 × 等级)，除数空着就没有那一项。
 * 每个职业的血、蓝各正好一行。mir.rules.Rules.levelAbility 现查，换表后在线角色下次重算属性时跟上。
 */
final case class LevelVitals(rows: Map[(Job, LevelVitals.Kind), LevelVitals.Curve]):
  def apply(job: Job, k: LevelVitals.Kind): LevelVitals.Curve = rows((job, k))

object LevelVitals extends TableOf[LevelVitals]:
  val File = "level-vitals.tsv"

  enum Kind(val label: String):
    case Hp extends Kind("血")
    case Mp extends Kind("蓝")

  /** 一条曲线；div 为 None 表示没有那一项 */
  final case class Curve(base: Int, div1: Option[Int], add: Double, div2: Option[Int], mul: Double):
    /** JS 的 Math.round：四舍五入，.5 向正无穷（和原来的写法一致） */
    def at(level: Int): Int =
      val l = level.toDouble
      def term(d: Option[Int]): Double = d.fold(0.0)(l / _)
      base + math.floor((term(div1) + add + term(div2)) * mul * l + 0.5).toInt

  private val JobCol  = "职业"
  private val KindCol = "项"
  private val BaseCol = "基数"
  private val Div1Col = "除数1"
  private val AddCol  = "加数"
  private val Div2Col = "除数2"
  private val MulCol  = "乘数"
  private val Columns = Vector(JobCol, KindCol, BaseCol, Div1Col, AddCol, Div2Col, MulCol)

  def decode(s: Sheet): Either[List[String], LevelVitals] =
    val r = Reader()
    if s.dataColumns != Columns then
      r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    val keys = for j <- Job.values.toList; k <- Kind.values.toList yield (j, k)
    val rows = Sheet.rowPerKeyOf(s, File, s"$JobCol+$KindCol", row => row(JobCol) + row(KindCol), keys, (j, k) => j.label + k.label, r) { row =>
      def div(col: String): Option[Int] =
        Option.when(row(col).nonEmpty)(r.take(Sheet.int(row, File, col, 1, 10_000), 1L).toInt)
      Curve(
        r.take(Sheet.int(row, File, BaseCol, 0, 100_000), 0L).toInt, div(Div1Col),
        r.take(Sheet.decimal(row, File, AddCol, 0, 1_000), 0.0), div(Div2Col),
        r.take(Sheet.decimal(row, File, MulCol, 0, 1_000), 0.0)
      )
    }
    r.result(LevelVitals(rows))

/**
 * 各职业每级的攻击、魔法、道术、防御、魔防（level-stats.tsv，#1576）：每个职业×属性×上下限正好一行（#1581 起必须全写，恒为 0 的也写一行）。
 * n = 取整(等级 ÷ 等级除数)（等级除数空着 n = 0；取整写「向下」或「四舍五入」），这一限 = max(至少, (n + 加数) ÷ 再除)（再除向下取整）。
 * 解码时查每一级下限 ≤ 上限（见 LevelStats.crossed）。
 */
final case class LevelStats(rows: Map[(Job, LevelStats.Stat, LevelStats.Bound), LevelStats.Curve]):
  def at(job: Job, stat: LevelStats.Stat, bound: LevelStats.Bound, level: Int): Int = rows((job, stat, bound)).at(level)

object LevelStats extends TableOf[LevelStats]:
  val File = "level-stats.tsv"

  enum Stat(val label: String):
    case Dc  extends Stat("攻击")
    case Mc  extends Stat("魔法")
    case Sc  extends Stat("道术")
    case Ac  extends Stat("防御")
    case Mac extends Stat("魔防")

  enum Bound(val label: String):
    case Lo extends Bound("下限")
    case Hi extends Bound("上限")

  enum Rounding(val label: String):
    case Floor extends Rounding("向下")
    /** JS 的 Math.round：四舍五入，.5 向正无穷 */
    case Half  extends Rounding("四舍五入")

  final case class Curve(div: Option[(Int, Rounding)], add: Int, over: Int, atLeast: Int):
    /** 长远看多少级涨 1 点（等级除数 × 再除；不随等级涨为 None） */
    def levelsPerPoint: Option[Int] = div.map(_._1 * over)
    def at(level: Int): Int =
      val n = div.fold(0) {
        case (d, Rounding.Floor) => Math.floorDiv(level, d)
        case (d, Rounding.Half)  => math.floor(level.toDouble / d + 0.5).toInt
      }
      math.max(atLeast, Math.floorDiv(n + add, over))

  private val JobCol   = "职业"
  private val StatCol  = "属性"
  private val BoundCol = "上下限"
  private val DivCol   = "等级除数"
  private val RoundCol = "取整"
  private val AddCol   = "加数"
  private val OverCol  = "再除"
  private val MinCol   = "至少"
  private val Columns  = Vector(JobCol, StatCol, BoundCol, DivCol, RoundCol, AddCol, OverCol, MinCol)

  private def pick[E](row: Sheet.Row, col: String, all: Array[E], label: E => String, r: Reader): Option[E] =
    val got = all.find(label(_) == row(col))
    if got.isEmpty then r.fail(s"$File 第 ${row.line} 行：「$col」是「${row(col)}」，要是 ${all.map(label).mkString("、")} 之一")
    got

  /**
   * 下限 ≤ 上限查到多少级：本服不设等级上限（#1335），高等级每级要几亿经验（exp.tsv），实际到不了这么高；
   * 再高的等级靠「下限涨得不比上限快」管（crossed）。
   */
  private val CheckUpTo = 1_000

  /** 下限会不会在某一级超过上限：逐级查到 CheckUpTo，再查长远下限涨得不比上限快；返回说法 */
  private def crossed(lo: Curve, hi: Curve): Option[String] =
    (1 to CheckUpTo).find(l => lo.at(l) > hi.at(l)).map(l => s"$l 级下限 ${lo.at(l)} 大于上限 ${hi.at(l)}").orElse(
      (lo.levelsPerPoint, hi.levelsPerPoint) match
        case (Some(_), None)                 => Some("下限随等级涨、上限不涨，级数高了下限会超过上限")
        case (Some(l), Some(h)) if l < h      => Some(s"下限每 $l 级涨 1、上限每 $h 级涨 1，级数高了下限会超过上限")
        case _                               => None
    )

  def decode(s: Sheet): Either[List[String], LevelStats] =
    val r = Reader()
    if s.dataColumns != Columns then
      r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    val keys = for j <- Job.values.toList; st <- Stat.values.toList; b <- Bound.values.toList yield (j, st, b)
    val rows = Sheet.rowPerKeyOf(s, File, s"$JobCol+$StatCol+$BoundCol", row => row(JobCol) + row(StatCol) + row(BoundCol), keys,
      (j, st, b) => j.label + st.label + b.label, r) { row =>
      val div = Option.when(row(DivCol).nonEmpty) {
        val d = r.take(Sheet.int(row, File, DivCol, 1, 1_000), 1L).toInt
        (d, pick(row, RoundCol, Rounding.values, _.label, r).getOrElse(Rounding.Floor))
      }
      if div.isEmpty && row(RoundCol).nonEmpty then r.fail(s"$File 第 ${row.line} 行：「$DivCol」空着时「$RoundCol」也不写")
      Curve(
        div, r.take(Sheet.int(row, File, AddCol, -1_000, 1_000), 0L).toInt,
        r.take(Sheet.int(row, File, OverCol, 1, 1_000), 1L).toInt, r.take(Sheet.int(row, File, MinCol, 0, 255), 0L).toInt
      )
    }
    for j <- Job.values; st <- Stat.values; lo <- rows.get((j, st, Bound.Lo)); hi <- rows.get((j, st, Bound.Hi)); why <- crossed(lo, hi) do
      r.fail(s"$File：${j.label}${st.label}：$why")
    r.result(LevelStats(rows))
