package mir.tuning

/**
 * 一张数值表的原文解析结果（#1452）：TSV，一行一条，格子用制表符分开。
 * - 以 `#` 开头的行是表头说明、空行，都跳过；第一行不是这两种的就是列名行。
 * - 列名「说明」「备注」是给人看的（谁定的、哪天、哪个 issue），代码不读；其余列名由各张表自己认。
 * - 一行的格子比列名少就补空格子，多了算错（多半是格子里混进了制表符）。
 * 行号从 1 数（报错时告诉改表的人第几行）。
 */
final case class Sheet(file: String, columns: Vector[String], rows: Vector[Sheet.Row]):
  /** 代码要读的列（去掉说明、备注） */
  def dataColumns: Vector[String] = columns.filterNot(Sheet.NoteColumns)

object Sheet:
  /** 给人看的列，代码不读 */
  val NoteColumns: Set[String] = Set("说明", "备注")

  final case class Row(line: Int, cells: Map[String, String]):
    /** 某列的格子（去掉首尾空白；没有这一列或空格子为 ""） */
    def apply(column: String): String = cells.getOrElse(column, "")

  /** 整数只认半角 ASCII 数字、不带前导 0 和正号（「01」「１」「+1」都不认，免得和「1」当成两行、查重放过） */
  private val IntText = "-?(0|[1-9][0-9]{0,17})".r
  /** 小数：同上再允许小数点后几位（不认 1e2、10d、十六进制） */
  private val DecimalText = "-?(0|[1-9][0-9]{0,17})(\\.[0-9]{1,9})?".r

  /** 严格的整数格子（所有读整数的地方都用它） */
  def intText(raw: String): Option[Long] = Option.when(IntText.matches(raw))(raw.toLong)

  def parse(file: String, text: String): Either[List[String], Sheet] =
    val lines = text.stripPrefix("\uFEFF").split("\n", -1).toVector.zipWithIndex.map((l, i) => (i + 1, l.stripSuffix("\r")))
    val body  = lines.filterNot((_, l) => l.trim.isEmpty || l.trim.startsWith("#"))
    val ctrl  = lines.collect { case (n, l) if l.exists(c => c.isControl && c != '\t') => s"$file 第 $n 行：有看不见的控制字符（只许制表符分格）" }
    body.headOption match
      case None => Left(List(s"$file：没有列名行"))
      case Some((_, head)) =>
        val columns = head.split("\t", -1).toVector.map(_.trim)
        val dupCols = columns.diff(columns.distinct).distinct
        val colErrs =
          (if columns.exists(_.isEmpty) then List(s"$file：列名行有空列名") else Nil) ++
            dupCols.map(c => s"$file：列名「$c」重复")
        val parsed = body.tail.map { (n, l) =>
          val cells = l.split("\t", -1).toVector.map(_.trim)
          Either.cond(cells.size <= columns.size, Row(n, columns.zip(cells).toMap), s"$file 第 $n 行：有 ${cells.size} 格，列名只有 ${columns.size} 列")
        }
        val rowErrs = parsed.collect { case Left(e) => e }
        val errs    = ctrl.toList ++ colErrs ++ rowErrs
        if errs.nonEmpty then Left(errs) else Right(Sheet(file, columns, parsed.collect { case Right(r) => r }))

  /** 读一个格子的整数，范围 [lo, hi]；出错时说清哪个文件第几行哪一列。 */
  def int(row: Row, file: String, column: String, lo: Long, hi: Long): Either[String, Long] =
    val raw = row(column)
    intText(raw) match
      case None                         => Left(s"$file 第 ${row.line} 行「$column」：「$raw」不是整数（半角数字，不带前导 0）")
      case Some(v) if v < lo || v > hi  => Left(s"$file 第 ${row.line} 行「$column」：$v 超出允许范围 $lo～$hi")
      case Some(v)                      => Right(v)

  /** 读一个格子的小数，范围 [lo, hi]。 */
  def decimal(row: Row, file: String, column: String, lo: Double, hi: Double): Either[String, Double] =
    val raw = row(column)
    Option.when(DecimalText.matches(raw))(raw.toDouble) match
      case None                         => Left(s"$file 第 ${row.line} 行「$column」：「$raw」不是数")
      case Some(v) if v < lo || v > hi  => Left(s"$file 第 ${row.line} 行「$column」：$v 超出允许范围 $lo～$hi")
      case Some(v)                      => Right(v)

  /** 读一个最多一位小数的数，范围 [lo, hi]，存成十分数（7.5 → 75），免得算出 0.30000000004 这种尾数。 */
  def tenths(row: Row, file: String, column: String, lo: Double, hi: Double): Either[String, Int] = fixed(row, file, column, lo, hi, digits = 1)

  /** 读一个最多两位小数的数，范围 [lo, hi]，存成百分数（2.5 → 250；百分比格子存成万分之几）。 */
  def hundredths(row: Row, file: String, column: String, lo: Double, hi: Double): Either[String, Int] = fixed(row, file, column, lo, hi, digits = 2)

  private def fixed(row: Row, file: String, column: String, lo: Double, hi: Double, digits: 1 | 2): Either[String, Int] =
    val (scale, name) = digits match
      case 1 => (10, "一")
      case 2 => (100, "两")
    decimal(row, file, column, lo, hi).flatMap { v =>
      val k = math.round(v * scale)
      Either.cond(math.abs(v * scale - k) < 1e-6, k.toInt, s"$file 第 ${row.line} 行「$column」：$v 最多写${name}位小数")
    }

  /**
   * 纵轴是代码认的一组类别（枚举）的表（如死亡掉落表的凶手类别）：每类正好一行，不认识的、重复的、缺的都报。
   * label 是类别在表里的写法；按 keys 的顺序返回每类用 cell 读出的值；错误记进 r。
   */
  private[tuning] def rowPerKey[K, A](s: Sheet, file: String, column: String, keys: Seq[K], label: K => String, r: Reader)(cell: Row => A): Map[K, A] =
    rowPerKeyOf(s, file, column, _(column), keys, label, r)(cell)

  /**
   * 同 rowPerKey，但一行的类别由 text 从几个格子拼出（如「职业」「项」两列拼成「战士血」）；column 是报错时说的列名。
   */
  private[tuning] def rowPerKeyOf[K, A](s: Sheet, file: String, column: String, text: Row => String, keys: Seq[K], label: K => String, r: Reader)(
      cell: Row => A
  ): Map[K, A] =
    val byLabel = keys.map(k => label(k) -> k).toMap
    val keyed = s.rows.flatMap { row =>
      byLabel.get(text(row)) match
        case None =>
          r.fail(s"$file 第 ${row.line} 行：「$column」是「${text(row)}」，要是 ${keys.map(label).mkString("、")} 之一")
          None
        case Some(k) => Some(k -> row)
    }
    keyed.groupBy(_._1).collect { case (k, rows) if rows.size > 1 => r.fail(s"$file：「$column」${label(k)} 写了 ${rows.size} 行（第 ${rows.map(_._2.line).mkString("、")} 行）") }
    val missing = keys.filterNot(keyed.map(_._1).toSet)
    if missing.nonEmpty then r.fail(s"$file：「$column」每类都要写一行，缺 ${missing.map(label).mkString("、")}")
    keyed.distinctBy(_._1).map((k, row) => k -> cell(row)).toMap

  /**
   * 纵轴是从 from 起连续整数（最大 upTo）的表（技能等级、幸运点、升到第几级）：每个数正好一行、不能跳号、至少一行。
   * 按纵轴顺序返回每行用 cell 读出的值；错误记进 r。
   */
  private[tuning] def ladder[A](s: Sheet, file: String, column: String, from: Int, upTo: Int, r: Reader)(cell: Row => A): Vector[A] =
    val keyed = s.rows.flatMap { row =>
      intText(row(column)).map(_.toInt).filter(k => k >= from && k <= upTo) match
        case None =>
          r.fail(s"$file 第 ${row.line} 行：「$column」是「${row(column)}」，要是 $from～$upTo 的整数")
          None
        case Some(k) => Some(k -> row)
    }
    keyed.groupBy(_._1).collect { case (k, rows) if rows.size > 1 => r.fail(s"$file：「$column」$k 写了 ${rows.size} 行（第 ${rows.map(_._2.line).mkString("、")} 行）") }
    val keys = keyed.map(_._1).toSet
    if keys.isEmpty then r.fail(s"$file：至少要写一行")
    else
      val missing = (from to keys.max).filterNot(keys)
      if missing.nonEmpty then r.fail(s"$file：「$column」要从 $from 起连续写，缺 ${missing.mkString("、")}")
    keyed.distinctBy(_._1).sortBy(_._1).map((_, row) => cell(row))
