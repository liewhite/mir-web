package mir.tuning

/** 魔法盾一个技能等级的本服数值：挡掉挨打伤害的百分比（每下至少还掉 1 点），一个盾累计最多挡多少点、挡满就破。 */
final case class ShieldLevel(absorbPct: Int, cap: Int)

/** 魔法盾表 magic-shield.tsv：纵轴技能等级 0–3（每级正好一行），横轴挡伤比例和上限。 */
final case class ShieldTable(levels: Vector[ShieldLevel]):
  /** 某技能等级的数值；表外的等级按 0 级（解码保证 0–3 级都有） */
  def apply(level: Int): ShieldLevel = levels.lift(level).getOrElse(levels(0))

object ShieldTable:
  val File = "magic-shield.tsv"
  val Levels: Range = 0 to 3
  private val LevelCol  = "技能等级"
  private val AbsorbCol = "挡伤%"
  private val CapCol    = "最多挡伤害"
  private val Columns   = Vector(LevelCol, AbsorbCol, CapCol)

  def decode(s: Sheet): Either[List[String], ShieldTable] =
    val r = Reader()
    if s.dataColumns != Columns then
      r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    s.rows.groupBy(_(LevelCol)).collect { case (k, rows) if rows.size > 1 => r.fail(s"$File：技能等级 $k 写了 ${rows.size} 行（第 ${rows.map(_.line).mkString("、")} 行）") }
    val rows = s.rows.flatMap { row =>
      row(LevelCol).toIntOption.filter(Levels.contains) match
        case None =>
          r.fail(s"$File 第 ${row.line} 行：技能等级「${row(LevelCol)}」要是 ${Levels.head}～${Levels.last}")
          None
        case Some(l) =>
          val absorb = r.take(Sheet.int(row, File, AbsorbCol, 0, 100), 0L).toInt
          val cap    = r.take(Sheet.int(row, File, CapCol, 1, 1_000_000), 1L).toInt
          Some(l -> ShieldLevel(absorb, cap))
    }.toMap
    Levels.filterNot(rows.contains).foreach(l => r.fail(s"$File：缺技能等级 $l"))
    r.result(ShieldTable(Levels.map(rows).toVector))
