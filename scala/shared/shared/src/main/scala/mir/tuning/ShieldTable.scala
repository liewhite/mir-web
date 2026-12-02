package mir.tuning

/** 魔法盾一个技能等级的本服数值：挡掉挨打伤害的百分比（每下至少还掉 1 点），一个盾累计最多挡多少点、挡满就破。 */
final case class ShieldLevel(absorbPct: Int, cap: Int)

/** 魔法盾表 magic-shield.tsv：纵轴技能等级 0–3（每级正好一行），横轴挡伤比例和上限。 */
final case class ShieldTable(levels: Vector[ShieldLevel]):
  /** 某技能等级的数值；表外的等级按 0 级（解码保证 0–3 级都有） */
  def apply(level: Int): ShieldLevel = levels.lift(level).getOrElse(levels(0))

object ShieldTable extends TableOf[ShieldTable]:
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
    // 按解析后的等级查重、查跳号（审查发现按原文查重会放过「1」和「01」）
    val levels = Sheet.ladder(s, File, LevelCol, from = Levels.head, upTo = Levels.last, r) { row =>
      ShieldLevel(r.take(Sheet.int(row, File, AbsorbCol, 0, 100), 0L).toInt, r.take(Sheet.int(row, File, CapCol, 1, 1_000_000), 1L).toInt)
    }
    if levels.size != Levels.size then r.fail(s"$File：技能等级 ${Levels.head}～${Levels.last} 每级都要写一行（现在 ${levels.size} 行）")
    r.result(ShieldTable(levels))
