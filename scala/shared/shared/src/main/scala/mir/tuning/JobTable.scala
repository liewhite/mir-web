package mir.tuning

import mir.data.Span
import mir.model.Job

/**
 * 一个职业的本服加成（职业加成表 jobs.tsv 的一行）：
 * - bodyPct：攻击、防御、魔防（等级属性加装备，上下限都乘）的百分比；
 * - spellPct：攻击技能（法师攻击魔法、灵魂火符，按技能所属职业）算出的威力的百分比，不动面板和魔法盾；
 * - hitIntervalMs：不穿攻速装时两次普通攻击的间隔（毫秒），None 照 combat.tsv hitIntervalBaseMs；装备攻速在它上面再减
 *   （#1809 起取代原来白送的攻速档：只给普攻提速，不算攻速档、不缩技能冷却）。
 */
final case class JobBonus(bodyPct: Int, spellPct: Int, hitIntervalMs: Option[Int]):
  def body(s: Span): Span = if bodyPct == 100 then s else Span(Percent.of(s.lo, bodyPct), Percent.of(s.hi, bodyPct))
  def spell(power: Int): Int = Percent.of(power, spellPct)

object JobBonus:
  /** 照原版：不加成 */
  val Plain: JobBonus = JobBonus(100, 100, None)

/** 职业加成表 jobs.tsv：纵轴职业，横轴加成；空格子照原版（100% / 普攻间隔照 combat.tsv），没写的职业不加成。 */
final case class JobTable(rows: Map[Job, JobBonus]):
  def apply(job: Job): JobBonus = rows.getOrElse(job, JobBonus.Plain)

object JobTable extends TableOf[JobTable]:
  val File = "jobs.tsv"
  private val JobCol   = "职业"
  private val BodyCol  = "攻击防御魔防"
  private val SpellCol = "攻击技能"
  private val SpeedCol = "普攻间隔"
  private val Columns  = Vector(JobCol, BodyCol, SpellCol, SpeedCol)

  def decode(s: Sheet): Either[List[String], JobTable] =
    val r = Reader()
    if s.dataColumns.toSet != Columns.toSet || s.dataColumns.headOption.forall(_ != JobCol) then
      r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    s.rows.groupBy(_(JobCol)).collect { case (k, rows) if rows.size > 1 => r.fail(s"$File：职业 $k 写了 ${rows.size} 行（第 ${rows.map(_.line).mkString("、")} 行）") }
    def cell(row: Sheet.Row, col: String, lo: Long, hi: Long, blank: Int): Int =
      if row(col).isEmpty then blank else r.take(Sheet.int(row, File, col, lo, hi), blank.toLong).toInt
    val rows = s.rows.flatMap { row =>
      Job.values.find(_.label == row(JobCol)) match
        case None =>
          r.fail(s"$File 第 ${row.line} 行：不认识的职业「${row(JobCol)}」（只有${Job.values.map(_.label).mkString("、")}）")
          None
        case Some(job) =>
          // 战士没有走攻击技能公式（mcDamage/scDamage）的技能，填了不生效还会让面板误写（#1452 审查）
          if job == Job.Warrior && row(SpellCol).nonEmpty && row(SpellCol) != "100" then
            r.fail(s"$File 第 ${row.line} 行：战士没有攻击技能，「$SpellCol」要留空")
          Some(job -> JobBonus(cell(row, BodyCol, 10, 1000, 100), cell(row, SpellCol, 10, 1000, 100),
            Option.when(row(SpeedCol).nonEmpty)(r.take(Sheet.int(row, File, SpeedCol, 100, 10_000), 0L).toInt)))
    }
    // 每个职业都要写一行（少一行就整份不要，免得删错一行战士变回原版；不加成就留空格子）
    Job.values.filterNot(rows.map(_._1).contains).foreach(j => r.fail(s"$File：缺职业 ${j.label}（不加成也要写一行、格子留空）"))
    r.result(JobTable(rows.toMap))
