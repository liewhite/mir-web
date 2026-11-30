package mir.tuning

import mir.model.PetBreed

/**
 * 宝宝一项属性（血、攻击、防御魔防）的成长（千分数，免得算出 1.5400000001 这种尾数）：
 * basePermille 数据表底数打几折，scPermille 每点主人道术上限加多少（不封顶）。
 */
final case class StatGrowth(basePermille: Int, scPermille: Int):
  def base: Double                = basePermille / 1000.0
  def scBoost(scMax: Int): Double = (1000 + math.max(scMax, 0) * scPermille) / 1000.0
  /** 技能说明用：每点道术加的百分数（「1.8」） */
  def scPctText: String = StatGrowth.pct(scPermille)
  /** 技能说明用：底数折扣（「0.85」），不打折为 None */
  def baseText: Option[String] = Option.when(basePermille != 1000)(StatGrowth.ratio(basePermille))

object StatGrowth:
  private def plain(d: BigDecimal): String = d.bigDecimal.stripTrailingZeros.toPlainString
  def pct(permille: Int): String   = plain(BigDecimal(permille) / 10)
  def ratio(permille: Int): String = plain(BigDecimal(permille) / 1000)

/** 召唤宝宝的成长：levelPermille 每级技能加血、攻多少；血、攻击、防御魔防（guard）各一份底数折扣和道术加成。 */
final case class SummonGrowth(levelPermille: Int, hp: StatGrowth, attack: StatGrowth, guard: StatGrowth):
  def levelBoost(level: Int): Double = (1000 + level * levelPermille) / 1000.0

/** 宝宝成长表 pets.tsv：纵轴品种（三种都要写），横轴成长；每种一份，按品种取不会落空。 */
final case class PetTable(skeleton: SummonGrowth, shinsu: SummonGrowth, whiteTiger: SummonGrowth):
  def apply(b: PetBreed): SummonGrowth = b match
    case PetBreed.Skeleton   => skeleton
    case PetBreed.Shinsu     => shinsu
    case PetBreed.WhiteTiger => whiteTiger

object PetTable:
  val File = "pets.tsv"
  private val BreedCol   = "宝宝"
  private val LevelCol   = "每级技能加血攻%"
  private val HpBase     = "血底数%"
  private val HpSc       = "血每点道术%"
  private val AtkBase    = "攻击底数%"
  private val AtkSc      = "攻击每点道术%"
  private val GuardBase  = "防御魔防底数%"
  private val GuardSc    = "防御魔防每点道术%"
  private val Columns    = Vector(BreedCol, LevelCol, HpBase, HpSc, AtkBase, AtkSc, GuardBase, GuardSc)

  def decode(s: Sheet): Either[List[String], PetTable] =
    val r = Reader()
    if s.dataColumns != Columns then
      r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    s.rows.groupBy(_(BreedCol)).collect { case (k, rows) if rows.size > 1 => r.fail(s"$File：宝宝 $k 写了 ${rows.size} 行（第 ${rows.map(_.line).mkString("、")} 行）") }
    // 百分数最多一位小数，存成千分数
    def permille(row: Sheet.Row, col: String, lo: Double, hi: Double): Int =
      val v = Sheet.decimal(row, File, col, lo, hi).flatMap { pct =>
        val k = math.round(pct * 10)
        Either.cond(math.abs(pct * 10 - k) < 1e-6, k.toInt, s"$File 第 ${row.line} 行「$col」：$pct 最多写一位小数")
      }
      r.take(v, 0)
    def stat(row: Sheet.Row, base: String, sc: String) = StatGrowth(permille(row, base, 10, 500), permille(row, sc, 0, 20))
    val rows = s.rows.flatMap { row =>
      PetBreed.values.find(_.label == row(BreedCol)) match
        case None =>
          r.fail(s"$File 第 ${row.line} 行：不认识的宝宝「${row(BreedCol)}」（只有${PetBreed.values.map(_.label).mkString("、")}）")
          None
        case Some(b) =>
          Some(b -> SummonGrowth(permille(row, LevelCol, 0, 200), stat(row, HpBase, HpSc), stat(row, AtkBase, AtkSc), stat(row, GuardBase, GuardSc)))
    }.toMap
    PetBreed.values.filterNot(rows.contains).foreach(b => r.fail(s"$File：缺宝宝 ${b.label}"))
    r.result(PetTable(rows(PetBreed.Skeleton), rows(PetBreed.Shinsu), rows(PetBreed.WhiteTiger)))
