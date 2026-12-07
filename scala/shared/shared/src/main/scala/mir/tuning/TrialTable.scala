package mir.tuning

import mir.core.Gold
import mir.model.{GearTier, Job}

/**
 * 一档试炼（试炼房表 trial.tsv 的一行，#1515）：
 * - fee：门票里的金币；
 * - pieces：门票里要交几件本档装备（#1522 起进表，原为代码常量 5）；
 * - limitMs：限时；
 * - foes：挑战者挑的对手职业 → 人机档表 bot-ranks.tsv 的哪一档（名号，#1626；12-04 #1658 按职业拆开）。
 *   对手的装备、带的药符、经验、身上装备掉率照那一档，另掉的（祝福油、高一档装备）在 bot-drops.tsv，等级和挑战者同级。
 */
final case class TrialTier(fee: Gold, pieces: Int, limitMs: Long, foes: Map[Job, String]):
  /** 挑了 job 职业的对手时用哪一档人机（解码时已保证三个职业都有） */
  def foe(job: Job): String = foes(job)

/**
 * 试炼房表 trial.tsv：纵轴装备档位，横轴各项数。写了哪档就开哪档（#1705 星王单独成档后不再是每档都有试炼房，
 * 星王档没写就不开），至少写一档。
 */
final case class TrialTable(rows: Map[GearTier, TrialTier]):
  /** 这一档的数，没开试炼房的档为 None */
  def get(t: GearTier): Option[TrialTier] = rows.get(t)
  /** 开了试炼房的档，从低到高 */
  def offered: List[GearTier] = GearTier.values.toList.filter(rows.contains)

object TrialTable extends TableOf[TrialTable]:
  val File = "trial.tsv"

  override def verify(t: Tables, catalog: mir.data.Catalog): List[String] = check(t.trials, t.botRanks, t.botTactics)
  private val TierCol    = "档位"
  private val FeeCol     = "门票金币"
  private val PiecesCol  = "门票装备件数"
  private val LimitCol   = "限时分钟"
  /** 「战士对手」「法师对手」「道士对手」 */
  private def foeCol(j: Job): String = s"${j.label}对手"
  private val Columns    = Vector(TierCol, FeeCol, PiecesCol, LimitCol) ++ Job.values.map(foeCol)

  def decode(s: Sheet): Either[List[String], TrialTable] =
    val r = Reader()
    if s.dataColumns.toSet != Columns.toSet || s.dataColumns.headOption.forall(_ != TierCol) then
      r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    s.rows.groupBy(_(TierCol)).collect { case (k, rows) if rows.size > 1 => r.fail(s"$File：档位 $k 写了 ${rows.size} 行（第 ${rows.map(_.line).mkString("、")} 行）") }
    val rows = s.rows.flatMap { row =>
      GearTier.values.find(_.label == row(TierCol)) match
        case None =>
          r.fail(s"$File 第 ${row.line} 行：不认识的档位「${row(TierCol)}」（只有${GearTier.values.map(_.label).mkString("、")}）")
          None
        case Some(t) =>
          Job.values.map(foeCol).filter(row(_).isEmpty).foreach(c => r.fail(s"$File 第 ${row.line} 行：「$c」是空的"))
          Some(t -> TrialTier(
            fee = Gold(r.take(Sheet.int(row, File, FeeCol, 0, 100_000_000L), 0L).toInt),
            // 至少 1 件；上限 40 = 包裹格数（多了谁都凑不齐）
            pieces = r.take(Sheet.int(row, File, PiecesCol, 1, 40), 1L).toInt,
            limitMs = r.take(Sheet.int(row, File, LimitCol, 1, 120), 1L) * 60_000L,
            foes = Job.values.map(j => j -> row(foeCol(j))).toMap
          ))
    }.toMap
    if rows.isEmpty then r.fail(s"$File：至少写一档")
    r.result(TrialTable(rows))

  /**
   * 各职业的对手在 bot-ranks.tsv 里有、等级空着（和挑战者同级，用户 12-01 #1519）、「一组」只写这一个职业（#1658）、
   * 风格那一列的挑目标是守点警戒（#1737）。
   */
  def check(t: TrialTable, ranks: BotRankTable, styles: BotParams.Styles): List[String] =
    for
      (tier, row) <- t.rows.toList.sortBy(_._1.ordinal)
      job         <- Job.values.toList
      err <- ranks(row.foe(job)) match
        case None => List(s"$File：${tier.label}档的${foeCol(job)}「${row.foe(job)}」${BotRankTable.File} 里没有")
        case Some(rk) =>
          Option.when(rk.level.isDefined)(s"$File：${tier.label}档的${foeCol(job)}「${rk.key}」在 ${BotRankTable.File} 里等级要空着（和挑战者同级）").toList ++
            Option.when(rk.jobs != List(job))(s"$File：${tier.label}档的${foeCol(job)}「${rk.key}」在 ${BotRankTable.File} 的「一组」要只写一个${job.label}") ++
            BotTermsSheet.aimError(s"$File：${tier.label}档的${foeCol(job)}「${rk.key}」", "试炼房对手", rk, BotAim.Sentry, styles)
    yield err
