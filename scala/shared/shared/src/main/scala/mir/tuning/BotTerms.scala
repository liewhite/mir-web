package mir.tuning

import mir.core.Gold
import mir.model.{GearTier, Job}

/**
 * 按档花钱叫人机的一档价目（雇佣表 hire.tsv #1712、悬赏表 bounty.tsv #1723 的一行，两张表同一写法）：
 * - price：一个人机的金币（按档收、不分职业，药符包在里面）；
 * - termMs：一次多久（只算在线的时间：雇佣兵算主人的，赏金猎人算目标的）；
 * - ranks：挑的职业 → 人机档表 bot-ranks.tsv 的哪一档（名号）。等级、装备、药符、打法风格照那一档。
 */
final case class BotTerms(price: Gold, termMs: Long, ranks: Map[Job, String]):
  /** 挑了 job 职业时用哪一档人机（解码时已保证三个职业都有） */
  def rank(job: Job): String = ranks(job)

/** 按档位开的价目表（hire.tsv、bounty.tsv 解出来的样子）：写了哪档就开哪档 */
trait BotTermsRows:
  def rows: Map[GearTier, BotTerms]
  /** 这一档的数，没开的档为 None */
  def get(t: GearTier): Option[BotTerms] = rows.get(t)
  /** 开了的档，从低到高 */
  def offered: List[(GearTier, BotTerms)] = BotTermsSheet.offered(rows)

/**
 * 「档位 × 价钱、分钟、战士、法师、道士」这种表的读法和跨表校验（hire.tsv、bounty.tsv 共用）：纵轴装备档位，写了哪档就开哪档，至少写一档。
 * 校验：各职业用的档在 bot-ranks.tsv 里有、写了等级（不随谁的等级）、「一组」只写这一个职业、风格那一列的挑目标是 aim。
 */
object BotTermsSheet:
  private val TierCol  = "档位"
  private val PriceCol = "价钱"
  private[mir] val TermCol = "分钟"
  private val Columns  = Vector(TierCol, PriceCol, TermCol) ++ Job.values.map(_.label)

  def decode(file: String, s: Sheet): Either[List[String], Map[GearTier, BotTerms]] =
    val r = Reader()
    if s.dataColumns.toSet != Columns.toSet || s.dataColumns.headOption.forall(_ != TierCol) then
      r.fail(s"$file：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    s.rows.groupBy(_(TierCol)).collect { case (k, rows) if rows.size > 1 => r.fail(s"$file：档位 $k 写了 ${rows.size} 行（第 ${rows.map(_.line).mkString("、")} 行）") }
    val rows = s.rows.flatMap { row =>
      GearTier.values.find(_.label == row(TierCol)) match
        case None =>
          r.fail(s"$file 第 ${row.line} 行：不认识的档位「${row(TierCol)}」（只有${GearTier.values.map(_.label).mkString("、")}）")
          None
        case Some(t) =>
          Job.values.map(_.label).filter(row(_).isEmpty).foreach(c => r.fail(s"$file 第 ${row.line} 行：「$c」是空的"))
          Some(t -> BotTerms(
            // 金币是 Int（身上金币的上限）
            price = Gold(r.take(Sheet.int(row, file, PriceCol, 0, Int.MaxValue.toLong), 0L).toInt),
            // 至少 1 分钟，最多一天
            termMs = r.take(Sheet.int(row, file, TermCol, 1, 1440), 1L) * 60_000L,
            ranks = Job.values.map(j => j -> row(j.label)).toMap
          ))
    }.toMap
    if rows.isEmpty then r.fail(s"$file：至少写一档")
    r.result(rows)

  /** 开了的档，从低到高 */
  def offered(rows: Map[GearTier, BotTerms]): List[(GearTier, BotTerms)] = GearTier.values.toList.flatMap(t => rows.get(t).map(t -> _))

  /** who：给人看的叫法（「雇佣兵」「赏金猎人」） */
  def check(file: String, who: String, aim: BotAim, rows: Map[GearTier, BotTerms], ranks: BotRankTable, styles: BotParams.Styles): List[String] =
    for
      (tier, row) <- rows.toList.sortBy(_._1.ordinal)
      job         <- Job.values.toList
      where        = s"$file：${tier.label}档的${job.label}「${row.rank(job)}」"
      err <- ranks(row.rank(job)) match
        case None => List(s"${where}${BotRankTable.File} 里没有")
        case Some(rk) =>
          Option.when(rk.level.isEmpty)(s"${where}在 ${BotRankTable.File} 里要写等级").toList ++
            Option.when(rk.jobs != List(job))(s"${where}在 ${BotRankTable.File} 的「一组」要只写一个${job.label}") ++
            aimError(where, who, rk, aim, styles)
    yield err

  /**
   * 这档风格那一列的挑目标要是 aim：雇佣兵要护主、赏金猎人要追杀、站点和试炼房要守点警戒（#1737：组层和策略不是任意配都成立，
   * 护主没主人挑不到目标、追杀没目标只打打自己的、守点警戒跟着主人时警戒圈是 0）。where 写在前面说是哪一格，who 是给人看的叫法。
   */
  def aimError(where: String, who: String, rk: BotRank, aim: BotAim, styles: BotParams.Styles): Option[String] =
    styles(rk.style).map(_(BotParams.targeting)).filter(_ != aim)
      .map(a => s"${where}的风格「${rk.style}」挑目标是「${a.label}」，${who}要「${aim.label}」")
