package mir.tuning

import mir.core.Gold
import mir.model.{GearTier, Job}

/**
 * 一档雇佣兵（雇佣表 hire.tsv 的一行，#1712）：
 * - price：雇一个的金币（按档收、不分职业，药符包在里面）；
 * - termMs：雇一次跟多久（只算主人在线的时间）；
 * - ranks：挑的职业 → 人机档表 bot-ranks.tsv 的哪一档（名号）。等级、装备、药符、打法风格照那一档。
 */
final case class HireTier(price: Gold, termMs: Long, ranks: Map[Job, String]):
  /** 挑了 job 职业时用哪一档人机（解码时已保证三个职业都有） */
  def rank(job: Job): String = ranks(job)

/** 雇佣表 hire.tsv：纵轴装备档位，写了哪档就开哪档，至少写一档。 */
final case class HireTable(rows: Map[GearTier, HireTier]):
  /** 这一档的数，没开的档为 None */
  def get(t: GearTier): Option[HireTier] = rows.get(t)
  /** 开了的档，从低到高 */
  def offered: List[(GearTier, HireTier)] = GearTier.values.toList.flatMap(t => rows.get(t).map(t -> _))

object HireTable extends TableOf[HireTable]:
  val File = "hire.tsv"

  override def verify(t: Tables, catalog: mir.data.Catalog): List[String] = check(t(this), t.botRanks, t.botTactics)

  private val TierCol  = "档位"
  private val PriceCol = "价钱"
  private val TermCol  = "分钟"
  private val Columns  = Vector(TierCol, PriceCol, TermCol) ++ Job.values.map(_.label)

  def decode(s: Sheet): Either[List[String], HireTable] =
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
          Job.values.map(_.label).filter(row(_).isEmpty).foreach(c => r.fail(s"$File 第 ${row.line} 行：「$c」是空的"))
          Some(t -> HireTier(
            // 金币是 Int（身上金币的上限）
            price = Gold(r.take(Sheet.int(row, File, PriceCol, 0, Int.MaxValue.toLong), 0L).toInt),
            // 至少 1 分钟，最多一天
            termMs = r.take(Sheet.int(row, File, TermCol, 1, 1440), 1L) * 60_000L,
            ranks = Job.values.map(j => j -> row(j.label)).toMap
          ))
    }.toMap
    if rows.isEmpty then r.fail(s"$File：至少写一档")
    r.result(HireTable(rows))

  /**
   * 各职业用的档在 bot-ranks.tsv 里有、写了等级（雇佣兵不随主人等级）、「一组」只写这一个职业、
   * 风格那一列的挑目标是护主（不然它不跟着主人打）。
   */
  def check(t: HireTable, ranks: BotRankTable, styles: BotParams.Styles): List[String] =
    for
      (tier, row) <- t.rows.toList.sortBy(_._1.ordinal)
      job         <- Job.values.toList
      where        = s"$File：${tier.label}档的${job.label}「${row.rank(job)}」"
      err <- ranks(row.rank(job)) match
        case None => List(s"${where}${BotRankTable.File} 里没有")
        case Some(rk) =>
          Option.when(rk.level.isEmpty)(s"${where}在 ${BotRankTable.File} 里要写等级").toList ++
            Option.when(rk.jobs != List(job))(s"${where}在 ${BotRankTable.File} 的「一组」要只写一个${job.label}") ++
            styles(rk.style).map(_(BotParams.targeting)).filter(_ != BotAim.Bodyguard)
              .map(a => s"${where}的风格「${rk.style}」挑目标是「${a.label}」，雇佣兵要「${BotAim.Bodyguard.label}」")
    yield err

/**
 * 雇佣兵的规矩 hire-rules.tsv（#1712）：键值表（读法见 KeyValueSchema）。规则代码（mir.rules.HireRules）现查
 * `Tuning.current(HireParams)(HireParams.键)`，换表后马上生效（上限改小了已雇的不赶走，只是不能再雇）。
 */
object HireParams extends KeyValueSchema("hire-rules.tsv"):
  /** 一人最多同时几个雇佣兵（用户 12-07 13:31 定 3） */
  val hireMax = int("hireMax", 0, 20)
