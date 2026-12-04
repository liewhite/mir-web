package mir.tuning

import mir.core.{Exp, Gold, ItemName}
import mir.model.GearTier

/**
 * 一档试炼（试炼房表 trial.tsv 的一行，#1515）：
 * - fee：门票里的金币；
 * - pieces：门票里要交几件本档装备（#1522 起进表，原为代码常量 5）；
 * - prize：打赢必得的东西；
 * - upgradePerMille：打赢后另得一件高一档装备的机会（千分之几）；
 * - exp：打赢时挑战者拿到的经验（实际拿到的，不乘倍率；0 不给，#1658）；
 * - limitMs：限时；
 * - foe：对手是人机档表 bot-ranks.tsv 的哪一档（名号，#1626；装备、带的药符照那一档，等级和挑战者同级）。
 */
final case class TrialTier(fee: Gold, pieces: Int, prize: ItemName, upgradePerMille: Int, exp: Exp, limitMs: Long, foe: String)

/** 试炼房表 trial.tsv：纵轴装备档位（五档都要写），横轴各项数。 */
final case class TrialTable(rows: Map[GearTier, TrialTier]):
  /** 解码时已保证五档都有 */
  def apply(t: GearTier): TrialTier = rows(t)

object TrialTable extends TableOf[TrialTable]:
  val File = "trial.tsv"

  override def verify(t: Tables, catalog: mir.data.Catalog): List[String] = check(t.trials, t.items, t.botRanks)
  private val TierCol    = "档位"
  private val FeeCol     = "门票金币"
  private val PiecesCol  = "门票装备件数"
  private val PrizeCol   = "必掉"
  private val UpgradeCol = "高一档装备掉率%"
  private val ExpCol     = "经验"
  private val LimitCol   = "限时分钟"
  private val FoeCol     = "对手"
  private val Columns    = Vector(TierCol, FeeCol, PiecesCol, PrizeCol, UpgradeCol, ExpCol, LimitCol, FoeCol)

  def decode(s: Sheet): Either[List[String], TrialTable] =
    val r = Reader()
    if s.dataColumns.toSet != Columns.toSet || s.dataColumns.headOption.forall(_ != TierCol) then
      r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    s.rows.groupBy(_(TierCol)).collect { case (k, rows) if rows.size > 1 => r.fail(s"$File：档位 $k 写了 ${rows.size} 行（第 ${rows.map(_.line).mkString("、")} 行）") }
    val top = GearTier.values.last
    val rows = s.rows.flatMap { row =>
      GearTier.values.find(_.label == row(TierCol)) match
        case None =>
          r.fail(s"$File 第 ${row.line} 行：不认识的档位「${row(TierCol)}」（只有${GearTier.values.map(_.label).mkString("、")}）")
          None
        case Some(t) =>
          List(PrizeCol, FoeCol).filter(row(_).isEmpty).foreach(c => r.fail(s"$File 第 ${row.line} 行：「$c」是空的"))
          // 掉率最多一位小数（12.5%），存成千分之几（125）
          val upgrade = r.take(Sheet.tenths(row, File, UpgradeCol, 0, 100), 0)
          if t == top && upgrade != 0 then r.fail(s"$File 第 ${row.line} 行：${t.label}档没有更高一档的装备，「$UpgradeCol」只能写 0")
          Some(t -> TrialTier(
            fee = Gold(r.take(Sheet.int(row, File, FeeCol, 0, 100_000_000L), 0L).toInt),
            // 至少 1 件；上限 40 = 包裹格数（多了谁都凑不齐）
            pieces = r.take(Sheet.int(row, File, PiecesCol, 1, 40), 1L).toInt,
            prize = ItemName(row(PrizeCol)),
            upgradePerMille = upgrade,
            exp = Exp(r.take(Sheet.int(row, File, ExpCol, 0, 2_000_000_000L), 0L)),
            limitMs = r.take(Sheet.int(row, File, LimitCol, 1, 120), 1L) * 60_000L,
            foe = row(FoeCol)
          ))
    }.toMap
    GearTier.values.filterNot(rows.contains).foreach(t => r.fail(s"$File：缺档位 ${t.label}"))
    r.result(TrialTable(rows))

  /**
   * 必掉的东西在物品表里有；对手在 bot-ranks.tsv 里有、等级空着（和挑战者同级，用户 12-01 #1519）、
   * 「一组」写了三个职业（挑战者在试炼使者那里挑对手的职业）。
   */
  def check(t: TrialTable, items: ItemTable, ranks: BotRankTable): List[String] =
    t.rows.toList.sortBy(_._1.ordinal).flatMap { (tier, row) =>
      val prize = Option.when(items.item(row.prize).isEmpty)(s"$File：${tier.label}档的必掉「${row.prize.value}」在物品表 ${ItemTable.File} 里没有")
      val foe = ranks(row.foe) match
        case None => List(s"$File：${tier.label}档的对手「${row.foe}」${BotRankTable.File} 里没有")
        case Some(rk) =>
          Option.when(rk.level.isDefined)(s"$File：${tier.label}档的对手「${rk.key}」在 ${BotRankTable.File} 里等级要空着（和挑战者同级）").toList ++
            Option.when(rk.jobs.toSet != mir.model.Job.values.toSet)(s"$File：${tier.label}档的对手「${rk.key}」在 ${BotRankTable.File} 的「一组」要写全三个职业（挑战者挑对手职业）").toList
      prize.toList ++ foe
    }
