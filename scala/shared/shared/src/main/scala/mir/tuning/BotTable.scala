package mir.tuning

import mir.core.Exp
import mir.model.GearTier

/**
 * 一档人机（人机表 bots.tsv 的一行，#1440/#1441）：
 * - siegeWeight：攻沙巴克按档位配人机的底子比例（SiegeRules.weights 再按队伍实力挪一格）；
 * - level：等级；exp：打死给多少经验（实际拿到的，已含倍率，不再乘 rates.tsv 的 exp）；
 * - dropPerTenThousand：身上每件装备死的时候掉的概率（万分之几，不乘爆率倍率、没有 boss 保底）；
 * - hpPotions / mpPotions：带几瓶慢回的血药 / 蓝药，snow：几个一口回的急救药；
 * - talisman / greyPowder / yellowPowder：道士另带的护身符、绿毒药粉、红毒药粉，按次数（#1536 从代码搬进表）。
 * 带的是哪种物品在 bot-tactics.tsv 的 hpPotion、mpPotion、urgentPotion、talisman、greyPowder、yellowPowder（#1580）。
 */
final case class BotTier(
    siegeWeight: Int,
    level: Int,
    exp: Exp,
    dropPerTenThousand: Int,
    hpPotions: Int,
    mpPotions: Int,
    snow: Int,
    talisman: Int,
    greyPowder: Int,
    yellowPowder: Int
)

/** 人机表 bots.tsv：纵轴装备档位（五档都要写），横轴各项数。 */
final case class BotTable(rows: Map[GearTier, BotTier]):
  /** 解码时已保证五档都有 */
  def apply(t: GearTier): BotTier = rows(t)

object BotTable extends TableOf[BotTable]:
  val File = "bots.tsv"
  private val TierCol   = "档位"
  private val SiegeCol  = "攻沙巴克比例"
  private val LevelCol  = "等级"
  private val ExpCol    = "经验"
  private val DropCol   = "每件装备掉率%"
  private val HpCol     = "回血药"
  private val MpCol     = "回魔药"
  private val SnowCol   = "急救药"
  private val TalismanCol = "道士护身符"
  private val GreyCol     = "道士绿毒药粉"
  private val YellowCol   = "道士红毒药粉"
  private val Columns   = Vector(TierCol, SiegeCol, LevelCol, ExpCol, DropCol, HpCol, MpCol, SnowCol, TalismanCol, GreyCol, YellowCol)

  def decode(s: Sheet): Either[List[String], BotTable] =
    val r = Reader()
    if s.dataColumns.toSet != Columns.toSet || s.dataColumns.headOption.forall(_ != TierCol) then
      r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    s.rows.groupBy(_(TierCol)).collect { case (k, rows) if rows.size > 1 => r.fail(s"$File：档位 $k 写了 ${rows.size} 行（第 ${rows.map(_.line).mkString("、")} 行）") }
    def int(row: Sheet.Row, col: String, lo: Long, hi: Long): Int = r.take(Sheet.int(row, File, col, lo, hi), lo).toInt
    val rows = s.rows.flatMap { row =>
      GearTier.values.find(_.label == row(TierCol)) match
        case None =>
          r.fail(s"$File 第 ${row.line} 行：不认识的档位「${row(TierCol)}」（只有${GearTier.values.map(_.label).mkString("、")}）")
          None
        case Some(t) =>
          // 掉率最多一位小数（2.5%），存成万分之几（250）
          val drop = r.take(Sheet.tenths(row, File, DropCol, 0, 100), 0) * 10
          Some(t -> BotTier(
            siegeWeight = int(row, SiegeCol, 0, 100),
            level = int(row, LevelCol, 1, 1000),
            exp = Exp(r.take(Sheet.int(row, File, ExpCol, 0, 1_000_000_000L), 0L)),
            dropPerTenThousand = drop,
            hpPotions = int(row, HpCol, 0, 10_000),
            mpPotions = int(row, MpCol, 0, 10_000),
            snow = int(row, SnowCol, 0, 10_000),
            talisman = int(row, TalismanCol, 0, 100_000),
            greyPowder = int(row, GreyCol, 0, 100_000),
            yellowPowder = int(row, YellowCol, 0, 100_000)
          ))
    }.toMap
    // 每档都要写（少一行就整份不要：攻沙巴克按档位配人机，缺一档就配不出来）
    GearTier.values.filterNot(rows.contains).foreach(t => r.fail(s"$File：缺档位 ${t.label}"))
    if rows.nonEmpty && rows.values.map(_.siegeWeight).sum == 0 then r.fail(s"$File：「$SiegeCol」不能全是 0")
    r.result(BotTable(rows))
