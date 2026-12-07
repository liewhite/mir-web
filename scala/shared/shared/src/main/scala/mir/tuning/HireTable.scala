package mir.tuning

import mir.model.GearTier

/** 一档雇佣兵（雇佣表 hire.tsv 的一行，#1712）：价钱、跟多久（只算主人在线的时间）、各职业用哪档人机，写法见 BotTerms */
type HireTier = BotTerms

/** 雇佣表 hire.tsv：纵轴装备档位，写了哪档就开哪档，至少写一档（读法同 bounty.tsv，见 BotTermsSheet）。 */
final case class HireTable(rows: Map[GearTier, HireTier]):
  /** 这一档的数，没开的档为 None */
  def get(t: GearTier): Option[HireTier] = rows.get(t)
  /** 开了的档，从低到高 */
  def offered: List[(GearTier, HireTier)] = BotTermsSheet.offered(rows)

object HireTable extends TableOf[HireTable]:
  val File = "hire.tsv"

  override def verify(t: Tables, catalog: mir.data.Catalog): List[String] = check(t(this), t.botRanks, t.botTactics)

  def decode(s: Sheet): Either[List[String], HireTable] = BotTermsSheet.decode(File, s).map(HireTable(_))

  /** 各职业用的档在 bot-ranks.tsv 里有、写了等级（雇佣兵不随主人等级）、「一组」只写这一个职业、风格那一列的挑目标是护主（不然它不跟着主人打）。 */
  def check(t: HireTable, ranks: BotRankTable, styles: BotParams.Styles): List[String] =
    BotTermsSheet.check(File, "雇佣兵", BotAim.Bodyguard, t.rows, ranks, styles)

/**
 * 雇佣兵的规矩 hire-rules.tsv（#1712）：键值表（读法见 KeyValueSchema）。规则代码（mir.rules.HireRules）现查
 * `Tuning.current(HireParams)(HireParams.键)`，换表后马上生效（上限改小了已雇的不赶走，只是不能再雇）。
 */
object HireParams extends KeyValueSchema("hire-rules.tsv"):
  /** 一人最多同时几个雇佣兵（用户 12-07 13:31 定 3） */
  val hireMax = int("hireMax", 0, 20)
