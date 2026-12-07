package mir.tuning

import mir.model.GearTier

/** 一档赏金猎人（悬赏表 bounty.tsv 的一行，#1723）：一个猎人的价钱、追多久（只算目标在线的时间）、各职业用哪档人机，写法见 BotTerms */
type BountyTier = BotTerms

/** 悬赏表 bounty.tsv（#1723）：纵轴装备档位，写了哪档就开哪档，至少写一档（读法同 hire.tsv，见 BotTermsSheet）。 */
final case class BountyTable(rows: Map[GearTier, BountyTier]):
  /** 这一档的数，没开的档为 None */
  def get(t: GearTier): Option[BountyTier] = rows.get(t)
  /** 开了的档，从低到高 */
  def offered: List[(GearTier, BountyTier)] = BotTermsSheet.offered(rows)

object BountyTable extends TableOf[BountyTable]:
  val File = "bounty.tsv"

  override def verify(t: Tables, catalog: mir.data.Catalog): List[String] = check(t(this), t.botRanks, t.botTactics)

  def decode(s: Sheet): Either[List[String], BountyTable] = BotTermsSheet.decode(File, s).map(BountyTable(_))

  /** 各职业用的档在 bot-ranks.tsv 里有、写了等级、「一组」只写这一个职业、风格那一列的挑目标是追杀（不然它不追目标）。 */
  def check(t: BountyTable, ranks: BotRankTable, styles: BotParams.Styles): List[String] =
    BotTermsSheet.check(File, "赏金猎人", BotAim.Hunt, t.rows, ranks, styles)

/**
 * 悬赏的规矩 bounty-rules.tsv（#1723）：键值表（读法见 KeyValueSchema）。规则代码（mir.rules.BountyRules、mir.social.BountyBoard、
 * mir.world.Bots）现查，换表后马上生效（上限改小了已下的单不撤，只是不能再下）。
 */
object BountyParams extends KeyValueSchema("bounty-rules.tsv"):
  /** 一个目标身上同时最多几个赏金猎人（各份悬赏加起来，还没追上来的也算） */
  val bountyMaxOnTarget = int("bountyMaxOnTarget", 1, 30)
  /** 一份悬赏最多雇几个猎人 */
  val bountyMaxPerOrder = int("bountyMaxPerOrder", 1, 10)
  /** 一个雇主同时最多挂几份悬赏 */
  val bountyMaxOrders = int("bountyMaxOrders", 1, 20)
  /** 目标至少几级才能被悬赏 */
  val bountyMinLevel = int("bountyMinLevel", 1, 100)
  /** 猎人追上来时刷在离目标几格（含）到 bountyArriveMax 格的地方（安全区外） */
  val bountyArriveMin = int("bountyArriveMin", 1, 50)
  val bountyArriveMax = int("bountyArriveMax", 1, 50)
  /** 目标进了一张图（上线、换图、刚被悬赏）后过这么久（毫秒）猎人追上来 */
  val bountyCatchUpMs = long("bountyCatchUpMs", 0, 600_000)
  /** 公告板上列最近几条结果 */
  val bountyHistory = int("bountyHistory", 0, 100)

  ascending(bountyArriveMin, bountyArriveMax)
