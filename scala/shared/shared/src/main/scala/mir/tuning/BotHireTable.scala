package mir.tuning

import mir.core.{Gold, Minutes}
import mir.data.Catalog
import mir.model.GearTier

/**
 * 花钱叫人机的用途（人机雇佣表 bot-hire.tsv「用途」，#1743 由 hire.tsv、bounty.tsv 并成一张）：
 *  - Hire 雇佣兵（#1712）：跟着雇主护主，有主人（owned），死了谁也不给、身上不掉东西；
 *  - Bounty 赏金猎人（#1723）：追杀悬赏的目标，没主人，死了照档表给打死它的人经验、掉东西（悬赏档写 0）。
 * 各自的规矩（上限、几个、多远追上来）在 hire-rules.tsv、bounty-rules.tsv，规则在 mir.rules.HireRules、BountyRules。
 */
enum PaidUse(val label: String, val owned: Boolean):
  case Hire   extends PaidUse("雇佣兵", true)
  case Bounty extends PaidUse("赏金猎人", false)

/**
 * 一档价目（人机雇佣表 bot-hire.tsv 的一行）：
 * - price：一个人机的金币（按档收、不分职业，药符包在里面）；雇佣兵是 hire-rules.tsv 的 hirePriceMinutes 那么久的单价（#1744 起按时长收；用户 12-10 #1891 定按 3 小时），赏金猎人是一份（term 那么久）的价；
 * - term：价钱管多久。雇佣兵是 PerSpan（时长雇的时候在 hire-rules.tsv 的 hireTerms 里挑，总价 = 单价 × 雇的分钟 ÷ hirePriceMinutes，#1744、#1891），
 *   赏金猎人是一份追多久的毫秒数（只算目标在线的时间）；
 * - rank：人机档表 bot-ranks.tsv 的哪一档（名号；一档三个职业任雇主挑）。等级、装备、药符、打法风格照那一档。
 */
final case class BotTerms[+T](price: Gold, term: T, rank: String)

/** 雇佣兵价目的「管多久」：价钱是 hire-rules.tsv 的 hirePriceMinutes 那么久的单价，时长雇时挑（#1744、#1891） */
case object PerSpan

/** 一种用途按档位开的价目：写了哪档就开哪档 */
final case class BotTermsRows[+T](rows: Map[GearTier, BotTerms[T]]):
  /** 这一档的数，没开的档为 None */
  def get(t: GearTier): Option[BotTerms[T]] = rows.get(t)
  /** 开了的档，从低到高 */
  def offered: List[(GearTier, BotTerms[T])] = GearTier.values.toList.flatMap(t => rows.get(t).map(t -> _))

/** 人机雇佣表 bot-hire.tsv：用途 × 档位一行，每种用途至少写一档。hire 雇佣兵（按时长的单价），bounty 赏金猎人（一份的价和追多久，毫秒）。 */
final case class BotHireTable(hire: BotTermsRows[PerSpan.type], bounty: BotTermsRows[Long]):
  /** 这种用途各档引用的人机档（校验用） */
  def ranks(u: PaidUse): List[(GearTier, String)] = u match
    case PaidUse.Hire   => hire.offered.map((t, r) => t -> r.rank)
    case PaidUse.Bounty => bounty.offered.map((t, r) => t -> r.rank)

object BotHireTable extends TableOf[BotHireTable]:
  val File = "bot-hire.tsv"
  private val UseCol   = "用途"
  private val TierCol  = "档位"
  private val PriceCol = "价钱"
  private[mir] val TermCol = "分钟"
  private val RankCol  = "人机"
  val Columns: Vector[String] = Vector(UseCol, TierCol, PriceCol, TermCol, RankCol)

  def decode(s: Sheet): Either[List[String], BotHireTable] =
    val r = Reader()
    if s.dataColumns != Columns then r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    s.rows.groupBy(row => (row(UseCol), row(TierCol))).collect {
      case ((u, t), rows) if rows.size > 1 => r.fail(s"$File：${u}的${t}档写了 ${rows.size} 行（第 ${rows.map(_.line).mkString("、")} 行）")
    }
    type HireRow   = (GearTier, BotTerms[PerSpan.type])
    type BountyRow = (GearTier, BotTerms[Long])
    val rows = s.rows.flatMap { row =>
      val at = s"$File 第 ${row.line} 行"
      val parsed: Either[String, Either[HireRow, BountyRow]] = for
        use  <- PaidUse.values.find(_.label == row(UseCol)).toRight(s"$at：不认识的用途「${row(UseCol)}」（只有${PaidUse.values.map(_.label).mkString("、")}）")
        tier <- GearTier.values.find(_.label == row(TierCol)).toRight(s"$at：不认识的档位「${row(TierCol)}」（只有${GearTier.values.map(_.label).mkString("、")}）")
        // 金币是 Int（身上金币的上限）
        price <- Sheet.int(row, File, PriceCol, 0, Int.MaxValue.toLong).map(p => Gold(p.toInt))
        rank  <- Either.cond(row(RankCol).nonEmpty, row(RankCol), s"$at：「$RankCol」是空的")
        // 「分钟」：雇佣兵空着（价钱管多久在 hire-rules.tsv 的 hirePriceMinutes，时长雇时挑，#1744、#1891），赏金猎人写 1～1440（最多一天）
        terms <- use match
          case PaidUse.Hire =>
            Either.cond(row(TermCol).isEmpty, Left(tier -> BotTerms(price, PerSpan, rank)),
              s"$at：雇佣兵的「$TermCol」要空着（价钱管多久在 hire-rules.tsv 的 hirePriceMinutes，时长雇的时候在 hireTerms 里挑，#1744、#1891）")
          case PaidUse.Bounty => Sheet.int(row, File, TermCol, 1, 1440).map(m => Right(tier -> BotTerms(price, Minutes.ms(m), rank)))
      yield terms
      parsed.fold(e => { r.fail(e); None }, Some(_))
    }
    val (hire, bounty) = rows.partitionMap(identity)
    List(PaidUse.Hire -> hire, PaidUse.Bounty -> bounty).collect { case (u, m) if m.isEmpty => r.fail(s"$File：${u.label}至少写一档") }
    r.result(BotHireTable(BotTermsRows(hire.toMap), BotTermsRows(bounty.toMap)))

  override def verify(t: Tables, catalog: Catalog): List[String] = check(t(this), t.botRanks)

  /** 引用的档在 bot-ranks.tsv 里有、写了等级（不随谁的等级）、一个人三个职业任挑；雇佣兵（有主人）的档经验掉率要空着，赏金猎人的要写 */
  def check(t: BotHireTable, ranks: BotRankTable): List[String] =
    for
      use          <- PaidUse.values.toList
      (tier, rank) <- t.ranks(use)
      where         = s"$File：${use.label}的${tier.label}档「$rank」"
      err <- ranks(rank) match
        case None     => List(s"$where${BotRankTable.File} 里没有")
        case Some(rk) => BotRankTable.demand(where, rk, level = true, pickable = true, spoils = !use.owned)
    yield err
