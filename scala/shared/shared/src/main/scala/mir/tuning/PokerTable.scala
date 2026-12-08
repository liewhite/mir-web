package mir.tuning

/** 德州扑克的一档桌子（poker.tsv 的一行，#1774）：桌名、盲注、带入上下限（金币）、几个座位 */
final case class PokerStake(name: String, smallBlind: Long, bigBlind: Long, minBuyIn: Long, maxBuyIn: Long, seats: Int)

/**
 * 德州扑克桌子档位表 poker.tsv（#1774，用户 12-08 定）：一行一档，每个赌桌 NPC 都开这几档桌子。
 * 下注是无限注，但每手最多押上自己桌上的筹码；筹码只能在入座时和两手之间从包里补，补完不超过带入上限。
 * 规矩在 mir/poker（牌、比牌、下注、分池）和 mir/world/Casino.scala（入座离座、金币进出），时限等在 poker-rules.tsv。
 */
final case class PokerTable(stakes: Vector[PokerStake]):
  def apply(name: String): Option[PokerStake] = stakes.find(_.name == name)

object PokerTable extends TableOf[PokerTable]:
  val File = "poker.tsv"
  private val NameCol  = "桌名"
  private val SmallCol = "小盲"
  private val BigCol   = "大盲"
  private val MinCol   = "最少带入"
  private val MaxCol   = "最多带入"
  private val SeatsCol = "座位"
  private val Columns  = Vector(NameCol, SmallCol, BigCol, MinCol, MaxCol, SeatsCol)
  /** 座位数上下限：牌桌界面最多摆 MaxSeats 个座位 */
  val MinSeats = 2
  val MaxSeats = 6
  /** 带入上限 × 座位数要放得进身上金币（一桌的筹码可能全到一个人手里） */
  private val GoldMax = Int.MaxValue.toLong // 金币是 Int（同 TradeRules.GoldMax；tuning 不引用 rules）

  def decode(s: Sheet): Either[List[String], PokerTable] =
    val r = Reader()
    if s.dataColumns != Columns then
      r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    if s.rows.isEmpty then r.fail(s"$File：至少写一档")
    val stakes = s.rows.map { row =>
      val name  = row(NameCol)
      if name.isEmpty || name.exists(_.isWhitespace) then r.fail(s"$File 第 ${row.line} 行：「$NameCol」要写一个名字（不带空格）")
      val seats = r.take(Sheet.int(row, File, SeatsCol, MinSeats, MaxSeats), MinSeats.toLong).toInt
      val small = r.take(Sheet.int(row, File, SmallCol, 1, GoldMax), 1L)
      val big   = r.take(Sheet.int(row, File, BigCol, 1, GoldMax), 1L)
      val lo    = r.take(Sheet.int(row, File, MinCol, 1, GoldMax), 1L)
      val hi    = r.take(Sheet.int(row, File, MaxCol, 1, GoldMax / seats), 1L)
      if small > big then r.fail(s"$File 第 ${row.line} 行：小盲（$small）不能比大盲（$big）大")
      if lo < big then r.fail(s"$File 第 ${row.line} 行：最少带入（$lo）至少要一个大盲（$big）")
      if lo > hi then r.fail(s"$File 第 ${row.line} 行：最少带入（$lo）不能比最多带入（$hi）多")
      PokerStake(name, small, big, lo, hi, seats)
    }
    stakes.groupBy(_.name).collect { case (n, xs) if xs.size > 1 => r.fail(s"$File：桌名「$n」写了 ${xs.size} 行") }
    r.result(PokerTable(stakes))

  /** 开局最少人数不能比座位多（不然这档永远开不了局） */
  override def verify(t: Tables, catalog: mir.data.Catalog): List[String] =
    val need = t(PokerParams)(PokerParams.pokerMinPlayers)
    t(PokerTable).stakes.toList.collect { case st if st.seats < need => s"$File：「${st.name}」只有 ${st.seats} 个座位，比 ${PokerParams.File} 的开局最少人数 $need 少" }

/**
 * 德州扑克的规矩 poker-rules.tsv（#1774）：键值表（读法见 KeyValueSchema）。牌桌（mir.world.Casino）现查，换表后下一手起生效。
 */
object PokerParams extends KeyValueSchema("poker-rules.tsv"):
  /** 桌上至少几个人（有筹码的）才发牌；不够就等（用户 12-08 定 3 人） */
  val pokerMinPlayers = int("pokerMinPlayers", 2, PokerTable.MaxSeats)
  /** 轮到谁说话，最多等多久（毫秒）；到时能过牌就过牌，不然弃牌 */
  val pokerActMs = long("pokerActMs", 5_000, 120_000)
  /** 一手打完亮牌、报输赢后，隔多久发下一手（毫秒） */
  val pokerGapMs = long("pokerGapMs", 1_000, 60_000)
  /** 连着几次超时没说话就请他离座（筹码换回金币） */
  val pokerTimeoutsToStand = int("pokerTimeoutsToStand", 1, 20)
  /** 入座后离赌桌 NPC 超过这么多格就算离桌（筹码换回金币） */
  val pokerSeatRange = int("pokerSeatRange", 1, 30)
