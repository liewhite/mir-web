package mir.tuning

/**
 * 德州扑克的一档桌子（poker.tsv 的一行，#1774）：桌名、盲注、带入上下限（金币）、几个座位、抽水（万分之几，表里写百分数、最多两位小数）。
 * 抽水（用户 12-08 16:11 定）：入座、补筹码时另付带入额的这么多，金币直接没了（不给任何人）；如 2%、带入 200 万要付 204 万。
 */
final case class PokerStake(name: String, smallBlind: Long, bigBlind: Long, minBuyIn: Long, maxBuyIn: Long, seats: Int, feeBasis: Int):
  /** 带入（或补）amount 的筹码要另付的抽水，不足 1 金币进成 1 */
  def fee(amount: Long): Long = ((BigInt(amount) * feeBasis + PokerStake.Basis - 1) / PokerStake.Basis).toLong
  /** 带入 amount 一共要付多少（带入 + 抽水） */
  def cost(amount: Long): Long = amount + fee(amount)
  /** 身上 gold 金币最多能带入多少（不管上下限） */
  def affordable(gold: Long): Long =
    val guess = (BigInt(gold.max(0)) * PokerStake.Basis / (PokerStake.Basis + feeBasis)).toLong
    // 抽水进位，估的数可能差 1：往下找到付得起的，再看多 1 行不行
    val ok = Iterator.iterate(guess)(_ - 1).find(n => n <= 0 || cost(n) <= gold).getOrElse(0L).max(0)
    if cost(ok + 1) <= gold then ok + 1 else ok

object PokerStake:
  /** 抽水按万分之几记 */
  val Basis = 10_000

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
  private val FeeCol   = "抽水%"
  private val Columns  = Vector(NameCol, SmallCol, BigCol, MinCol, MaxCol, SeatsCol, FeeCol)
  /** 抽水最多写到这么多（%） */
  private val MaxFeePct = 50.0
  /** 座位数上下限：牌桌界面最多摆 MaxSeats 个座位 */
  val MinSeats = 2
  val MaxSeats = 6
  /** 带入上限 × 座位数要放得进身上金币（一桌的筹码可能全到一个人手里） */
  private val GoldMax = Int.MaxValue.toLong // 表里的盲注、买入的上界（身上金币上限是 rates.tsv goldMax，入座时另查 Purse.max）

  /**
   * 最多几档（#2104）：赌桌对话框 9 行（客户端 MerchantPanel.MaxLines）减开场白最多占的（MerchantService.Poker.greetingLines）
   * 再减「离开」一行；一档一个按钮，热换多加一档会溢出对话框
   */
  val MaxStakes: Int = 9 - mir.data.MerchantService.Poker.greetingLines - 1

  def decode(s: Sheet): Either[List[String], PokerTable] =
    val r = Reader()
    if s.dataColumns != Columns then
      r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    if s.rows.isEmpty then r.fail(s"$File：至少写一档")
    if s.rows.size > MaxStakes then r.fail(s"$File：最多写 $MaxStakes 档（赌桌对话框放不下更多桌子按钮），现在 ${s.rows.size} 档")
    val stakes = s.rows.map { row =>
      val name  = row(NameCol)
      if name.isEmpty || name.exists(_.isWhitespace) then r.fail(s"$File 第 ${row.line} 行：「$NameCol」要写一个名字（不带空格）")
      val seats = r.take(Sheet.int(row, File, SeatsCol, MinSeats, MaxSeats), MinSeats.toLong).toInt
      val small = r.take(Sheet.int(row, File, SmallCol, 1, GoldMax), 1L)
      val big   = r.take(Sheet.int(row, File, BigCol, 1, GoldMax), 1L)
      val lo    = r.take(Sheet.int(row, File, MinCol, 1, GoldMax), 1L)
      val hi    = r.take(Sheet.int(row, File, MaxCol, 1, GoldMax / seats), 1L)
      val fee   = r.take(Sheet.hundredths(row, File, FeeCol, 0, MaxFeePct), 0)
      if small > big then r.fail(s"$File 第 ${row.line} 行：小盲（$small）不能比大盲（$big）大")
      if lo < big then r.fail(s"$File 第 ${row.line} 行：最少带入（$lo）至少要一个大盲（$big）")
      if lo > hi then r.fail(s"$File 第 ${row.line} 行：最少带入（$lo）不能比最多带入（$hi）多")
      PokerStake(name, small, big, lo, hi, seats, fee)
    }
    stakes.groupBy(_.name).collect { case (n, xs) if xs.size > 1 => r.fail(s"$File：桌名「$n」写了 ${xs.size} 行") }
    r.result(PokerTable(stakes))

  /**
   * 开局最少人数不能比座位多（不然这档永远开不了局）；离桌距离不能比 NPC 对话距离近（#1779：不然站在能点 NPC 入座的地方，下一步就算走远被请离座）。
   */
  override def verify(t: Tables, catalog: mir.data.Catalog): List[String] =
    val need  = t(PokerParams)(PokerParams.pokerMinPlayers)
    val seats = t(PokerTable).stakes.toList.collect { case st if st.seats < need => s"$File：「${st.name}」只有 ${st.seats} 个座位，比 ${PokerParams.File} 的开局最少人数 $need 少" }
    val range = t(PokerParams)(PokerParams.pokerSeatRange)
    val talk  = t(PaceParams)(PaceParams.npcRange)
    seats ++ Option.when(range < talk)(s"${PokerParams.File}：离桌距离 pokerSeatRange（$range）不能比 ${PaceParams.File} 的 NPC 对话距离 npcRange（$talk）小").toList

  /** 线上换表不许删、改名已有的档（#1779）：开着的桌子按档名查盲注、上下限，档没了坐着的人只能离座、桌子发不了牌 */
  override def swapErrors(current: Tables, next: Tables): List[String] =
    current(PokerTable).stakes.map(_.name).filter(n => next(PokerTable)(n).isEmpty).toList
      .map(n => s"$File：线上换表不能删掉或改名桌子「$n」（开着的桌子认这个名字），要改先发版")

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
