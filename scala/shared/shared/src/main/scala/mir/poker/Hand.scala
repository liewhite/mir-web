package mir.poker

import zio.json.*

/** 一轮下注在哪条街：翻牌前、翻牌（3 张公共牌）、转牌（第 4 张）、河牌（第 5 张） */
enum Street(val label: String, val boardSize: Int):
  case Preflop extends Street("翻牌前", 0)
  case Flop    extends Street("翻牌", 3)
  case Turn    extends Street("转牌", 4)
  case River   extends Street("河牌", 5)

object Street:
  given JsonCodec[Street] = mir.core.EnumCodec.byName(values, _.toString)

/** 轮到自己时的动作。Raise 的 to 是这一轮自己总共押到多少（不是再加多少）；没人下注时的「下注」也是 Raise。 */
enum Move:
  case Fold, Check, Call, AllIn
  case Raise(to: Long)

  def label: String = this match
    case Fold     => "弃牌"
    case Check    => "过牌"
    case Call     => "跟注"
    case AllIn    => "全下"
    case Raise(_) => "加注"

object Move:
  given JsonCodec[Move] = DeriveJsonCodec.gen

/**
 * 一个座位在这一手里的样子。stack 桌上还剩的筹码；bet 这一轮押了多少；total 这一手一共押了多少；
 * acted：上一次完整加注以后说过话（说过话的人遇到不够一次完整加注的全下，只能跟或弃，不能再加）。
 */
final case class Seat(id: Int, stack: Long, bet: Long = 0, total: Long = 0, folded: Boolean = false, acted: Boolean = false, last: Option[Move] = None):
  def allIn: Boolean = !folded && stack == 0
  /** 还能说话（没弃牌、还有筹码） */
  def live: Boolean = !folded && stack > 0
  private[poker] def pay(n: Long): Seat = copy(stack = stack - n, bet = bet + n, total = total + n)

/** 轮到的人能做什么：跟注要补多少（0 = 能过牌）；能不能加注、加到多少之间（全下也在里面）。 */
final case class Options(call: Long, canRaise: Boolean, minRaiseTo: Long, maxRaiseTo: Long):
  def canCheck: Boolean = call == 0

/** 一个底池：多少筹码、谁有份争（全下的人只争自己押得起的那几层） */
final case class Pot(amount: Long, eligible: Set[Int])

/** 一个底池分给谁：哪个座位、分到多少、凭什么牌（没摊牌、别人都弃了为空） */
final case class Award(seat: Int, amount: Long, hand: Option[HandValue])

/**
 * 一手打完：每个座位最后剩多少筹码（含分到的、退回的没人跟的那部分）、公共牌、摊牌时亮出的底牌（没摊牌为空）、各池的归属。
 */
final case class Outcome(stacks: Map[Int, Long], board: Vector[Card], shown: Map[Int, List[Card]], awards: List[Award]):
  /** 每个座位这一手净赢多少（输了为负）：拿最后剩的减开局时的 */
  def net(start: Map[Int, Long]): Map[Int, Long] = stacks.map((s, n) => s -> (n - start.getOrElse(s, 0L)))

/** 动作之后：这一手还在打，或打完了 */
enum Progress:
  case Going(hand: Hand)
  case Done(outcome: Outcome)

/**
 * 一手无限注德州扑克（No-Limit Hold'em）的进行状态，不可变：每个动作返回新的状态，打完返回 Outcome。
 * 无限注的「限」只有桌上的筹码：最多押上自己桌上的全部（全下），一手里不能从包里补（带入上下限、补筹码由牌桌管）。
 *
 * 规矩（标准德州）：
 * - 庄家（button）左边小盲、再左大盲；两人时庄家是小盲、翻牌前先说话。筹码不够盲注的押上全部（全下）。
 * - 翻牌前从大盲左边开始说话，之后每条街从庄家左边第一个没弃牌、有筹码的人开始。
 * - 加注至少加上一次的加注额（第一次至少一个大盲）；不够一次完整加注的全下不重新打开下注：已说过话的人只能跟或弃。
 * - 只剩一人没弃牌：他拿走全部，不摊牌。没人能再说话（都全下了或只剩一人有筹码）：直接发完公共牌摊牌。
 * - 摊牌：没人跟的那部分先退回；按每人押的多少分成主池和边池，每个池在有份的人里比最好的 5 张，一样大平分，
 *   分不开的零头从庄家左边起一人一个。
 */
final case class Hand(
    seats: Vector[Seat],
    button: Int,
    bigBlind: Long,
    holes: Map[Int, List[Card]],
    deck: List[Card],
    board: Vector[Card],
    street: Street,
    toAct: Option[Int],
    currentBet: Long,
    /** 这一轮上一次完整加注加了多少（下一次至少加这么多） */
    minRaise: Long
):
  def seat(id: Int): Option[Seat] = seats.find(_.id == id)

  /** 底池里一共多少（含这一轮还没收进池的） */
  def pot: Long = seats.map(_.total).sum

  /** 轮到 id 时能做什么；不是他说话为空 */
  def options(id: Int): Option[Options] =
    seat(id).filter(_ => toAct.contains(id)).map { s =>
      val call   = (currentBet - s.bet).max(0).min(s.stack)
      val most   = s.bet + s.stack
      val raise  = !s.acted && most > currentBet
      Options(call, raise, (currentBet + minRaise).min(most), most)
    }

  /** id 做 move；不轮到他、动作不合规矩给原因 */
  def act(id: Int, move: Move): Either[String, Progress] =
    for
      s <- seat(id).filter(_ => toAct.contains(id)).toRight("还没轮到你")
      o <- options(id).toRight("还没轮到你")
      n <- move match
        case Move.Fold  => Right((s.copy(folded = true), None, move))
        case Move.Check => Either.cond(o.canCheck, (s, None, move), "要跟注才能接着打，不能过牌")
        case Move.Call  => Either.cond(!o.canCheck, (s.pay(o.call), None, if o.call == s.stack then Move.AllIn else move), "没人下注，不用跟，可以过牌")
        case Move.AllIn =>
          // 押上全部也不超过要跟的、或者不许再加：就是跟注（筹码不够跟时跟到全下）
          if s.bet + s.stack <= currentBet || !o.canRaise then Right((s.pay(o.call), None, if o.call == s.stack then Move.AllIn else Move.Call))
          else Right((s.pay(s.stack), Some(s.bet + s.stack), move))
        case Move.Raise(to) =>
          if !o.canRaise then Left("不能再加注了，只能跟注或弃牌")
          else if to > o.maxRaiseTo then Left(s"最多只能押到 ${o.maxRaiseTo}")
          else if to < o.minRaiseTo then Left(s"至少要押到 ${o.minRaiseTo}")
          else Right((s.pay(to - s.bet), Some(to), if to == o.maxRaiseTo then Move.AllIn else move))
    yield
      val (paid, raisedTo, done) = n
      val me = paid.copy(acted = true, last = Some(done))
      val next = raisedTo match
        case Some(to) =>
          val full = to - currentBet >= minRaise
          // 完整加注：别人都要重新说话、也能再加；不够完整加注的全下：说过话的人只能跟或弃
          val others = if full then seats.map(x => if x.id == id then x else x.copy(acted = false)) else seats
          copy(seats = others, currentBet = to, minRaise = if full then to - currentBet else minRaise)
        case None => this
      next.replace(me).advance(id)

  /** id 离桌：当场弃牌（不管轮没轮到他），这一手接着打 */
  def forfeit(id: Int): Progress =
    seat(id).filter(!_.folded) match
      case None => Progress.Going(this)
      case Some(s) =>
        val h = replace(s.copy(folded = true, last = Some(Move.Fold)))
        if toAct.contains(id) then h.advance(id) else h.settleIfOne

  /** 超时：能过牌就过牌，不然弃牌 */
  def timeout(id: Int): Either[String, Progress] =
    options(id).toRight("还没轮到你").flatMap(o => act(id, if o.canCheck then Move.Check else Move.Fold))

  // ---------------- 内部 ----------------

  private def replace(s: Seat): Hand = copy(seats = seats.map(x => if x.id == s.id then s else x))

  private def needsToAct(s: Seat): Boolean = s.live && (!s.acted || s.bet < currentBet)

  /** 从 after 的下一个座位起（绕一圈）第一个满足 p 的 */
  private def nextFrom(after: Int, p: Seat => Boolean): Option[Seat] =
    val (tail, head) = seats.partition(_.id > after)
    (tail ++ head).find(p)

  private def contenders: Vector[Seat] = seats.filterNot(_.folded)

  private def settleIfOne: Progress =
    if contenders.size == 1 then Progress.Done(finish(showdown = false)) else Progress.Going(this)

  /** 刚有人说完话（或弃牌离桌）：只剩一人就结束；还有人要说话就轮到他；这一轮说完了就下一条街 */
  private def advance(after: Int): Progress =
    if contenders.size == 1 then Progress.Done(finish(showdown = false))
    else
      nextFrom(after, needsToAct) match
        case Some(s) => Progress.Going(copy(toAct = Some(s.id)))
        case None    => nextStreet

  /** 下一条街：收起这一轮的注、发公共牌；能说话的不到两人就一直发到河牌摊牌 */
  private def nextStreet: Progress =
    val canBet = contenders.count(_.live)
    Street.values.lift(street.ordinal + 1) match
      case None => Progress.Done(finish(showdown = true))
      case Some(st) =>
        val (cards, rest) = deck.splitAt(st.boardSize - board.size)
        val h = copy(
          seats = seats.map(_.copy(bet = 0, acted = false)),
          board = board ++ cards, deck = rest, street = st, currentBet = 0, minRaise = bigBlind, toAct = None
        )
        if canBet < 2 then h.nextStreet
        else h.nextFrom(button, h.needsToAct).fold(h.nextStreet)(s => Progress.Going(h.copy(toAct = Some(s.id))))

  /** 结算：退回没人跟的部分，分池、比牌、分筹码 */
  private def finish(showdown: Boolean): Outcome =
    val live = contenders.map(_.id).toSet
    val awards =
      if !showdown then contenders.map(s => Award(s.id, pot, None)).toList // 别人都弃了：剩下这一人拿走全部
      else
        val totals = seats.map(s => s.id -> s.total).toMap
        // 押得最多的人（没弃牌）比第二多的多出来的部分没人跟，退回给他（记成他分到的）
        val (refund, paid) = seats.sortBy(-_.total).toList match
          case top :: second :: _ if !top.folded && top.total > second.total =>
            (List(Award(top.id, top.total - second.total, None)), totals.updated(top.id, second.total))
          case _ => (Nil, totals)
        val values = live.map(id => id -> HandEval.best(holes.getOrElse(id, Nil) ++ board)).toMap
        val order  = { val (a, b) = seats.map(_.id).partition(_ > button); a ++ b } // 庄家左边起
        refund ++ Pots.of(paid, live).flatMap { pot =>
          val elig    = if pot.eligible.isEmpty then live else pot.eligible
          val best    = elig.map(values).max
          val winners = order.filter(id => elig(id) && values(id) == best)
          val share   = pot.amount / winners.size
          val odd     = pot.amount % winners.size
          winners.zipWithIndex.map((id, i) => Award(id, share + (if i < odd then 1 else 0), values.get(id)))
        }
    val won    = awards.groupMapReduce(_.seat)(_.amount)(_ + _)
    val stacks = seats.map(s => s.id -> (s.stack + won.getOrElse(s.id, 0L))).toMap
    Outcome(stacks, board, if showdown then holes.filter((id, _) => live(id)) else Map.empty, awards)

object Hand:
  /**
   * 发一手牌：players 是这一手入局的（座位号、桌上筹码，都要有筹码、至少两人），button 庄家座位号（要在 players 里）。
   * 下盲注、每人发两张底牌，轮到大盲左边的人说话（盲注就把大家打成全下的，直接发完摊牌）。
   */
  def deal(players: Vector[(Int, Long)], button: Int, smallBlind: Long, bigBlind: Long, deck: List[Card]): Progress =
    val seats0 = players.sortBy(_._1).map((id, st) => Seat(id, st))
    require(seats0.size >= 2 && seats0.forall(_.stack > 0) && seats0.exists(_.id == button), "一手牌至少两人、都有筹码、庄家在座")
    val after  = (id: Int) => { val (a, b) = seats0.partition(_.id > id); (a ++ b).head.id }
    val (sb, bb) = if seats0.size == 2 then (button, after(button)) else (after(button), after(after(button)))
    def post(ss: Vector[Seat], id: Int, n: Long) = ss.map(s => if s.id == id then s.pay(n.min(s.stack)) else s)
    val seats  = post(post(seats0, sb, smallBlind), bb, bigBlind)
    val (holes, rest) = seats.foldLeft((Map.empty[Int, List[Card]], deck)) { case ((m, d), s) => (m.updated(s.id, d.take(2)), d.drop(2)) }
    val h = Hand(seats, button, bigBlind, holes, rest, Vector.empty, Street.Preflop, None, seats.map(_.bet).max, bigBlind)
    h.nextFrom(bb, h.needsToAct) match
      case Some(s) => Progress.Going(h.copy(toAct = Some(s.id)))
      case None    => h.nextStreet

/** 分池（主池、边池） */
object Pots:
  /**
   * 按每人这一手押的总数分层：每一层是一个池，押到这一层的没弃牌的人有份。
   * 某一层只有弃了牌的人押到（押了又离桌的），这一层并进下面一层的池。
   */
  def of(paid: Map[Int, Long], live: Set[Int]): List[Pot] =
    val levels = paid.values.filter(_ > 0).toList.distinct.sorted
    val layers = levels.zip(0L :: levels).map { (level, prev) =>
      Pot(paid.values.map(c => c.min(level) - c.min(prev)).sum, live.filter(id => paid.getOrElse(id, 0L) >= level))
    }
    layers.foldLeft(List.empty[Pot]) {
      case (p :: rest, l) if l.eligible.isEmpty || l.eligible == p.eligible => p.copy(amount = p.amount + l.amount) :: rest
      case (acc, l)                                                         => l :: acc
    }.reverse match
      // 最底下一层就没人有份（只可能是数据不对）：并进上面一层
      case first :: second :: rest if first.eligible.isEmpty => second.copy(amount = second.amount + first.amount) :: rest
      case pots                                              => pots
