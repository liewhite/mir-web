package mir.world

import mir.core.*
import mir.poker.{Deck, Hand, Move, Outcome, Progress}
import mir.protocol.{PokerChoice, PokerSeatState, PokerSeatView, PokerView, ServerMsg, Tone}
import mir.rules.{Rng, TradeRules}
import mir.tuning.{PokerParams, PokerStake, Tuning}

import scala.collection.mutable

/**
 * 赌桌 NPC 那里的德州扑克（#1774，本服加，用户 12-08 定）：入座、补筹码、离座、轮流说话、超时、一手打完结算。
 * 扑克本身的规矩（发牌、下注、分池、比牌）在 mir.poker.Hand，这里管牌桌和金币：
 *
 * - 一个赌桌 NPC 每一档（poker.tsv）一张桌子，第一个人入座时开桌，空了就收。桌上的人都在这张图上、离 NPC 不远。
 * - 入座：从包里拿带入额的金币换成筹码；牌局进行中入座的占座、旁观，下一手发牌时才进（用户 12-08 15:32）。
 *   桌上有 pokerMinPlayers（3）个有筹码的人才发牌，两手之间隔 pokerGapMs。
 * - 补筹码只能在自己不在打的时候（两手之间、等下一手），补完不超过带入上限；一手里最多押上桌上的筹码（无限注、以带入额封顶）。
 * - 离座、走远、死了、换图、没全押时下线：在打的这一手当场弃牌（已押的留在池里），桌上剩的筹码换回金币；输光了一手打完自动离座。
 *   连着 pokerTimeoutsToStand 次超时也请他离座。
 * - 已全押的人掉线、刷新、切后台被判下线（用户 12-08 16:48 定，#1779）：不弃牌，留在这一手里；这一手打完分到的筹码记成交易所的「待领」
 *   （Due.Credit），他下次上线（在哪张图都行）自动到账。这一手还没打完时同名角色不能再入座。
 * - 换回金币时身上放不下（金币上限）的部分也记成「待领」，不销毁（#1779）；坐在桌上时交易所的钱先不到账（Consignments）。
 * - 抽水只在入座、补筹码时收（poker.tsv「抽水%」，用户 12-08 16:11 定）：另付带入额的这么多，金币直接没了；一手的输赢全在桌上的人之间。
 *
 * 存档（不丢、不多）：筹码不在包里，存档时把「记账筹码」banked 加回金币（Roster.snapshot）；banked 一直等于 chips（这一手开局时的筹码），
 * 只在一手打完、入座、补筹码时改（打完时要求桌上所有人立刻一起存档，同交易成交；入座、补筹码时金币减多少 banked 加多少，存档里的总数不变）。
 * 所以服务端崩溃时坐着的人拿回的是这一手开局时的筹码，这一手作废。这一手里离开的人（#1779）：
 *  - 弃牌离座的当场拿回桌上剩的、存档；押进池里的那部分记一笔押着的「待领」，这一手打完删掉（输掉了），崩溃重启后押着的照常到账（= 退回）；
 *  - 全押掉线的整笔开局筹码记成押着的「待领」，打完改成实际分到的；崩溃重启后同样整笔退回。
 * 正常停服（GameServer.shutdown）先 void：在打的这一手作废，坐着的人回到开局时的筹码，押着的原样放出（退回）。
 */
private[world] final class Casino(w: World, cards: Rng):
  private val tables = mutable.LinkedHashMap.empty[(ActorId, String), Table]
  private val seatOf = mutable.Map.empty[ActorId, Table]

  private def rules = Tuning.current.pokerRules

  /** 存档时要加回金币的筹码（不在桌上为 0） */
  def banked(p: Player): Long = seatOf.get(p.id).flatMap(_.sitter(p)).fold(0L)(_.banked)

  def seated(p: Player): Boolean = seatOf.contains(p.id)

  /** 这个名字还有掉线全押、在等这一手打完的座位（同名角色重新上线后不能再入座） */
  private def pending(name: String): Boolean = tables.values.exists(_.all.exists(s => s.away.isDefined && s.p.charName == name))

  // ---------------- 指令 ----------------

  def sit(p: Player, npc: Npc, stakeName: String, buyIn: Long): Either[String, Unit] =
    for
      st <- Tuning.current.poker(stakeName).toRight(s"没有「$stakeName」这一档桌子")
      _  <- Either.cond(!seated(p), (), "你已经坐在牌桌上了，先离座")
      _  <- Either.cond(!w.trades.dealing(p), (), "交易中不能入座")
      _  <- Either.cond(!pending(p.charName), (), "你上次全押的那一手还没打完，打完再入座")
      // 先查范围再算抽水：带入额是玩家填的，不限范围时 cost 会溢出成负数（#1779）
      _  <- Either.cond(buyIn >= st.minBuyIn && buyIn <= st.maxBuyIn, (), s"带入要在 ${st.minBuyIn} 到 ${st.maxBuyIn} 金币之间")
      _  <- Either.cond(p.gold.value.toLong >= st.cost(buyIn), (), s"金币不够：带入 $buyIn 连抽水 ${st.fee(buyIn)} 要 ${st.cost(buyIn)}，你只有 ${p.gold.value}")
      // 一桌的筹码可能全赢到你手里：换回金币时要放得下（桌子按开桌时的座位数，换表改了座位数的照旧；万一还是放不下，离座时多出的记待领）
      size = tables.get((npc.id, st.name)).fold(st.seats)(_.size)
      _  <- Either.cond(p.gold.value.toLong - st.cost(buyIn) + st.maxBuyIn * size <= TradeRules.GoldMax, (), "你身上的金币太多了，赢了会放不下，先存一些再来")
      t   = tables.getOrElseUpdate((npc.id, st.name), Table(npc, st.name, st.seats))
      seat <- t.freeSeat.toRight(s"${st.name}坐满了（${t.size} 个座位）")
    yield
      p.gold = p.gold - Gold(st.cost(buyIn).toInt)
      t.place(seat, Some(Sitter(p, buyIn)))
      seatOf(p.id) = t
      w.out.selfSound(p, Sounds.money)
      t.events += s"${p.charName}入座，带入 $buyIn、抽水 ${st.fee(buyIn)}"
      w.out.notice(p, s"你在${npc.defn.name}的${st.name}入座，带入 $buyIn 金币的筹码${feeText(st, buyIn)}。${if t.hand.isDefined then "这一手打完后发牌给你。" else ""}", Tone.Good)
      t.dirty = true

  def topUp(p: Player, amount: Long): Either[String, Unit] =
    for
      t  <- seatOf.get(p.id).toRight("你没有坐在牌桌上")
      s  <- t.sitter(p).toRight("你没有坐在牌桌上")
      st <- t.stake.toRight("这一档桌子已经撤了，请离座")
      _  <- Either.cond(!t.inHand(s.seat), (), "这一手打完再补筹码")
      _  <- Either.cond(amount > 0, (), "补多少金币？")
      // 和上限的差比，不用 chips + amount（玩家填超大数会溢出成负数绕过检查，#1779）
      _  <- Either.cond(amount <= st.maxBuyIn - s.chips, (), s"补完不能超过带入上限 ${st.maxBuyIn}（现在桌上 ${s.chips}）")
      _  <- Either.cond(p.gold.value.toLong >= st.cost(amount), (), s"金币不够：补 $amount 连抽水 ${st.fee(amount)} 要 ${st.cost(amount)}，你只有 ${p.gold.value}")
    yield
      p.gold = p.gold - Gold(st.cost(amount).toInt)
      s.chips += amount
      s.banked += amount
      w.out.selfSound(p, Sounds.money)
      t.events += s"${p.charName}补了 $amount 筹码、抽水 ${st.fee(amount)}"
      t.dirty = true

  def act(p: Player, hand: Long, move: Move): Either[String, Unit] =
    for
      t <- seatOf.get(p.id).toRight("你没有坐在牌桌上")
      s <- t.sitter(p).toRight("你没有坐在牌桌上")
      h <- t.hand.filter(_ => t.handNo == hand).toRight("这一手已经过去了")
      r <- h.act(s.seat, move)
    yield
      s.timeouts = 0
      t.progress(r)

  /** 离座（自己点的） */
  def leave(p: Player): Either[String, Unit] =
    Either.cond(seated(p), stand(p, None), "你没有坐在牌桌上")

  /** 换图前：离座，筹码换回金币（这之后的存档里不再记账） */
  def left(p: Player): Unit = if seated(p) then stand(p, None)

  /**
   * 下线前（掉线、刷新、关页面，#1779）：已全押的留在这一手里（away），开局筹码记成押着的待领、这之后的存档不再记账；
   * 没全押、不在打、或没有交易所记不了待领的照 left 离座。
   */
  def dropped(p: Player): Unit =
    seatOf.get(p.id).foreach { t =>
      val stay = for
        s  <- t.sitter(p)
        h  <- t.hand
        x  <- h.seat(s.seat) if x.allIn
        id <- w.exchange.credit(p.charName, s.chips, t.label, held = true)
      yield s.away = Some(id)
      if stay.isDefined then
        seatOf.remove(p.id)
        t.events += s"${p.charName}掉线（已全押，留在这一手里）"
        t.dirty = true
      else stand(p, None)
    }

  /**
   * 正常停服前（GameServer.shutdown，在各人下线之前调，#1779）：在打的这一手作废，坐着的人回到这一手开局时的筹码（chips 本来就是），
   * 这一手里离开的人押着的待领原样放出（退回押进去的），掉线全押的离座。之后下线照常把开局筹码换回金币。
   */
  def void(): Unit = tables.values.foreach(abandon(_, "停服"))

  /**
   * 换 NPC 表时这个 NPC 被拿掉（删了、挪了位置会换成新的一个，#1832）：它的牌桌同停服一样这一手作废，
   * 再让坐着的人都离座、筹码换回金币，桌子撤掉（不然桌子跟着已不在图上的 NPC，走远离座按旧位置算）。
   */
  def closed(npc: Npc): Unit =
    tables.values.filter(_.npc eq npc).toVector.foreach { t =>
      abandon(t, "牌桌撤了")
      t.all.filter(_.away.isEmpty).foreach(s => stand(s.p, Some("牌桌撤了，这一手作废，你回到开局时的筹码、离开了牌桌。")))
      tables.remove((t.npc.id, t.stakeName))
    }

  /** 在打的这一手作废：坐着的人回到开局时的筹码，押着的原样放出，掉线全押的离座；why 记进日志 */
  private def abandon(t: Table, why: String): Unit =
    t.hand.foreach { _ =>
      t.hand = None
      t.events += s"$why，这一手作废，各人回到开局时的筹码"
      t.releaseAll(_.chips)
      w.out.chronicle(Chronicle.PokerHand(t.npc.defn.name, t.stakeName, t.handNo, t.names.map(_ -> 0L), "", t.events.toList))
      t.dirty = true
    }

  private def feeText(st: PokerStake, amount: Long): String =
    if st.fee(amount) > 0 then s"，另付抽水 ${st.fee(amount)}" else ""

  // ---------------- 推进 ----------------

  /** 每次推进：桌上的人走远了、死了、不在图上就离座；到时没说话的替他过牌或弃牌；人够了、隔够了就发下一手；变了的桌子发给桌上的人 */
  def run(): Unit =
    tables.values.toVector.foreach { t =>
      t.all.filter(_.away.isEmpty).foreach { s =>
        val why =
          if !w.present(s.p) then Some("")
          else if s.p.dead then Some("你死了，离开了牌桌。")
          else if s.p.cell.chebyshev(t.npc.cell) > rules(PokerParams.pokerSeatRange) then Some("你走远了，离开了牌桌。")
          else None
        why.foreach(m => stand(s.p, Option.when(m.nonEmpty)(m)))
      }
    }
    tables.values.toVector.foreach { t =>
      t.hand.foreach { h =>
        if w.now >= t.deadline then h.toAct.flatMap(t.at).foreach { s =>
          val check = h.options(s.seat).exists(_.canCheck)
          h.timeout(s.seat).foreach { r =>
            s.timeouts += 1
            t.events += s"${s.p.charName}超时${if check then "自动过牌" else "自动弃牌"}"
            t.progress(r)
            if s.timeouts >= rules(PokerParams.pokerTimeoutsToStand) && seated(s.p) then stand(s.p, Some("你连着几次没说话，已经请你离座。"))
          }
        }
      }
      if t.hand.isEmpty then t.maybeDeal()
      if t.all.isEmpty then tables.remove((t.npc.id, t.stakeName)): Unit
      else if t.dirty then t.sync()
    }

  // ---------------- 内部 ----------------

  /**
   * 离座：在打的这一手当场弃牌（押进池里的记一笔押着的待领，见文件头），桌上剩的筹码换回金币、放不下的记待领；
   * why 给玩家看的原因（没有就是自己点的或已不在图上）
   */
  private def stand(p: Player, why: Option[String]): Unit =
    seatOf.remove(p.id).foreach { t =>
      t.sitter(p).foreach { s =>
        t.hand.filter(_.seat(s.seat).isDefined).foreach { h =>
          // 先记押着的那笔再弃牌：弃牌可能让这一手当场打完，结算时连它一起删掉
          val inPot = s.chips - t.chipsOf(s)
          w.exchange.credit(p.charName, inPot, t.label, held = true).foreach(t.held(_) = inPot)
          t.progress(h.forfeit(s.seat))
        }
        val chips = t.chipsOf(s)
        t.place(s.seat, None)
        if t.hand.exists(_.seat(s.seat).isDefined) || t.start.contains(s.seat) then t.gone(s.seat) = s.p.charName
        t.events += s"${p.charName}离座，带走 $chips"
        val room  = (TradeRules.GoldMax - p.gold.value.toLong).max(0L)
        val kept  = chips.min(room)
        val over  = chips - kept
        p.gold = Gold((p.gold.value.toLong + kept).toInt)
        val owed  = Option.when(over > 0)(w.exchange.credit(p.charName, over, t.label, held = false)).flatten
        if over > 0 && owed.isEmpty then w.out.chronicle(Chronicle.PokerOverflow(p.charName, over))
        if w.present(p) then
          w.out.tell(p, ServerMsg.Poker(None))
          if chips > 0 then w.out.selfSound(p, Sounds.money)
          val rest = if owed.isDefined then s"身上放不下的 $over 记成待领，花掉一些后自动到账。" else ""
          w.out.notice(p, why.getOrElse("你离开了牌桌。") + s"桌上的 $chips 筹码换回了金币。$rest", Tone.System)
          w.out.checkpoint(p)
        t.dirty = true
      }
    }

  /** 一个人在桌上 */
  private final class Sitter(val p: Player, var chips: Long):
    /** 存档时加回金币的筹码：一手打完时才对上 chips */
    var banked: Long   = chips
    var timeouts: Int  = 0
    var seat: Int      = 0
    /** 全押后掉线、留在这一手里（#1779）：押着的待领编号；这时 p 已不在图上、不在 seatOf 里 */
    var away: Option[Long] = None

  private object Sitter:
    def apply(p: Player, chips: Long): Sitter = new Sitter(p, chips)

  /** 一张桌子：NPC、档名、座位 */
  private final class Table(val npc: Npc, val stakeName: String, val size: Int):
    val sitters                  = Array.fill[Option[Sitter]](size)(None)
    var hand: Option[Hand]       = None
    var handNo: Long             = 0
    /** 这一手开局时各座位的筹码（算输赢） */
    var start: Map[Int, Long]    = Map.empty
    /** 这一手里离座了的人（座位 → 名字，日志用） */
    val gone                     = mutable.Map.empty[Int, String]
    var button: Option[Int]      = None
    var deadline: Millis         = Millis(0)
    /** 下一手最早什么时候发 */
    var nextAt: Millis           = w.now
    /** 上一手的结果：亮出的底牌、各人赢了多少、凭什么牌（下一手发牌前一直显示） */
    var shown: Map[Int, List[mir.poker.Card]] = Map.empty
    var won: Map[Int, Long]      = Map.empty
    var wonWith: Map[Int, String] = Map.empty
    var board: Vector[mir.poker.Card] = Vector.empty
    var dirty                    = true
    /** 这一手的经过（日志） */
    val events                   = mutable.ArrayBuffer.empty[String]
    /** 这一手里弃牌离座的人押进池里的：押着的待领编号 → 押了多少（打完删掉，作废时原样放出，#1779） */
    val held                     = mutable.Map.empty[Long, Long]

    /** 待领里写的来历 */
    def label: String = s"${npc.defn.name}德州扑克（$stakeName）"
    /** 这一手开局各座位的名字（日志用；离座了的按离座时记下的） */
    def names: List[String] = start.keys.toList.sorted.map(seat => at(seat).fold(gone.getOrElse(seat, "?"))(_.p.charName))

    /** 这一手结束（打完或作废）：弃牌离座的押着的按 folded 放出，掉线全押的按 away 放出并离座 */
    def releaseAll(away: Sitter => Long, folded: Long => Long = identity): Unit =
      held.foreach((id, amount) => w.exchange.release(id, folded(amount)))
      held.clear()
      all.foreach { s =>
        s.away.foreach { id =>
          w.exchange.release(id, away(s))
          gone(s.seat) = s.p.charName
          place(s.seat, None)
        }
      }

    def stake: Option[PokerStake] = Tuning.current.poker(stakeName)
    def all: Vector[Sitter]       = sitters.toVector.flatten
    def sitter(p: Player): Option[Sitter] = all.find(_.p eq p)
    def at(seat: Int): Option[Sitter]     = sitters.lift(seat).flatten
    /** 空座：这一手里有人弃牌离座的座位要等这一手打完才能坐（不然结算时会把那个座位的结果记到新来的人头上） */
    def freeSeat: Option[Int]     = sitters.indices.find(i => sitters(i).isEmpty && !inHand(i))
    def inHand(seat: Int): Boolean = hand.exists(_.seat(seat).isDefined)
    /** 此刻桌上的筹码：在打的这一手里按这一手的（押出去的不算），不然按记账 */
    def chipsOf(s: Sitter): Long = hand.flatMap(_.seat(s.seat)).fold(s.chips)(_.stack)

    /** 人够了、隔够了就发下一手 */
    def maybeDeal(): Unit =
      val ready = all.filter(_.chips > 0)
      if ready.size >= rules(PokerParams.pokerMinPlayers) && w.now >= nextAt then
        stake.foreach { st =>
          val ids = ready.map(_.seat)
          val btn = button.flatMap(b => ids.find(_ > b)).getOrElse(ids.head)
          button = Some(btn)
          handNo += 1
          start = ready.map(s => s.seat -> s.chips).toMap
          shown = Map.empty
          won = Map.empty
          wonWith = Map.empty
          gone.clear()
          events.clear()
          events += s"盲注 ${st.smallBlind}/${st.bigBlind}，庄家 ${at(btn).fold("")(_.p.charName)}"
          progress(Hand.deal(ready.map(s => s.seat -> s.chips), btn, st.smallBlind, st.bigBlind, Deck.shuffled(using cards)))
        }

    /** 换上这一手的新状态；打完就结算 */
    def progress(r: Progress): Unit =
      dirty = true
      r match
        case Progress.Going(h) =>
          if hand.forall(old => old.toAct != h.toAct || old.street != h.street) then deadline = w.now + rules(PokerParams.pokerActMs)
          hand = Some(h)
          board = h.board
        case Progress.Done(o) => settle(o)

    /** 一手打完：筹码按结果改，记账对上、要求桌上的人一起存档；输光的离座；记日志 */
    private def settle(o: Outcome): Unit =
      hand = None
      board = o.board
      shown = o.shown
      won = o.awards.groupMapReduce(_.seat)(_.amount)(_ + _)
      wonWith = o.awards.flatMap(a => a.hand.map(a.seat -> _.label)).toMap
      nextAt = w.now + rules(PokerParams.pokerGapMs)
      val net = o.net(start)
      val who = start.keys.toList.sorted.zip(names)
      all.foreach { s =>
        o.stacks.get(s.seat).foreach(n => s.chips = n)
        s.banked = s.chips
        if s.away.isEmpty then w.out.checkpoint(s.p)
      }
      // 弃牌离座的押进池里的输掉了；掉线全押的分到多少记多少
      releaseAll(_.chips, _ => 0L)
      w.out.chronicle(Chronicle.PokerHand(npc.defn.name, stakeName, handNo, who.map((seat, n) => n -> net.getOrElse(seat, 0L)), o.board.map(_.label).mkString(" "), events.toList))
      all.filter(_.chips == 0).foreach(s => stand(s.p, Some("你的筹码输光了，离开了牌桌。")))

    /** 桌上每个人看到的样子（各人只看得到自己的底牌） */
    def sync(): Unit =
      dirty = false
      all.filter(_.away.isEmpty).foreach(s => w.out.tell(s.p, ServerMsg.Poker(Some(viewFor(s)))))

    private def viewFor(me: Sitter): PokerView =
      val st = stake
      val seats = all.map { s =>
        val in = hand.flatMap(_.seat(s.seat))
        val state = in match
          case None                => if hand.isDefined then PokerSeatState.Waiting else PokerSeatState.Playing
          case Some(x) if x.folded => PokerSeatState.Folded
          case Some(x) if x.allIn  => PokerSeatState.AllIn
          case Some(_)             => PokerSeatState.Playing
        val cards =
          if s eq me then hand.flatMap(_.holes.get(s.seat)).orElse(shown.get(s.seat)).getOrElse(Nil)
          else shown.getOrElse(s.seat, Nil)
        PokerSeatView(s.seat, s.p.charName, chipsOf(s), in.fold(0L)(_.bet), state, cards, in.flatMap(_.last), won.getOrElse(s.seat, 0L), wonWith.get(s.seat))
      }.toList
      val choice = hand.flatMap(_.options(me.seat)).map(o => PokerChoice(o.call, o.canRaise, o.minRaiseTo, o.maxRaiseTo))
      val enough = all.count(_.chips > 0) >= rules(PokerParams.pokerMinPlayers)
      PokerView(
        stakeName, st.fold(0L)(_.smallBlind), st.fold(0L)(_.bigBlind), st.fold(0L)(_.minBuyIn), st.fold(0L)(_.maxBuyIn), size,
        rules(PokerParams.pokerMinPlayers), me.seat, seats, handNo, hand.isDefined, button, board.toList,
        hand.fold(0L)(_.pot), hand.flatMap(_.toAct), hand.flatMap(_.toAct).map(_ => deadline), choice,
        Option.when(hand.isEmpty && enough)(nextAt), rules(PokerParams.pokerActMs), st.fold(0)(_.feeBasis)
      )

    /** 坐下（登记座位号）或空出一个座位 */
    def place(i: Int, s: Option[Sitter]): Unit =
      s.foreach(_.seat = i)
      sitters(i) = s

