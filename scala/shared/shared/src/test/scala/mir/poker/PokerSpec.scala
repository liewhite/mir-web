package mir.poker

import mir.rules.Rng
import zio.test.*

/** 德州扑克的规矩（#1774）：比牌（牌型、踢脚、A 当 1 的顺子）、分池（边池、平分、零头）、下注流程（盲注、说话顺序、最小加注、不完整全下、超时、离桌弃牌）、筹码守恒。 */
object PokerSpec extends ZIOSpecDefault:
  private val ranks = "23456789TJQKA"
  private val suits = "shdc"
  /** 「As」「Td」「9h」→ 牌 */
  private def c(s: String): Card =
    val r = Rank.fromOrdinal(ranks.indexOf(s(0)))
    val u = s(1) match
      case 's' => Suit.Spades
      case 'h' => Suit.Hearts
      case 'd' => Suit.Diamonds
      case _   => Suit.Clubs
    Card(r, u)
  private def cs(s: String): List[Card] = s.split(" ").toList.filter(_.nonEmpty).map(c)
  private def v(s: String): HandValue = HandEval.best(cs(s))
  private val ord = summon[Ordering[HandValue]]

  /** 按座位顺序每人两张底牌，再五张公共牌，其余随便（不重复） */
  private def deck(holes: List[String], board: String): List[Card] =
    val fixed = holes.flatMap(cs) ++ cs(board)
    fixed ++ Card.deck.filterNot(fixed.contains)

  private def going(p: Progress): Hand = p match
    case Progress.Going(h) => h
    case Progress.Done(o)  => throw new AssertionError(s"这一手已经结束：$o")
  private def done(p: Progress): Outcome = p match
    case Progress.Done(o)  => o
    case Progress.Going(h) => throw new AssertionError(s"这一手还没结束，轮到 ${h.toAct}")
  private def act(h: Hand, id: Int, m: Move): Progress = h.act(id, m).fold(e => throw new AssertionError(s"$id $m：$e"), identity)

  def spec = suite("德州扑克（#1774）")(
    test("牌型从小到大，皇家同花顺、A-2-3-4-5 顺子、两个三条算葫芦") {
      val order = List(
        "2s 7h 9d Jc Kd 3c 4h", "2s 2h 9d Jc Kd 3c 4h", "2s 2h 9d 9c Kd 3c 4h", "2s 2h 2d 9c Kd 3c 4h", "As 2h 3d 4c 5d Jc Kh",
        "2h 7h 9h Jh Kh 3c 4c", "2s 2h 2d 9c 9d 3c 4h", "2s 2h 2d 2c Kd 3c 4h", "5h 6h 7h 8h 9h 2c 2d", "Th Jh Qh Kh Ah 2c 2d"
      ).map(v)
      assertTrue(
        order.map(_.category) == Category.values.toList :+ Category.StraightFlush,
        order.sliding(2).forall { case List(a, b) => ord.lt(a, b); case _ => true },
        v("As 2h 3d 4c 5d Jc Kh").ranks == List(5),
        v("Th Jh Qh Kh Ah 2c 2d").label == "皇家同花顺",
        v("2s 2h 2d 9c 9d 9h 4h") == HandValue(Category.FullHouse, List(9, 2)),
        v("2s 2h 9d 9c Kd Kc 4h") == HandValue(Category.TwoPair, List(13, 9, 4)),
        v("2s 2h 9d 9c Kd Kc 4h").label == "两对 K、9"
      )
    },
    test("同牌型比踢脚；一样大算平") {
      assertTrue(
        ord.gt(v("As Ad Kc 7h 3d 2c 9s"), v("Ah Ac Qc Jh 9d 2s 3s")),
        ord.equiv(v("As Kd 2c 2h 7d 8c 9s"), v("Ah Kc 2d 2s 7s 8h 9d")),
        ord.gt(v("2h 7h 9h Jh Ah"), v("Kh Qh Jh 9h 7h")),
        ord.lt(v("As 2h 3d 4c 5d"), v("2h 3d 4c 5d 6s"))
      )
    },
    test("七张牌直接算的结果和 21 种五张组合里最大的一样（随机 3000 手）") {
      given Rng = Rng.seeded(1774)
      val bad = (1 to 3000).iterator.map { _ =>
        val seven = Deck.shuffled.take(7)
        val brute = seven.combinations(5).map(HandEval.best).max(using ord)
        (seven, HandEval.best(seven), brute)
      }.find((_, a, b) => !ord.equiv(a, b))
      assertTrue(bad.isEmpty)
    },
    test("分池：三人押的不一样多，分成主池和两个边池；弃了牌的人押的钱留在池里") {
      val pots = Pots.of(Map(0 -> 100L, 1 -> 300L, 2 -> 500L, 3 -> 200L), live = Set(0, 1, 2))
      assertTrue(pots == List(Pot(400, Set(0, 1, 2)), Pot(500, Set(1, 2)), Pot(200, Set(2))))
    },
    test("三人局：庄家左边小盲、再左大盲，大盲左边（庄家）先说话；都跟到底比牌，最大的拿走") {
      val h0 = going(Hand.deal(Vector(0 -> 1000L, 1 -> 1000L, 2 -> 1000L), button = 0, 5, 10, deck(List("As Ad", "Kc Kd", "2c 7h"), "3s 8d 9c Jh 4c")))
      val h1 = going(act(h0, 0, Move.Call))
      val h2 = going(act(h1, 1, Move.Call))
      // 大盲还能加注（没人加过注时他也要说一次话）
      val opt = h2.options(2).get
      val h3  = going(act(h2, 2, Move.Check))
      // 翻牌起从庄家左边（小盲）先说
      val flop = (1 to 3).foldLeft(h3) { (h, _) => going(act(h, h.toAct.get, Move.Check)) }
      val turn = (1 to 3).foldLeft(flop) { (h, _) => going(act(h, h.toAct.get, Move.Check)) }
      val rv1  = going(act(turn, 1, Move.Check))
      val rv2  = going(act(rv1, 2, Move.Check))
      val o    = done(act(rv2, 0, Move.Check))
      assertTrue(
        h0.seat(1).get.bet == 5, h0.seat(2).get.bet == 10, h0.toAct.contains(0),
        opt.canCheck, opt.canRaise, opt.minRaiseTo == 20,
        h3.street == Street.Flop, h3.toAct.contains(1), h3.board.size == 3,
        flop.street == Street.Turn, turn.street == Street.River,
        o.stacks == Map(0 -> 1020L, 1 -> 990L, 2 -> 990L),
        o.awards.map(a => (a.seat, a.amount)) == List(0 -> 30L),
        o.shown.keySet == Set(0, 1, 2)
      )
    },
    test("两人局：庄家是小盲、翻牌前先说，翻牌后后说；别人都弃了不亮牌") {
      val h0 = going(Hand.deal(Vector(3 -> 500L, 5 -> 500L), button = 5, 5, 10, Deck.shuffled(using Rng.seeded(3))))
      val h1 = going(act(h0, 5, Move.Call))
      val h2 = going(act(h1, 3, Move.Check))
      val o  = done(act(going(act(h2, 3, Move.Raise(30))), 5, Move.Fold))
      assertTrue(h0.seat(5).get.bet == 5, h0.toAct.contains(5), h2.toAct.contains(3), o.stacks == Map(3 -> 510L, 5 -> 490L), o.shown.isEmpty)
    },
    test("加注至少加上一次的加注额；不够完整加注的全下不让说过话的人再加") {
      val h0 = going(Hand.deal(Vector(0 -> 1000L, 1 -> 1000L, 2 -> 65L), button = 0, 5, 10, Deck.shuffled(using Rng.seeded(5))))
      val tooSmall = h0.act(0, Move.Raise(15))
      val h1 = going(act(h0, 0, Move.Raise(40)))       // 加了 30
      val h2 = going(act(h1, 1, Move.Call))
      val h3 = going(act(h2, 2, Move.AllIn))           // 全下到 65：只多 25，不够一次完整加注
      val o0 = h3.options(0).get
      assertTrue(
        tooSmall.isLeft, h1.options(1).get.minRaiseTo == 70,
        h3.currentBet == 65, !o0.canRaise, o0.call == 25, h3.act(0, Move.Raise(200)).isLeft
      )
    },
    test("短码全下后边池只让押得起的人争：小筹码赢了只拿主池") {
      // 座位 2 只有 100，拿最大的牌（AA）；0（KK）、1（QQ）各 1000 全下：2 拿主池 300，0 拿边池 1800
      val d  = deck(List("Kc Kd", "Qc Qd", "As Ad"), "2s 7d 9c Jh 4c")
      val h0 = going(Hand.deal(Vector(0 -> 1000L, 1 -> 1000L, 2 -> 100L), button = 0, 5, 10, d))
      val h1 = going(act(h0, 0, Move.AllIn))
      val h2 = going(act(h1, 1, Move.AllIn))
      val o  = done(act(h2, 2, Move.AllIn))
      assertTrue(o.stacks == Map(0 -> 1800L, 1 -> 0L, 2 -> 300L), o.board.size == 5, o.stacks.values.sum == 2100L)
    },
    test("一样大平分，分不开的零头从庄家左边起一人一个") {
      val d  = deck(List("2c 3d", "2d 3c", "4h 5h"), "As Ks Qs Js Ts")
      val h0 = going(Hand.deal(Vector(0 -> 101L, 1 -> 101L, 2 -> 101L), button = 2, 5, 10, d))
      // 0 小盲 1 大盲，2 先说：都全下，三人都是桌面皇家同花顺，303 三人平分各 101
      val o  = done(act(going(act(going(act(h0, 2, Move.AllIn)), 0, Move.AllIn)), 1, Move.AllIn))
      val d2 = deck(List("2c 3d", "2d 3c", "4h 5h"), "As Ks Qs Js 9d")
      val g0 = going(Hand.deal(Vector(0 -> 50L, 1 -> 50L, 2 -> 51L), button = 2, 5, 10, d2))
      // 三人都是 A-K-Q-J-9 高牌：平分 150，2 多押的 1 没人跟、退回
      val o2 = done(act(going(act(going(act(g0, 2, Move.AllIn)), 0, Move.AllIn)), 1, Move.AllIn))
      // 零头：庄家 2 只有 3 全下，0、1 一样大（一对 9）。主池 9 两人分，零头给庄家左边的 0（5、4）；边池 14 各 7
      val d3 = deck(List("9c 2d", "9d 2c", "3h 4h"), "As Ks 9h 8c 7d")
      var p3 = act(going(act(going(Hand.deal(Vector(0 -> 100L, 1 -> 100L, 2 -> 3L), button = 2, 5, 10, d3)), 2, Move.AllIn)), 0, Move.Call)
      while p3.isInstanceOf[Progress.Going] do p3 = act(going(p3), going(p3).toAct.get, Move.Check)
      assertTrue(o.stacks == Map(0 -> 101L, 1 -> 101L, 2 -> 101L), o2.stacks == Map(0 -> 50L, 1 -> 50L, 2 -> 51L), done(p3).stacks == Map(0 -> 102L, 1 -> 101L, 2 -> 0L))
    },
    test("离桌当场弃牌：轮没轮到他都行，剩一人就结束；超时能过牌就过牌、不然弃牌") {
      val h0 = going(Hand.deal(Vector(0 -> 1000L, 1 -> 1000L, 2 -> 1000L), button = 0, 5, 10, Deck.shuffled(using Rng.seeded(9))))
      val h1 = h0.forfeit(2) // 大盲不在说话也能离桌
      val h2 = going(h1)
      val o  = done(h2.timeout(0).toOption.get) // 庄家要跟 10 才能接着打：超时弃牌，只剩小盲
      assertTrue(h2.seat(2).get.folded, h2.toAct.contains(0), o.stacks == Map(0 -> 1000L, 1 -> 1010L, 2 -> 990L))
    },
    test("随机乱打 2000 手：筹码总数不变、没人变成负数、每手都打得完") {
      val rng = Rng.seeded(42)
      val bad = (1 to 2000).iterator.flatMap { i =>
        val n      = 2 + rng.random(5)
        val stacks = Vector.tabulate(n)(s => s * 2 -> (1L + rng.random(500)))
        var p      = Hand.deal(stacks, stacks(rng.random(n))._1, 5, 10, Deck.shuffled(using rng))
        var steps  = 0
        while p.isInstanceOf[Progress.Going] && steps < 500 do
          val h  = going(p)
          val id = h.toAct.get
          val o  = h.options(id).get
          val moves = List(Move.Fold, Move.Check, Move.Call, Move.AllIn, Move.Raise(o.minRaiseTo), Move.Raise((o.minRaiseTo + o.maxRaiseTo) / 2))
          p = moves.drop(rng.random(moves.size)).iterator.map(h.act(id, _)).collectFirst { case Right(x) => x }.getOrElse(h.timeout(id).toOption.get)
          if rng.random(40) == 0 then p = p match
            case Progress.Going(hh) => hh.forfeit(hh.seats(rng.random(hh.seats.size)).id)
            case d                  => d
          steps += 1
        p match
          case Progress.Done(o) if o.stacks.values.sum == stacks.map(_._2).sum && o.stacks.values.forall(_ >= 0) => None
          case other => Some(s"第 $i 手：$other")
      }.nextOption()
      assertTrue(bad.isEmpty)
    }
  )
