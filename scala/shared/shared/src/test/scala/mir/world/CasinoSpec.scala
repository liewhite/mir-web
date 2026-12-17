package mir.world

import mir.core.*
import mir.data.*
import mir.model.*
import mir.poker.Move
import mir.protocol.*
import mir.rules.{Purse, Rng, SafeZone}
import mir.social.ExchangeBoard
import mir.terrain.Terrain
import mir.testkit.TestFiles
import mir.tuning.{Builtin, PokerParams, PokerTable, Tables, Tuning}
import zio.test.*

/**
 * 德州扑克的牌桌（#1774）：盟重那一排 NPC 里有「拉斯维加斯」；入座扣金币、存档里金币总数不变；凑够 3 人才发牌；牌局中入座等下一手；
 * 说话、超时、连着超时离座；补筹码只在不打的时候、不超过上限；离座、走远、下线、换图筹码换回金币；一手打完桌上的人一起存档、日志记输赢；
 * 入座、补筹码另付 2% 抽水（用户 12-08 16:11），之后牌局里金币总数不变。
 * #1779：填超大数不溢出；全押掉线留在这一手里、分到的记待领；弃牌离座押进去的停服作废时退回；坐着时交易所的钱不到账；离座放不下的记待领。
 */
object CasinoSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog = Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)
  private val Mengzhong = MapId("3")

  private final class Sim:
    val md    = catalog.map(Mengzhong).get
    /** 交易所（待领记在这里，#1779） */
    val board = ExchangeBoard()
    val w     = World(catalog, md, Terrain.open(md.width, md.height), Rng.seeded(7), UidSource.counter(1_000_000), Millis(0), exchange = board)
    val npc   = w.actorsNow.collectFirst { case n: Npc if n.defn.service == MerchantService.Poker => n }.get
    val got   = scala.collection.mutable.Map.empty[String, Vector[ServerMsg]].withDefaultValue(Vector.empty)
    var saved = Set.empty[String]
    var log   = Vector.empty[Chronicle]
    var gone  = Vector.empty[Departure]

    def flush(): Unit =
      val names = w.players.map(p => p.id -> p.charName).toMap
      val out   = w.flush()
      out.messages.foreach((id, ms) => names.get(id).foreach(n => got(n) = got(n) ++ ms))
      saved = saved ++ out.checkpoints.flatMap(names.get)
      log = log ++ out.chronicle
      gone = gone ++ out.departures

    def run(ms: Long): Unit = (0L until ms by 50L).foreach { _ => w.tick(w.now + 50); flush() }

    def cmd(p: Player, c: GameCmd): Option[String] =
      got(p.charName) = Vector.empty
      w.handle(p.id, c)
      w.tick(w.now)
      flush()
      got(p.charName).collectFirst { case ServerMsg.Refused(why, _) => why }

    def join(name: String, gold: Int = 1_000_000, dx: Int = 0): Player =
      val d = CharacterData.newbie(catalog, name, Job.Warrior, Sex.Male, UidSource.counter(name.hashCode.abs.toLong * 1000))
      val p = w.player(w.join(d.copy(place = Place(w.mapId, Cell(npc.cell.x + dx, npc.cell.y + 1))))).get
      p.gold = Gold(gold)
      p

    def sit(p: Player, buyIn: Long = 50_000, stake: String = "小桌"): Option[String] = cmd(p, GameCmd.PokerSit(npc.id, stake, buyIn))
    def view(p: Player): Option[PokerView] = got(p.charName).reverseIterator.collectFirst { case ServerMsg.Poker(v) => v }.flatten
    /** 存档里的金币（身上 + 桌上记账） */
    def worth(p: Player): Long = w.snapshot(p.id).get.gold.value.toLong
    /** 待领的金币（含押着的：holds 看得到，dues 看不到） */
    def owed(name: String): Long = board.dues(name).map(_.gold).sum
    /** 这一手轮到谁 */
    def toAct(ps: Seq[Player]): Option[Player] =
      ps.flatMap(view).headOption.flatMap(_.toAct).flatMap(seat => ps.find(p => view(p).exists(_.you == seat)))

  def spec = suite("德州扑克牌桌（#1774）")(
    test("盟重那一排 NPC 里有拉斯维加斯，站在安全区里够得着它；表的校验：开局人数不能比座位多") {
      val tables = catalog.merchants.filter(_.service == MerchantService.Poker)
      val f      = Builtin.files
      val bad    = Tables.load(f.updated(PokerParams.File, f(PokerParams.File).replace("pokerMinPlayers\t3\t", "pokerMinPlayers\t6\t"))
        .updated(PokerTable.File, f(PokerTable.File).replace("\t6\t2\t", "\t4\t2\t")), catalog)
      assertTrue(
        tables.map(m => (m.map, m.name, m.at)) == List((Mengzhong, "拉斯维加斯", Cell(339, 341))),
        tables.forall(m => (-mir.rules.Pace.NpcRange to mir.rules.Pace.NpcRange).exists(dx => (-mir.rules.Pace.NpcRange to mir.rules.Pace.NpcRange).exists(dy => SafeZone.covers(m.map, Cell(m.x + dx, m.y + dy))))),
        Tuning.current.pokerRules(PokerParams.pokerMinPlayers) == 3,
        bad.left.exists(_.exists(_.contains("开局最少人数")))
      )
    },
    test("入座扣金币换筹码，存档里金币总数不变；带入不在范围、金币不够、离得远都拒绝；不够 3 人不发牌") {
      val s = Sim()
      val a = s.join("甲")
      val b = s.join("乙", dx = 1)
      val far = s.join("远", dx = 9)
      val poor = s.join("穷", gold = 10_000, dx = -1)
      val tooMuch = s.sit(a, 1)
      val ok      = s.sit(a)
      s.sit(b)
      s.run(2000)
      val v = s.view(a)
      assertTrue(
        tooMuch.exists(_.contains("带入要在")), ok.isEmpty,
        a.gold == Gold(949_000), s.worth(a) == 999_000L, // 带入 5 万另付 2% 抽水 1000，抽的没了
        s.sit(far).contains("离得太远了"), s.sit(poor, 20_000).exists(_.contains("金币不够")),
        s.sit(a).exists(_.contains("已经坐在")),
        v.exists(v => !v.playing && v.sitters.size == 2 && v.nextAt.isEmpty && v.minPlayers == 3)
      )
    },
    test("第 3 个人入座就发牌：盲注、各看到自己的两张底牌、看不到别人的；牌局中第 4 个人入座等下一手") {
      val s = Sim()
      val ps = List("甲", "乙", "丙").zipWithIndex.map((n, i) => s.join(n, dx = i))
      ps.foreach(s.sit(_))
      s.run(100)
      val d = s.join("丁", dx = 3)
      s.sit(d)
      s.run(100)
      val v  = s.view(ps.head).get
      val vd = s.view(d).get
      assertTrue(
        v.playing, v.hand == 1L, v.pot == 1500L,
        v.me.exists(_.cards.size == 2), v.sitters.filterNot(_.seat == v.you).forall(_.cards.isEmpty),
        vd.me.exists(m => m.state == PokerSeatState.Waiting && m.cards.isEmpty),
        v.toAct.isDefined && v.deadline.isDefined
      )
    },
    test("一手打完：赢的拿走底池，桌上的人一起存档、日志记各人净输赢；金币总数不变；隔几秒发下一手，等着的人也发到牌") {
      val s  = Sim()
      val ps = List("甲", "乙", "丙").zipWithIndex.map((n, i) => s.join(n, dx = i))
      ps.foreach(s.sit(_))
      s.run(100)
      val d = s.join("丁", dx = 3)
      s.sit(d)
      val all    = ps :+ d
      val before = all.map(s.worth).sum
      s.saved = Set.empty
      // 轮到谁谁弃牌，直到剩一人
      def toAct = s.view(ps.head).flatMap(_.toAct).flatMap(seat => all.find(p => s.view(p).exists(_.you == seat)))
      val hand  = s.view(ps.head).get.hand
      toAct.foreach(p => s.cmd(p, GameCmd.PokerAct(hand, Move.Fold)))
      toAct.foreach(p => s.cmd(p, GameCmd.PokerAct(hand, Move.Fold)))
      s.run(100)
      val after = s.view(ps.head).get
      val logged = s.log.collect { case c: Chronicle.PokerHand => c }
      s.run(Tuning.current.pokerRules(PokerParams.pokerGapMs) + 200)
      val next = s.view(d).get
      assertTrue(
        !after.playing, after.sitters.map(_.won).sum == 1500L,
        s.saved == Set("甲", "乙", "丙", "丁"),
        logged.size == 1 && logged.head.net.map(_._2).sum == 0L && logged.head.net.size == 3,
        all.map(s.worth).sum == before,
        next.playing && next.hand == 2L && next.me.exists(_.cards.size == 2)
      )
    },
    test("看到的不是这一手、不轮到自己都拒绝；超时自动过牌或弃牌，连着两次超时请他离座、筹码换回金币") {
      val s  = Sim()
      val ps = List("甲", "乙", "丙").zipWithIndex.map((n, i) => s.join(n, dx = i))
      ps.foreach(s.sit(_))
      s.run(100)
      val v      = s.view(ps.head).get
      val actor  = ps.find(p => s.view(p).exists(_.you == v.toAct.get)).get
      val other  = ps.find(_ ne actor).get
      val stale  = s.cmd(actor, GameCmd.PokerAct(v.hand + 1, Move.Call))
      val notYou = s.cmd(other, GameCmd.PokerAct(v.hand, Move.Call))
      val total  = ps.map(s.worth).sum
      // 一直没人说话：每人轮流超时，直到有人被请离座
      s.run(Tuning.current.pokerRules(PokerParams.pokerActMs) * 8)
      val stood = ps.filter(p => !s.w.casino.seated(p))
      assertTrue(
        stale.exists(_.contains("已经过去")), notYou.exists(_.contains("没轮到")),
        stood.nonEmpty, stood.forall(p => s.got(p.charName).exists { case ServerMsg.Poker(None) => true; case _ => false }),
        ps.map(s.worth).sum == total
      )
    },
    test("抽水：带入 200 万付 204 万；钱只够带入不够抽水的不让坐；身上的钱最多带入多少按抽水算；抽水% 写错报错") {
      val s  = Sim()
      val big = Tuning.current.poker("大桌").get
      val a  = s.join("甲", gold = 2_040_000)
      val b  = s.join("乙", gold = 2_039_999, dx = 1)
      val okA = s.sit(a, 2_000_000, "大桌")
      val noB = s.sit(b, 2_000_000, "大桌")
      val f   = Builtin.files
      val bad = Tables.load(f.updated(PokerTable.File, f(PokerTable.File).replace("\t6\t2\t", "\t6\t2.345\t")), catalog)
      // 最多 4 档（#2104：对话框 9 行 − 开场白 4 − 离开 1），热换加第 5 档整份不要
      val fifth = Tables.load(f.updated(PokerTable.File, f(PokerTable.File) + "巨桌\t5000000\t10000000\t200000000\t1000000000\t2\t2\t\n"), catalog)
      assertTrue(
        PokerTable.MaxStakes == 4, Tuning.current.poker.stakes.size == 4,
        fifth.left.exists(_.exists(_.contains("最多写 4 档"))),
        big.fee(2_000_000) == 40_000L, big.cost(2_000_000) == 2_040_000L, big.fee(1) == 1L,
        big.affordable(2_040_000) == 2_000_000L, big.affordable(2_039_999) == 1_999_999L, big.cost(big.affordable(123_456_789)) <= 123_456_789L,
        okA.isEmpty, a.gold == Gold(0), s.worth(a) == 2_000_000L,
        noB.exists(_.contains("连抽水")), b.gold == Gold(2_039_999),
        bad.left.exists(_.exists(_.contains("两位小数")))
      )
    },
    test("补筹码：在打的这一手里不行，补完不能超过上限，两手之间或等下一手时可以") {
      val s  = Sim()
      val ps = List("甲", "乙", "丙").zipWithIndex.map((n, i) => s.join(n, dx = i))
      ps.foreach(s.sit(_))
      s.run(100)
      val d = s.join("丁", dx = 3)
      s.sit(d, 20_000)
      val inHand = s.cmd(ps.head, GameCmd.PokerTopUp(10_000))
      val over   = s.cmd(d, GameCmd.PokerTopUp(90_000))
      val ok     = s.cmd(d, GameCmd.PokerTopUp(30_000))
      s.run(100)
      assertTrue(inHand.exists(_.contains("这一手打完")), over.exists(_.contains("上限")), ok.isEmpty, s.view(d).flatMap(_.me).exists(_.stack == 50_000L), s.worth(d) == 999_000L) // 带入 2 万、补 3 万各付 2%：400 + 600
    },
    test("离座、走远、下线、换图：在打的这一手弃牌，剩的筹码换回金币；下线的存档里金币对") {
      val s  = Sim()
      val ps = List("甲", "乙", "丙", "丁", "戊").zipWithIndex.map((n, i) => s.join(n, dx = i - 2))
      ps.foreach(s.sit(_))
      s.run(100)
      val total = ps.map(s.worth).sum
      val (a, b, c, d) = (ps(0), ps(1), ps(2), ps(3))
      s.cmd(a, GameCmd.PokerLeave)
      s.w.grid.teleportActor(b, Cell(s.npc.cell.x + 20, s.npc.cell.y))
      s.run(100)
      val left = s.w.leave(c.id).get
      s.w.roster.transfer(d, Place(MapId("0"), Cell(330, 266)))
      s.run(100)
      val moved = s.gone.find(_.player == d.id).get.data
      val rest  = ps.filter(p => s.w.present(p)).map(s.worth).sum
      assertTrue(
        List(a, b).forall(p => !s.w.casino.seated(p)),
        a.gold.value.toLong == s.worth(a), b.gold.value.toLong == s.worth(b),
        rest + left.gold.value + moved.gold.value == total,
        // 弃牌离座的押进去的那笔：这一手打完就删了（输掉了），不会到账
        ps.forall(p => !s.board.holds(p.charName))
      )
    },
    test("#1779 表的校验：离桌距离不能比 NPC 对话距离小；线上换表不许删、改名已有的桌子档，改数照换") {
      val f       = Builtin.files
      val near    = Tables.load(f.updated(PokerParams.File, f(PokerParams.File).replace("pokerSeatRange\t8\t", "pokerSeatRange\t5\t")), catalog)
      def swapped(g: String => String) = Tables.decode(f.updated(PokerTable.File, g(f(PokerTable.File)))).fold(e => throw AssertionError(e.mkString("；")), identity)
      val renamed = swapped(_.replace("\n小桌\t", "\n新手桌\t"))
      val cheaper = swapped(_.replace("\n小桌\t500\t1000\t", "\n小桌\t200\t400\t"))
      assertTrue(
        near.left.exists(_.exists(_.contains("pokerSeatRange"))),
        Tables.swapErrors(Tables.builtin, renamed).exists(_.contains("「小桌」")),
        Tables.swapErrors(Tables.builtin, cheaper).isEmpty
      )
    },
    test("#1779 补筹码、入座填超大数：不溢出、不扣钱、不加筹码") {
      val s  = Sim()
      val a  = s.join("甲")
      val b  = s.join("乙", dx = 1)
      s.sit(a, 20_000)
      val g0 = a.gold
      val w0 = s.worth(a)
      val r1 = s.cmd(a, GameCmd.PokerTopUp(Long.MaxValue))
      val r2 = s.cmd(a, GameCmd.PokerTopUp(Long.MaxValue - 20_000))
      val r3 = s.sit(b, Long.MaxValue)
      val r4 = s.sit(b, Long.MaxValue - 20_000)
      s.run(100)
      assertTrue(
        r1.exists(_.contains("上限")), r2.exists(_.contains("上限")), r3.exists(_.contains("带入要在")), r4.exists(_.contains("带入要在")),
        a.gold == g0, s.worth(a) == w0,
        b.gold == Gold(1_000_000), !s.w.casino.seated(b)
      )
    },
    test("#1779 已全押的人掉线：不弃牌、留在这一手里，存档不带筹码；同名角色这一手打完前不能入座；打完分到的记待领、上线到账；金币总数不变") {
      val s     = Sim()
      val ps    = List("甲", "乙", "丙").zipWithIndex.map((n, i) => s.join(n, dx = i))
      ps.foreach(s.sit(_))
      s.run(100)
      val total = ps.map(s.worth).sum
      val hand  = s.view(ps.head).get.hand
      val x     = s.toAct(ps).get
      val rest  = ps.filterNot(_ eq x)
      s.cmd(x, GameCmd.PokerAct(hand, Move.AllIn))
      val saved   = s.w.leave(x.id).get
      val inHand  = s.view(rest.head).exists(v => v.playing && v.sitters.exists(sv => sv.name == x.charName && sv.state == PokerSeatState.AllIn))
      val heldNow = (s.owed(x.charName), s.board.holds(x.charName))
      val x2      = s.join(x.charName, dx = 3)
      val again   = s.sit(x2)
      s.toAct(rest).foreach(p => s.cmd(p, GameCmd.PokerAct(hand, Move.Fold)))
      s.toAct(rest).foreach(p => s.cmd(p, GameCmd.PokerAct(hand, Move.Fold)))
      s.run(100)
      val credit = x2.gold.value.toLong - 1_000_000L // 同名角色在线：这一手打完马上到账
      assertTrue(
        inHand, heldNow == (0L, true), saved.gold == Gold(949_000),
        again.exists(_.contains("还没打完")),
        credit == 51_500L, // 押的 5 万 + 两个盲注
        s.owed(x.charName) == 0L, !s.board.holds(x.charName),
        rest.map(s.worth).sum + saved.gold.value + credit == total,
        s.log.collect { case c: Chronicle.PokerHand => c }.exists(_.net.map(_._1).contains(x.charName))
      )
    },
    test("#1779 弃牌离座的押进池里的先押着；停服作废这一手：坐着的回到开局筹码、押进去的退回（待领），金币总数不变") {
      val s     = Sim()
      val ps    = List("甲", "乙", "丙").zipWithIndex.map((n, i) => s.join(n, dx = i))
      ps.foreach(s.sit(_))
      s.run(100)
      val total = ps.map(s.worth).sum
      val hand  = s.view(ps.head).get.hand
      val x     = s.toAct(ps).get
      s.cmd(x, GameCmd.PokerAct(hand, Move.Call))
      s.cmd(x, GameCmd.PokerLeave)
      val took  = x.gold
      val held  = (s.owed(x.charName), s.board.holds(x.charName))
      s.w.voidCardHands()
      val back  = s.owed(x.charName)
      s.run(100)
      assertTrue(
        took == Gold(949_000 + 49_000), held == (0L, true), back == 1_000L,
        x.gold == Gold(999_000), !s.board.holds(x.charName),
        ps.map(s.worth).sum == total,
        ps.filterNot(_ eq x).forall(p => s.view(p).exists(v => !v.playing && v.me.exists(_.stack == 50_000L)))
      )
    },
    test("#1832 换 NPC 表挪了或删了牌桌 NPC：在打的这一手作废、都离座回到开局筹码，桌子撤掉；金币总数不变；新位置上的 NPC 照常能入座") {
      val s     = Sim()
      val ps    = List("甲", "乙", "丙").zipWithIndex.map((n, i) => s.join(n, dx = i))
      ps.foreach(s.sit(_))
      s.run(100)
      val total = ps.map(s.worth).sum
      val hand  = s.view(ps.head).get.hand
      s.cmd(s.toAct(ps).get, GameCmd.PokerAct(hand, Move.Call))
      val moved = Builtin.files(mir.tuning.NpcTable.File).split("\n", -1).map { l =>
        val c = l.split("\t", -1)
        if c.length > 4 && c(0) == Mengzhong.value && c(4) == s.npc.defn.name then c.updated(3, (s.npc.cell.y - 1).toString).mkString("\t") else l
      }.mkString("\n")
      val t = Tables.decode(Builtin.files.updated(mir.tuning.NpcTable.File, moved)).fold(e => throw new AssertionError(e.mkString("；")), identity)
      val (seated, told, worth, again) = Tuning.withTables(t) {
        s.w.retune()
        s.flush()
        val seated = ps.filter(s.w.casino.seated)
        val told   = ps.forall(p => s.got(p.charName).exists { case ServerMsg.Poker(None) => true; case _ => false })
        val worth  = ps.map(s.worth).sum
        val fresh  = s.w.actorsNow.collectFirst { case n: Npc if n.defn.service == MerchantService.Poker => n }.get
        val again  = s.cmd(ps.head, GameCmd.PokerSit(fresh.id, "小桌", 50_000))
        (seated, told, worth, (fresh.cell, again))
      }
      assertTrue(
        seated.isEmpty, told,
        ps.tail.forall(_.gold == Gold(999_000)),
        worth == total,
        again == (Cell(s.npc.cell.x, s.npc.cell.y - 1), None),
        s.log.exists { case Chronicle.PokerHand(_, _, _, _, "", ev) => ev.exists(_.contains("牌桌撤了")); case _ => false }
      )
    },
    test("#1779 坐着时交易所的钱先不到账，离座后到账；离座时身上放不下的筹码记待领，花掉一些后到账") {
      val s = Sim()
      val a = s.join("甲")
      s.sit(a)
      s.board.credit("甲", 5_000, "测试", held = false)
      s.run(100)
      val waited = a.gold == Gold(949_000) && s.owed("甲") == 5_000L
      a.gold = Gold(Purse.max - 10_000)
      s.cmd(a, GameCmd.PokerLeave)
      val full = a.gold == Gold(Purse.max) && s.owed("甲") == 45_000L
      s.run(100)
      a.gold = Gold(0)
      s.run(100)
      assertTrue(waited, full, a.gold == Gold(45_000), s.owed("甲") == 0L, !s.board.holds("甲"))
    }
  )
