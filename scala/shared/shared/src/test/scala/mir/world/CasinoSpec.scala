package mir.world

import mir.core.*
import mir.data.*
import mir.model.*
import mir.poker.Move
import mir.protocol.*
import mir.rules.{Rng, SafeZone}
import mir.terrain.Terrain
import mir.testkit.TestFiles
import mir.tuning.{Builtin, PokerParams, PokerTable, Tables, Tuning}
import zio.test.*

/**
 * 德州扑克的牌桌（#1774）：盟重那一排 NPC 里有「拉斯维加斯」；入座扣金币、存档里金币总数不变；凑够 3 人才发牌；牌局中入座等下一手；
 * 说话、超时、连着超时离座；补筹码只在不打的时候、不超过上限；离座、走远、下线、换图筹码换回金币；一手打完桌上的人一起存档、日志记输赢；
 * 入座、补筹码另付 2% 抽水（用户 12-08 16:11），之后牌局里金币总数不变。
 */
object CasinoSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog = Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)
  private val Mengzhong = MapId("3")

  private final class Sim:
    val md    = catalog.map(Mengzhong).get
    val w     = World(catalog, md, Terrain.open(md.width, md.height), Rng.seeded(7), UidSource.counter(1_000_000), Millis(0))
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

  def spec = suite("德州扑克牌桌（#1774）")(
    test("盟重那一排 NPC 里有拉斯维加斯，站在安全区里够得着它；表的校验：开局人数不能比座位多") {
      val tables = catalog.data.merchants.filter(_.service == MerchantService.Poker)
      val f      = Builtin.files
      val bad    = Tables.load(f.updated(PokerParams.File, f(PokerParams.File).replace("pokerMinPlayers\t3\t", "pokerMinPlayers\t6\t"))
        .updated(PokerTable.File, f(PokerTable.File).replace("\t6\t2\t", "\t4\t2\t")), catalog)
      assertTrue(
        tables.map(m => (m.map, m.name, m.at)) == List((Mengzhong, "拉斯维加斯", Cell(344, 341))),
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
      assertTrue(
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
        rest + left.gold.value + moved.gold.value == total
      )
    }
  )
