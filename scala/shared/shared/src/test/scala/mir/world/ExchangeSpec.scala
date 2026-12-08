package mir.world

import mir.core.*
import mir.data.*
import mir.model.*
import mir.protocol.*
import mir.rules.{Charges, ExchangeRules, Rng, SafeZone, TradeRules}
import mir.social.{ExchangeBoard, ExchangeEntry, ExchangeLedger}
import mir.terrain.Terrain
import mir.testkit.TestFiles
import mir.tuning.{ExchangeParams, Tuning}
import zio.test.*

import scala.collection.mutable

/**
 * 交易所（#1776）：各城有 NPC；挂单（拒绝的几种、从包裹拿走、一叠挂几个）、购买（拒绝的几种、扣钱拿到原样那件、卖家在别的图马上到账扣手续费）、
 * 卖家不在线上线到账、金币放不下挂起（只说一次）花掉后到账、两人抢买同一件、撤回、到期退回仓库（在线、不在线）、存盘接上（停服往返）、删角色前问。
 */
object ExchangeSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog = Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  /** 存盘：一条一行，同服务端的 exchange 表（新增撞编号抛错，同服务端的 INSERT）；broken 时写什么都抛错（库坏了、磁盘满） */
  private final class MemLedger extends ExchangeLedger:
    val rows = mutable.LinkedHashMap.empty[Long, ExchangeEntry]
    var broken = false
    def write(put: List[ExchangeEntry], drop: List[Long]): Unit =
      if broken then throw new RuntimeException("库写不进")
      if put.exists(e => rows.contains(e.id)) then throw new RuntimeException("编号重了")
      put.foreach(e => rows(e.id) = e)
      drop.foreach(rows.remove)

  /** 盟重（有交易所）和比奇两张图（格子全空），交易所全服一份 */
  private final class Sim(val ledger: MemLedger = MemLedger(), saved: Seq[ExchangeEntry] = Nil, lastId: Long = 0L):
    private val uids  = UidSource.counter(1_000_000)
    val board         = ExchangeBoard(ledger, saved, lastId)
    private def open(id: MapId): World =
      val md = catalog.map(id).get
      World(catalog, md, Terrain.open(md.width, md.height), Rng.seeded(7), uids, Millis(0), exchange = board)
    val town  = open(MapId("3"))
    val other = open(MapId("0"))
    val got   = mutable.Map.empty[String, Vector[ServerMsg]].withDefaultValue(Vector.empty)
    /** 各人被要求存档的次数（Outbox.checkpoints） */
    val saves = mutable.Map.empty[String, Int].withDefaultValue(0)

    def run(ms: Long): Unit = (0L until ms by 50L).foreach { _ =>
      List(town, other).foreach(w => w.tick(w.now + 50))
      board.tick(town.now)
      settle()
    }

    def settle(): Unit = List(town, other).foreach { w =>
      val names = w.players.map(p => p.id -> p.charName).toMap
      val out   = w.flush()
      out.messages.foreach((id, ms) => names.get(id).foreach(n => got(n) = got(n) ++ ms))
      out.checkpoints.foreach(id => names.get(id).foreach(n => saves(n) += 1))
    }

    def npc: Npc = town.actorsNow.collectFirst { case n: Npc if n.defn.service == MerchantService.Exchange => n }.get

    /** 上线到 w（默认盟重交易所身边），带 gold 金币 */
    def join(name: String, w: World = town, gold: Int = 10_000_000, data: Option[CharacterData] = None): Player =
      val d  = data.getOrElse(CharacterData.newbie(catalog, name, Job.Warrior, Sex.Male, UidSource.counter(name.hashCode.abs.toLong * 1000)))
      val at = if w eq town then npc.cell.step(Dir.Down) else d.place.cell
      val p  = w.player(w.join(d.copy(place = Place(w.mapId, at)))).get
      if data.isEmpty then p.gold = Gold(gold)
      settle()
      p

    /** 下线：取存档 */
    def leave(p: Player): CharacterData =
      val w = List(town, other).find(_.player(p.id).exists(_ eq p)).get
      w.leave(p.id).get

    def cmd(p: Player, c: GameCmd): Option[String] =
      got(p.charName) = Vector.empty
      List(town, other).find(_.player(p.id).exists(_ eq p)).get.handle(p.id, c)
      settle()
      got(p.charName).collectFirst { case ServerMsg.Refused(why, _) => why }

    def notices(name: String): Vector[String] = got(name).collect { case ServerMsg.Notice(t, _) => t }
    def lastView(name: String): Option[ExchangeView] = got(name).collect { case ServerMsg.Exchange(v) => v }.lastOption

    /** 往 p 包裹里放一件（count 个） */
    def give(p: Player, name: String, count: Int = 1, bonus: Option[ItemBonus] = None): ItemInstance =
      val d  = catalog.item(ItemName(name)).get
      val it = Charges.fresh(town.newUid(), d).copy(count = count, bonus = bonus)
      if !Inventory.add(catalog, p, it) then throw new AssertionError("包裹满了")
      Inventory.carried(p, it.uid).map(_._2).getOrElse((p.bag.flatten ++ p.belt.flatten).find(_.name == it.name).get)

    def list(p: Player, it: ItemInstance, price: Int, count: Int = 1): Option[String] =
      cmd(p, GameCmd.ExchangeList(npc.id, it.uid, count, price))

    def buy(p: Player, lot: Long, price: Int): Option[String] = cmd(p, GameCmd.ExchangeBuy(npc.id, lot, price))

  private val Sword  = "炼狱"
  private val Potion = "金创药(中量)"
  private val Junk   = "木剑"
  private def fee(price: Int)                  = ExchangeRules.fee(price, ExchangeRules.feePct)
  private def has(p: Player, uid: ItemUid)     = Inventory.carried(p, uid).isDefined
  private def fill(s: Sim, p: Player): Unit    = while Inventory.hasRoom(p, catalog.item(ItemName(Junk)).get) do s.give(p, Junk): Unit

  /** NPC 说话范围（Pace.NpcRange）内有安全区的格子 */
  private def reachableFromSafe(m: MerchantDef): Boolean =
    val r = mir.rules.Pace.NpcRange
    (-r to r).exists(dx => (-r to r).exists(dy => SafeZone.covers(m.map, Cell(m.x + dx, m.y + dy))))

  def spec = suite("交易所（#1776）")(
    test("游戏数据和表：写了「城」的 6 座城各一个交易所，站在安全区里（盟重的在安全区外那一排，站在安全区里够得着）；手续费 5%、挂 48 小时（用户 12-08 定）") {
      val towns = Tuning.current.maps.rows.filter(_.town.isDefined).map(_.map).toSet
      val npcs  = catalog.data.merchants.filter(_.service == MerchantService.Exchange)
      assertTrue(
        towns.size == 6,
        npcs.map(_.map).toSet == towns, npcs.size == towns.size,
        // 盟重那个在那一排 NPC 里（安全区外，#1774）：站在安全区里够得着它说话
        npcs.forall(m => SafeZone.covers(m.map, Cell(m.x, m.y)) || reachableFromSafe(m)),
        Tuning.current(ExchangeParams)(ExchangeParams.exchangeFeePct) == 5,
        ExchangeRules.lotMs == 48L * 3_600_000L
      )
    },
    test("挂单：标价出范围、个数不对、离 NPC 太远都拒绝不动包裹；成了从包裹拿走（一叠挂几个，剩下的留着），列表里有，存档") {
      val s     = Sim()
      val a     = s.join("甲")
      val sword = s.give(a, Sword, bonus = Some(ItemBonus(dc = 3)))
      val pots  = s.give(a, Potion, count = 10)
      val low   = s.list(a, sword, ExchangeRules.minPrice - 1)
      val high  = s.cmd(a, GameCmd.ExchangeList(s.npc.id, sword.uid, 1, ExchangeRules.maxPrice + 1))
      val many  = s.list(a, pots, 100, count = 11)
      val zero  = s.list(a, pots, 100, count = 0)
      val far   = s.join("远", s.other)
      val farIt = s.give(far, Sword)
      val away  = s.list(far, farIt, 100)
      val keep  = has(a, sword.uid) && has(a, pots.uid) && s.board.lots.isEmpty && has(far, farIt.uid)
      val ok1   = s.list(a, sword, 500_000)
      val ok2   = s.list(a, pots, 1_000, count = 4)
      val lots  = s.lastView("甲").get.lots
      val left  = Inventory.carried(a, pots.uid).map(_._2.count)
      assertTrue(
        low.isDefined, high.isDefined, many.isDefined, zero.isDefined, away.isDefined, keep,
        ok1.isEmpty, ok2.isEmpty,
        !has(a, sword.uid), left.contains(6),
        lots.map(l => (l.seller, l.item.name.value, l.item.count, l.price)) == List(("甲", Sword, 1, 500_000), ("甲", Potion, 4, 1_000)),
        lots.head.item.bonus.contains(ItemBonus(dc = 3)),
        lots.forall(l => l.until == Millis(ExchangeRules.lotMs) && l.feePct == ExchangeRules.feePct),
        s.saves("甲") >= 2
      )
    },
    test("每人最多挂 exchangeMaxLots 单：满了再挂拒绝") {
      val s = Sim()
      val a = s.join("甲")
      (1 to ExchangeRules.maxLots).foreach(_ => s.list(a, s.give(a, Junk), 10))
      val extra = s.give(a, Junk)
      assertTrue(s.list(a, extra, 10).exists(_.contains("最多")), has(a, extra.uid), s.board.listedBy("甲") == ExchangeRules.maxLots)
    },
    test("购买：金币不够、包裹满、买自己的、标价对不上、已经没了都拒绝不扣钱；成了扣钱拿到原样那件，在别的图在线的卖家马上到账（扣手续费）并有提示、存档") {
      val s     = Sim()
      val a     = s.join("甲", s.other, gold = 0)
      val b     = s.join("乙", gold = 1_000_000)
      val c     = s.join("丙")
      val sword = s.give(a, Sword, bonus = Some(ItemBonus(dc = 2, luck = 1)))
      // 卖家不在交易所旁边（在比奇）没法挂：直接在登记里挂上，再看买
      val lot   = s.board.list("甲", Inventory.take(a, sword.uid, None, () => s.town.newUid()).get, 600_000, ExchangeRules.feePct, s.town.now, Millis(ExchangeRules.lotMs)).toOption.get
      val own   = s.buy(a, lot.id, 600_000) // 甲不在 NPC 旁
      val stale = s.buy(b, lot.id, 599_999)
      b.gold = Gold(599_999)
      val poor  = s.buy(b, lot.id, 600_000)
      b.gold = Gold(1_000_000)
      fill(s, b)
      val full  = s.buy(b, lot.id, 600_000)
      val still = s.board.lot(lot.id).isDefined && b.gold == Gold(1_000_000)
      b.bag.indices.foreach(i => b.bag(i) = None)
      val saves0 = s.saves("甲")
      val ok     = s.buy(b, lot.id, 600_000)
      val again  = s.buy(c, lot.id, 600_000)
      s.run(100)
      val bought = b.bag.flatten.find(_.name == ItemName(Sword))
      assertTrue(
        own.isDefined, stale.exists(_.contains("标价")), poor.exists(_.contains("金币不够")), full.exists(_.contains("包裹满")), still,
        ok.isEmpty, b.gold == Gold(400_000), bought.flatMap(_.bonus).contains(ItemBonus(dc = 2, luck = 1)),
        again.exists(_.contains("已经卖掉")), c.gold == Gold(10_000_000),
        a.gold == Gold((600_000 - fee(600_000)).toInt), fee(600_000) == 30_000L,
        s.notices("甲").exists(n => n.contains("被乙买走") && n.contains("得 570000 金币")),
        s.saves("甲") > saves0,
        s.board.dues("甲").isEmpty, s.lastView("乙").exists(_.lots.isEmpty)
      )
    },
    test("卖家不在线：成交后钱记着，下次上线到账并提示") {
      val s    = Sim()
      val a    = s.join("甲")
      val b    = s.join("乙")
      val pots = s.give(a, Potion, count = 5)
      s.list(a, pots, 2_000, count = 5)
      val id   = s.board.lots.head.id
      val gold0 = a.gold
      val data = s.leave(a)
      s.got("甲") = Vector.empty
      s.buy(b, id, 2_000)
      s.run(200)
      val waiting = s.board.dues("甲").size
      val back = s.join("甲", s.other, data = Some(data))
      s.run(100)
      assertTrue(
        waiting == 1,
        back.gold == gold0 + Gold((2_000 - fee(2_000)).toInt),
        s.notices("甲").exists(_.contains("被乙买走")),
        s.board.dues("甲").isEmpty
      )
    },
    test("卖家身上金币放不下：挂起待领、只提示一次、列表里看得到待领多少；花掉一些后自动到账") {
      val s     = Sim()
      val a     = s.join("甲")
      val b     = s.join("乙")
      val sword = s.give(a, Sword)
      s.list(a, sword, 1_000_000)
      a.gold = Gold(TradeRules.GoldMax.toInt - 10)
      s.buy(b, s.board.lots.head.id, 1_000_000)
      s.run(1_000)
      val warned = s.notices("甲").count(_.contains("待领"))
      s.cmd(a, GameCmd.ExchangeOpen(s.npc.id))
      val owed = s.lastView("甲").map(_.owed)
      a.gold = Gold(1_000)
      s.run(100)
      assertTrue(
        warned == 1,
        owed.contains(1_000_000L - fee(1_000_000)),
        a.gold == Gold(1_000 + (1_000_000 - fee(1_000_000)).toInt),
        s.board.dues("甲").isEmpty
      )
    },
    test("撤回：自己的买不了（用撤回）；别人撤不了；包裹满撤不回；撤回回到包裹") {
      val s     = Sim()
      val a     = s.join("甲")
      val b     = s.join("乙")
      val sword = s.give(a, Sword, bonus = Some(ItemBonus(dc = 1)))
      s.list(a, sword, 100)
      val id    = s.board.lots.head.id
      val own   = s.buy(a, id, 100)
      val other = s.cmd(b, GameCmd.ExchangeWithdraw(s.npc.id, id))
      fill(s, a)
      val full  = s.cmd(a, GameCmd.ExchangeWithdraw(s.npc.id, id))
      a.bag.indices.foreach(i => a.bag(i) = None)
      val ok    = s.cmd(a, GameCmd.ExchangeWithdraw(s.npc.id, id))
      assertTrue(
        own.exists(_.contains("自己挂的")), other.exists(_.contains("不是你挂的")), full.exists(_.contains("包裹满")), ok.isEmpty,
        a.bag.flatten.exists(it => it.name == ItemName(Sword) && it.bonus.contains(ItemBonus(dc = 1))),
        s.board.lots.isEmpty
      )
    },
    test("到期没人买：在线的卖家东西进仓库并提示；不在线的下次上线放进仓库") {
      val s  = Sim()
      val a  = s.join("甲")
      val c  = s.join("丙")
      s.list(a, s.give(a, Sword), 100)
      s.list(c, s.give(c, Potion, count = 3), 100, count = 3)
      val data = s.leave(c)
      s.board.tick(Millis(ExchangeRules.lotMs))
      s.run(100)
      val inStore = a.storage.exists(_.name == ItemName(Sword))
      val waiting = s.board.dues("丙").size
      val back    = s.join("丙", s.other, data = Some(data))
      s.run(100)
      assertTrue(
        s.board.lots.isEmpty, inStore, s.notices("甲").exists(_.contains("退回你的仓库")),
        waiting == 1, back.storage.exists(it => it.name == ItemName(Potion) && it.count == 3), s.board.dues("丙").isEmpty
      )
    },
    test("存盘接上（停服往返）：在卖的和欠的都在，编号接着往后发；到账、卖掉、撤回都同步改存盘") {
      val s  = Sim()
      val a  = s.join("甲")
      val b  = s.join("乙")
      s.list(a, s.give(a, Sword), 100)
      s.list(a, s.give(a, Junk), 50)
      val sold = s.board.lots.head.id
      s.board.sell(sold, "乙", s.town.now)
      val saved = s.ledger.rows.values.toList
      val s2    = Sim(s.ledger, saved)
      val lots2 = s2.board.lots.map(_.item.name.value)
      val next  = s2.board.list("乙", Charges.fresh(ItemUid(9), catalog.item(ItemName(Junk)).get), 10, 5, Millis(0), Millis(1)).toOption.get
      assertTrue(
        saved.size == 2,
        lots2 == Vector(Junk),
        s2.board.dues("甲").size == 1,
        next.id > saved.map(_.id).max,
        s.ledger.rows.size == 3,
        s2.board.holds("甲"), s2.board.holds("乙"), !s2.board.holds("丙")
      )
    },
    test("#1779 编号从库里最大的往后发（含解不开、没读回来的行），不会和库里已有的撞") {
      val s   = Sim(lastId = 50L)
      val a   = s.join("甲")
      val ok  = s.list(a, s.give(a, Junk), 10)
      assertTrue(ok.isEmpty, s.board.lots.map(_.id) == Vector(51L))
    },
    test("#1779 写库失败：挂单退回包裹并提示，买、撤回、到期、销账、待领都不动内存（库和内存一致，下次重来）") {
      val s     = Sim()
      val a     = s.join("甲")
      val b     = s.join("乙")
      val sword = s.give(a, Sword)
      s.ledger.broken = true
      val failed = s.list(a, sword, 100)
      val kept   = has(a, sword.uid) && s.board.lots.isEmpty
      s.ledger.broken = false
      s.list(a, sword, 100)
      val id = s.board.lots.head.id
      s.ledger.broken = true
      val buy      = scala.util.Try(s.board.sell(id, "乙", s.town.now))
      val withdraw = scala.util.Try(s.board.withdraw(id, s.town.now))
      val expire   = scala.util.Try(s.board.tick(Millis(ExchangeRules.lotMs)))
      val credit   = scala.util.Try(s.board.credit("乙", 100, "测试", held = false))
      val still    = s.board.lot(id).isDefined && s.board.dues("甲").isEmpty && s.board.dues("乙").isEmpty
      s.ledger.broken = false
      s.board.sell(id, "乙", s.town.now)
      val due = s.board.dues("甲").map(_.id).toSet
      s.ledger.broken = true
      val settle = scala.util.Try(s.board.settle("甲", due))
      val owed   = s.board.dues("甲").map(_.id).toSet == due
      s.ledger.broken = false
      assertTrue(
        failed.exists(_.contains("暂时记不了账")), kept,
        buy.isFailure, withdraw.isFailure, expire.isFailure, credit.isFailure, still,
        settle.isFailure, owed, s.ledger.rows.keySet == due
      )
    },
    test("#1779 交易栏里的东西不能挂（服务端也挡）") {
      val s     = Sim()
      val a     = s.join("甲")
      val b     = s.join("乙")
      val sword = s.give(a, Sword)
      s.cmd(a, GameCmd.DealTry(b.id))
      s.cmd(b, GameCmd.DealTry(a.id))
      s.cmd(a, GameCmd.DealPut(sword.uid, None))
      val refused = s.list(a, sword, 100)
      assertTrue(refused.exists(_.contains("交易栏")), has(a, sword.uid), s.board.lots.isEmpty)
    },
    test("#1779 存盘的样子（mir.db exchange 表一行一条 JSON）：冻结写法，改了旧库读不回来") {
      val it   = ItemInstance(ItemUid(7), ItemName(Sword), 1000, 1000, 1, None)
      val rows = List(
        ExchangeEntry.Listed(Lot(1, "甲", it, 100, 5, Millis(10), Millis(20))),
        ExchangeEntry.Owed(Due.Proceeds(2, "甲", 1, Sword, "乙", 100, 5)),
        ExchangeEntry.Owed(Due.Returned(3, "丙", 4, it)),
        ExchangeEntry.Owed(Due.Credit(5, "丁", "拉斯维加斯德州扑克（小桌）", 51_500))
      )
      import zio.json.*
      val json = rows.map(_.toJson)
      assertTrue(
        json == List(
          """{"Listed":{"lot":{"id":1,"seller":"甲","item":{"uid":7,"name":"炼狱","dura":1000,"duraMax":1000,"count":1},"price":100,"feePct":5,"listedAt":10,"until":20}}}""",
          """{"Owed":{"due":{"Proceeds":{"id":2,"owner":"甲","lot":1,"label":"炼狱","buyer":"乙","price":100,"fee":5}}}}""",
          """{"Owed":{"due":{"Returned":{"id":3,"owner":"丙","lot":4,"item":{"uid":7,"name":"炼狱","dura":1000,"duraMax":1000,"count":1}}}}}""",
          """{"Owed":{"due":{"Credit":{"id":5,"owner":"丁","what":"拉斯维加斯德州扑克（小桌）","amount":51500}}}}"""
        ),
        json.map(_.fromJson[ExchangeEntry]) == rows.map(Right(_))
      )
    }
  )
