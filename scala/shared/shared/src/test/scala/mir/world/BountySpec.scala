package mir.world

import mir.core.*
import mir.data.*
import mir.model.*
import mir.protocol.*
import mir.rules.{BountyRules, Rng, SafeZone, TrialRules}
import mir.social.{BountyBoard, BountyLedger, BountyState}
import mir.terrain.Terrain
import mir.testkit.TestFiles
import mir.tuning.{BotParams, BountyTable, Tuning}
import zio.test.*

/**
 * 赏金猎人（#1723）：使者那里下单（各种拒绝、扣钱、告诉目标）、过一会儿追上来（落点、个数）、追杀目标（杀死一次全部结束、猎人走）、
 * 目标在城里猎人在外面等、猎人被打死（全死了这份结束、不记 PK）、换图带着血跟过去、下线收起停表上线接着追、不在线下单上线生效、
 * 到时间结束、试炼房不跟不计时、公告板、登记存盘接上；悬赏表的校验。
 */
object BountySpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog = Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  /** 盟重、比奇、一间试炼房（地图都用全空的格子），换图照服务端那样交给目的地的世界；悬赏登记全服一份，存盘记在 saved */
  private final class Sim(initial: BountyState = BountyState()):
    private val uids  = UidSource.counter(1_000_000)
    private val rooms = TrialRooms(TrialRules.rooms(catalog.data))
    /** 有哪些角色（名字 → 等级）：下单查目标用（服务端查数据库） */
    val known = scala.collection.mutable.Map.empty[String, Int]
    var saved = BountyState()
    val board = BountyBoard(n => known.find(_._1.equalsIgnoreCase(n)).map(_._1 -> known(n)), s => saved = s, initial)
    private def open(id: MapId): World =
      val md = catalog.map(id).get
      World(catalog, md, Terrain.open(md.width, md.height), Rng.seeded(7), uids, Millis(0), desk = rooms, bounties = board)
    val town   = open(TrialRules.ExitMap)
    val worlds = scala.collection.mutable.Map(town.mapId -> town)
    def world(id: MapId): World = worlds.getOrElseUpdate(id, { val w = open(id); w.tick(town.now); w })
    val got    = scala.collection.mutable.Map.empty[String, Vector[ServerMsg]].withDefaultValue(Vector.empty)
    /** 登记写的服务端日志 */
    val log    = scala.collection.mutable.ArrayBuffer.empty[String]

    def run(ms: Long): Unit = (0L until ms by 50L).foreach { _ =>
      worlds.values.toVector.foreach(w => w.tick(w.now + 50))
      board.tick(town.now)
      settle()
    }

    def settle(): Unit =
      var again = true
      while again do
        again = false
        worlds.values.toVector.foreach { w =>
          val names = w.players.map(p => p.id -> p.charName).toMap
          val out   = w.flush()
          out.messages.foreach((id, ms) => names.get(id).foreach(n => got(n) = got(n) ++ ms))
          out.departures.foreach { d =>
            again = true
            val to = world(d.to.map)
            to.join(d.data, d.carried)
          }
        }
      val (letters, lines) = board.drain()
      letters.foreach(l => got(l.to) = got(l.to) :+ l.msg)
      log ++= lines

    def where(name: String): World = worlds.values.find(_.players.exists(_.charName == name)).get
    def me(name: String): Player   = where(name).players.find(_.charName == name).get

    def cmd(p: Player, c: GameCmd): Option[String] =
      got(p.charName) = Vector.empty
      where(p.charName).handle(p.id, c)
      settle()
      got(p.charName).collectFirst { case ServerMsg.Refused(why, _) => why }

    def notices(name: String): Vector[String] = got(name).collect { case ServerMsg.Notice(t, _) => t }

    /** 登记一个角色（level 级），不上线 */
    def make(name: String, level: Int = 40): CharacterData =
      known(name) = level
      CharacterData.newbie(catalog, name, Job.Warrior, Sex.Male, UidSource.counter(name.hashCode.abs.toLong * 1000)).copy(level = level)

    /** 上线到 at（默认使者身边，带 10 亿金币） */
    def join(name: String, level: Int = 40, at: Option[Cell] = None): Player =
      val d = make(name, level)
      val p = town.player(town.join(d.copy(place = Place(town.mapId, at.getOrElse(npc.cell.step(Dir.Down)))))).get
      p.gold = Gold(1_000_000_000)
      settle()
      p

    def npc: Npc = town.actorsNow.collectFirst { case n: Npc if n.defn.service == MerchantService.Bounty => n }.get

    /** 下单：按此刻的表算总价 */
    def order(p: Player, target: String, tier: GearTier = GearTier.Woma, job: Job = Job.Warrior, count: Int = 1): Option[String] =
      cmd(p, GameCmd.Bounty(npc.id, target, tier, job, count, BountyRules.price(BountyRules.open(tier).toOption.get, count).toInt))

    /** 安全区外的一格（离城中心够远） */
    def outside: Cell =
      val c = npc.cell
      Iterator.from(10).map(d => Cell(c.x + d, c.y + d)).find(x => !SafeZone.covers(town.mapId, x)).get

  private def hunters(w: World): Vector[Bot] = w.characters.collect { case b: Bot if !b.dead && w.bots.squadOf(b).exists(q => q.origin match { case Origin.Hunter(_) => true; case _ => false }) => b }
  private def wom = BountyRules.open(GearTier.Woma).toOption.get
  /** 每档只追 1 分钟（#1733：按表里的 30 分钟逐 50 毫秒跑太慢） */
  private lazy val oneMinute: mir.tuning.Tables = ShortTerms(BountyTable.File, 1, catalog)

  def spec = suite("赏金猎人（#1723）")(
    test("游戏数据和表：盟重安全区外紧贴下边一格有赏金使者（#1739）；六档 × 战法道都有人机档，写了等级、只一个职业、风格是追杀；猎人打死不给经验不掉东西") {
      val s = Sim()
      val t = Tuning.current.bounty
      assertTrue(
        catalog.data.merchants.count(m => m.service == MerchantService.Bounty && m.map == TrialRules.ExitMap) == 1,
        !SafeZone.covers(s.town.mapId, s.npc.cell), SafeZone.covers(s.town.mapId, s.npc.cell.step(Dir.Up)),
        t.offered.map(_._1) == GearTier.values.toList,
        BountyTable.check(t, Tuning.current.botRanks, Tuning.current.botTactics).isEmpty,
        t.rows.values.forall(r => Job.values.forall(j => Tuning.current.botRanks(r.rank(j)).exists(rk => rk.exp == mir.core.Exp.zero && rk.wornDropPerTenThousand == 0)))
      )
    },
    test("表的校验：引用的档风格不是追杀就报错") {
      val t   = Tuning.current.bounty
      val w0  = t.rows(GearTier.Woma)
      val bad = BountyTable(t.rows.updated(GearTier.Woma, w0.copy(ranks = w0.ranks.updated(Job.Warrior, "雇佣沃玛战士"))))
      assertTrue(BountyTable.check(bad, Tuning.current.botRanks, Tuning.current.botTactics).exists(_.contains("追杀")))
    },
    test("刷出 0 个猎人（#1737）：这份作废、不发「追上来了」，不卡在登记里") {
      val zero = Bounty(1L, "乙", "甲", GearTier.Woma, Job.Warrior, 1, 0, 600_000L, Pack.Fresh, Millis(0))
      val s = Sim(BountyState(open = List(zero), nextId = 2L))
      s.make("甲")
      s.join("乙", at = Some(s.outside))
      s.run(BountyRules.catchUpMs + 2_000L)
      assertTrue(
        hunters(s.town).isEmpty,
        !s.board.active(1L),
        !s.notices("乙").exists(_.contains("追上来了"))
      )
    },
    test("下单：没这个人、悬赏自己、不够级、个数不对、价钱变了、金币不够、离使者太远都拒绝不扣钱；成了扣钱、告诉目标、公告板上有") {
      val s = Sim()
      val a = s.join("甲")
      val b = s.join("乙", at = Some(s.outside))
      s.make("小号", BountyRules.minLevel - 1)
      val gold0 = a.gold
      val none  = s.order(a, "没这人")
      val self  = s.order(a, "甲")
      val low   = s.order(a, "小号")
      val many  = s.order(a, "乙", count = BountyRules.maxPerOrder + 1)
      val stale = s.cmd(a, GameCmd.Bounty(s.npc.id, "乙", GearTier.Woma, Job.Warrior, 1, wom.price.value + 1))
      a.gold = Gold(wom.price.value - 1)
      val poor = s.order(a, "乙")
      a.gold = gold0
      s.town.grid.teleportActor(a, s.outside)
      val far = s.order(a, "乙")
      s.town.grid.teleportActor(a, s.npc.cell.step(Dir.Down))
      val unchanged = a.gold == gold0
      val ok        = s.order(a, "乙", count = 2)
      val board     = s.board.board(s.town.now)
      assertTrue(
        none.exists(_.contains("没有叫")),
        self.exists(_.contains("自己")),
        low.exists(_.contains("级")),
        many.exists(_.contains(s"1～${BountyRules.maxPerOrder}")),
        stale.exists(_.contains("价钱变了")),
        poor.exists(_.contains("不够")),
        far.exists(_.contains("太远")),
        unchanged,
        ok.isEmpty,
        a.gold == gold0 - Gold(wom.price.value * 2),
        s.notices("乙").exists(_.contains("甲出钱悬赏你")),
        board.open.map(o => (o.target, o.employer, o.count, o.alive, o.running)) == List(("乙", "甲", 2, 2, true))
      )
    },
    test("上限：目标身上的猎人数、雇主挂的份数到了就拒绝") {
      val s  = Sim()
      val a  = s.join("甲")
      val names = (1 to BountyRules.maxOrders + 1).map(i => s"靶$i").toVector
      names.foreach(n => s.make(n))
      val per = BountyRules.maxPerOrder
      // 先把一个目标堆满
      val fill = Iterator.continually(s.order(a, names.head, count = per)).take(BountyRules.maxOnTarget / per).toList
      val over = s.order(a, names.head)
      // 再挂满份数
      val b   = s.join("丙")
      val mine = names.tail.take(BountyRules.maxOrders).map(n => s.order(b, n))
      val more = s.order(b, names.last)
      assertTrue(
        fill.forall(_.isEmpty),
        over.exists(_.contains("最多")),
        mine.forall(_.isEmpty),
        more.exists(_.contains("份"))
      )
    },
    test("追上来：bountyCatchUpMs 后在离目标 arriveMin～arriveMax 格、安全区外刷出雇的个数，告诉目标；之前没有") {
      val s = Sim()
      val a = s.join("甲")
      val b = s.join("乙", at = Some(s.outside))
      s.order(a, "乙", job = Job.Taoist, count = 2)
      s.run(BountyRules.catchUpMs - 500)
      val early = hunters(s.town).size
      s.got("乙") = Vector.empty
      s.run(1000)
      val hs = hunters(s.town)
      assertTrue(
        early == 0,
        hs.size == 2,
        hs.forall(h => h.job == Job.Taoist && h.charName == BountyRules.nameOf(GearTier.Woma, Job.Taoist) && h.master.isEmpty),
        hs.forall(h => !SafeZone.covers(s.town.mapId, h.cell)),
        hs.forall(h => h.cell.chebyshev(b.cell) <= BountyRules.arriveMax + mir.rules.BotTactics.standard(BotParams.spawnSpread)),
        s.notices("乙").exists(_.contains("追上来了"))
      )
    },
    test("追杀：目标被猎人杀死一次，他身上的悬赏全部结束、猎人走掉，雇主和目标都收到；不给雇主记 PK") {
      val s = Sim()
      val a = s.join("甲")
      val b = s.join("乙", level = BountyRules.minLevel, at = Some(s.outside))
      s.order(a, "乙", count = 2)
      s.order(a, "乙", job = Job.Wizard)
      s.run(BountyRules.catchUpMs + 60_000)
      val board = s.board.board(s.town.now)
      s.run(1000)
      assertTrue(
        b.dead,
        board.open.isEmpty,
        board.done.size == 2 && board.done.forall(d => d.outcome match { case BountyOutcome.Caught(_) => true; case _ => false }),
        hunters(s.town).isEmpty,
        s.notices("甲").exists(_.contains("悬赏完成")),
        s.notices("乙").exists(_.contains("身上的悬赏都结束了")),
        a.pkPoints == 0
      )
    },
    test("目标在城里：猎人不进安全区，在外面等；目标照样计时") {
      val s = Sim()
      val a = s.join("甲")
      // 使者在安全区外紧贴下边一格（#1739），目标站进城里使者正上方 6 格处
      val b = s.join("乙", at = Some(Cell(s.npc.cell.x, s.npc.cell.y - 6)))
      val hp0 = b.hp
      s.order(a, "乙")
      s.run(BountyRules.catchUpMs + 30_000)
      val hs = hunters(s.town)
      assertTrue(
        SafeZone.covers(s.town.mapId, b.cell),
        hs.size == 1,
        hs.forall(h => !SafeZone.covers(s.town.mapId, h.cell)),
        b.hp >= hp0,
        s.board.board(s.town.now).open.head.leftMs == wom.termMs - BountyRules.catchUpMs - 30_000
      )
    },
    test("猎人被打死：死一个少一个，全死了这份结束（猎人全灭）；打死猎人不记 PK、不给经验") {
      val s = Sim()
      val a = s.join("甲")
      val b = s.join("乙", at = Some(s.outside))
      s.order(a, "乙", count = 2)
      s.run(BountyRules.catchUpMs + 500)
      val exp0 = b.exp
      val hs   = hunters(s.town)
      s.town.vitals.damage(hs.head, Int.MaxValue / 2, Some(b.id))
      s.settle()
      val one = s.board.board(s.town.now).open.map(_.alive)
      s.town.vitals.damage(hs(1), Int.MaxValue / 2, Some(b.id))
      s.settle()
      val done = s.board.board(s.town.now)
      assertTrue(
        one == List(1),
        done.open.isEmpty,
        done.done.head.outcome == BountyOutcome.Routed,
        b.pkPoints == 0,
        b.exp == exp0,
        s.notices("甲").exists(_.contains("悬赏失败")),
        // 每死一个猎人记一行：谁杀的、还剩几个（12-07 测试服查「猎人都死了」用）
        s.log.count(l => l.contains("的猎人") && l.contains("杀它的是乙")) == 2,
        s.log.exists(_.contains("还剩 0 个"))
      )
    },
    test("守卫不打人机（用户 12-07 #1721）：目标躲到卫士旁边，猎人照样追杀，卫士不管；猎人碰了卫士卫士也不还手，玩家打卫士照样还手") {
      val s  = Sim()
      val a  = s.join("甲")
      val b  = s.join("乙", at = Some(s.outside))
      b.hp = 1_000_000
      s.order(a, "乙", count = 2)
      s.run(BountyRules.catchUpMs + 500)
      val hs = hunters(s.town)
      val g  = s.town.spawner.spawnMonster(catalog.monster(MonsterName("卫士")).get, None, b.cell.step(Dir.Up), 0).get
      s.town.vitals.damage(g, 1, Some(hs.head.id))
      val calm = !s.town.isEnemy(g, hs.head)
      s.run(20_000)
      s.town.vitals.damage(g, 1, Some(b.id))
      assertTrue(calm, hunters(s.town).size == 2, !g.dead, s.town.isEnemy(g, b), s.board.board(s.town.now).open.map(_.alive) == List(2))
    },
    test("换图：猎人收起来带着血跟到新图，过 bountyCatchUpMs 追上来；旧图上没了") {
      val s = Sim()
      val a = s.join("甲")
      val b = s.join("乙", at = Some(s.outside))
      s.order(a, "乙", count = 2)
      s.run(BountyRules.catchUpMs + 500)
      val hs = hunters(s.town)
      hs.foreach(h => h.hp = h.hp / 2)
      val hp = hs.map(_.hp).sorted
      s.town.roster.transfer(b, CharacterData.start)
      s.settle()
      val w1 = s.where("乙")
      val left = hunters(s.town).size
      s.run(BountyRules.catchUpMs + 500)
      val there = hunters(w1)
      assertTrue(
        w1.mapId == CharacterData.start.map,
        left == 0,
        there.size == 2,
        there.map(_.hp).sorted == hp
      )
    },
    test("下线：猎人收起、停表；隔一阵上线追回来，剩的时间接着算")(Tuning.withTables(oneMinute) {
      val s = Sim()
      val a = s.join("甲")
      val b = s.join("乙", at = Some(s.outside))
      s.order(a, "乙")
      s.run(BountyRules.catchUpMs + 500)
      val data = s.town.leave(b.id).get
      s.settle()
      val gone = hunters(s.town).isEmpty
      val left = s.board.board(s.town.now).open.head
      s.run(2 * wom.termMs) // 离线比整份悬赏的时长还久，计时的话早就到时间了
      val still = s.board.board(s.town.now).open.head.leftMs
      s.town.join(data)
      s.run(BountyRules.catchUpMs + 500)
      assertTrue(
        gone,
        !left.running,
        left.leftMs == wom.termMs - BountyRules.catchUpMs - 500,
        still == left.leftMs,
        hunters(s.town).size == 1
      )
    }),
    test("目标不在线也能下单：不在线时不计时；上线时告诉他、猎人追上来") {
      val s = Sim()
      val a = s.join("甲")
      val d = s.make("乙")
      val ok = s.order(a, "乙")
      s.run(60_000)
      val paused = s.board.board(s.town.now).open.head
      s.town.join(d.copy(place = Place(s.town.mapId, s.outside)))
      s.settle()
      val told = s.notices("乙").exists(_.contains("甲出钱悬赏你"))
      s.run(BountyRules.catchUpMs + 500)
      assertTrue(ok.isEmpty, !paused.running, paused.leftMs == wom.termMs, told, hunters(s.town).size == 1)
    },
    test("到时间：只算目标在线的时间，到了结束、猎人走掉，告诉双方")(Tuning.withTables(oneMinute) {
      val s = Sim()
      val a = s.join("甲")
      val b = s.join("乙", at = Some(s.outside))
      // 目标打不死：撑到时间
      s.order(a, "乙")
      b.stats = b.stats.copy(maxHp = 1_000_000_000)
      b.hp = 1_000_000_000
      s.run(wom.termMs + 1000)
      val board = s.board.board(s.town.now)
      s.run(1000)
      assertTrue(
        board.open.isEmpty,
        board.done.head.outcome == BountyOutcome.Expired,
        hunters(s.town).isEmpty,
        s.notices("甲").exists(_.contains("到时间")),
        s.notices("乙").exists(_.contains("到时间"))
      )
    }),
    test("试炼房：猎人不跟进去、不计时，出来后追上来") {
      val s = Sim()
      val a = s.join("甲")
      val b = s.join("乙", at = Some(s.outside))
      s.order(a, "乙")
      s.run(BountyRules.catchUpMs + 500)
      val room = catalog.data.trialRooms.head
      b.trial = Some(TrialPass(GearTier.Woma, Job.Warrior, s.town.now + 600_000))
      s.town.desk.book(b.charName, s.town.now + 600_000, s.town.now)
      s.town.roster.transfer(b, Place(room, TrialRules.Entry))
      s.settle()
      val w1 = s.where("乙")
      val b1 = s.me("乙")
      b1.stats = b1.stats.copy(maxHp = 10_000_000)
      b1.hp = 10_000_000
      val before = s.board.board(s.town.now).open.head.leftMs
      s.run(BountyRules.catchUpMs + 20_000)
      val inRoom = hunters(w1).size
      val after  = s.board.board(s.town.now).open.head
      assertTrue(w1.mapId == room, inRoom == 0, !after.running, after.leftMs == before)
    },
    test("存盘：登记整份存下来，开服接上（在图上的按活着的个数重来）") {
      val s = Sim()
      val a = s.join("甲")
      s.join("乙", at = Some(s.outside))
      s.order(a, "乙", count = 2)
      s.run(BountyRules.catchUpMs + 500)
      val again = BountyBoard(_ => None, BountyLedger.Off, s.saved)
      val view  = again.board(s.town.now).open
      assertTrue(
        s.saved.open.size == 1 && s.saved.open.head.pack == Pack.Afield,
        view.map(o => (o.target, o.alive, o.running)) == List(("乙", 2, false)),
        again.on("乙").head.pack == Pack.Fresh
      )
    },
    test("公告板：谁都能在使者那里看，列还在追的和结果") {
      val s = Sim()
      val a = s.join("甲")
      val c = s.join("丙")
      s.join("乙", at = Some(s.outside))
      s.order(a, "乙")
      s.got("丙") = Vector.empty
      s.cmd(c, GameCmd.ViewBounties(s.npc.id))
      val seen = s.got("丙").collectFirst { case ServerMsg.Bounties(b) => b }
      assertTrue(seen.exists(_.open.map(_.target) == List("乙")))
    }
  )
