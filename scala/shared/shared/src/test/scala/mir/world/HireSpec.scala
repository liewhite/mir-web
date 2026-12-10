package mir.world

import mir.core.*
import mir.data.*
import mir.model.*
import mir.protocol.*
import mir.rules.{HireRules, ManorRules, Rng, SafeZone, TrialRules}
import mir.terrain.Terrain
import mir.testkit.TestFiles
import mir.tuning.{BotHireTable, BotRankTable, BotTermsRows, Builtin, HireParams, SupplyUse, Tables, Tuning}
import zio.test.*

/**
 * 雇佣兵（#1712）：头领那里雇、钱不够和满额拒绝、换表改上限、到期走、下线上线接着算、换图跟着、进卧龙山庄、不进试炼房（在外面等不计时）、
 * 停服快照不重复、跟进城里、主人死了契约没了；雇佣表的校验。
 */
object HireSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog = Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  /** 盟重、比奇、卧龙山庄、一间试炼房（地图都用全空的格子），换图照服务端那样交给目的地的世界 */
  private final class Sim:
    private val uids  = UidSource.counter(1_000_000)
    private val rooms = TrialRooms(TrialRules.rooms(catalog.data))
    private def open(id: MapId): World =
      val md = catalog.map(id).get
      World(catalog, md, Terrain.open(md.width, md.height), Rng.seeded(7), uids, Millis(0), desk = rooms)
    val town   = open(TrialRules.ExitMap)
    val worlds = scala.collection.mutable.Map(town.mapId -> town)
    def world(id: MapId): World = worlds.getOrElseUpdate(id, { val w = open(id); w.tick(town.now); w })
    val got    = scala.collection.mutable.Map.empty[String, Vector[ServerMsg]].withDefaultValue(Vector.empty)
    /** 各图报给服务端记日志的事（#1882 看雇佣兵的几条） */
    val logs   = scala.collection.mutable.ArrayBuffer.empty[Chronicle]
    def hireLogs: Vector[Chronicle] = logs.toVector.collect { case e @ (_: Chronicle.HireSigned | _: Chronicle.HireEnded) => e }

    def run(ms: Long): Unit = (0L until ms by 50L).foreach { _ =>
      worlds.values.toVector.foreach(w => w.tick(w.now + 50))
      settle()
    }

    def settle(): Unit =
      var again = true
      while again do
        again = false
        worlds.values.toVector.foreach { w =>
          val names = w.players.map(p => p.id -> p.charName).toMap
          val out   = w.flush()
          logs ++= out.chronicle
          out.messages.foreach((id, ms) => names.get(id).foreach(n => got(n) = got(n) ++ ms))
          out.departures.foreach { d =>
            again = true
            val to = world(d.to.map)
            to.join(d.data, d.carried)
          }
        }

    def where(name: String): World = worlds.values.find(_.players.exists(_.charName == name)).get
    def me(name: String): Player = where(name).players.find(_.charName == name).get

    def cmd(p: Player, c: GameCmd): Option[String] =
      got(p.charName) = Vector.empty
      where(p.charName).handle(p.id, c)
      settle()
      got(p.charName).collectFirst { case ServerMsg.Refused(why, _) => why }

    /** 站在头领旁边、带 1 亿金币的新角色 */
    def join(name: String, gold: Int = 100_000_000): (Player, Npc) =
      val n = boss
      val d = CharacterData.newbie(catalog, name, Job.Warrior, Sex.Male, UidSource.counter(name.hashCode.abs.toLong * 1000))
      val p = town.player(town.join(d.copy(place = Place(town.mapId, n.cell.step(Dir.Down))))).get
      p.gold = Gold(gold)
      (p, n)

    def boss: Npc = town.actorsNow.collectFirst { case n: Npc if n.defn.service == MerchantService.Hire => n }.get

    /** 雇 minutes 分钟（默认表里第一个时长），带上此刻的总价 */
    def hire(p: Player, n: Npc, tier: GearTier = GearTier.Woma, job: Job = Job.Taoist, minutes: Int = HireRules.terms.head): Option[String] =
      cmd(p, GameCmd.Hire(n.id, tier, job, minutes, HireRules.price(HireRules.open(tier).toOption.get, minutes)))

  private def hired(w: World, p: Player): Vector[Bot] = w.bots.hirelings(p).map(_._1)
  private def wom = HireRules.open(GearTier.Woma).toOption.get
  /** 默认雇的时长（表里第一个）和它的总价 */
  private def termMs = mir.core.Minutes.ms(HireRules.terms.head.toLong)
  private def cost   = HireRules.price(wom, HireRules.terms.head)

  /** 改 hire-rules.tsv 的上限 */
  private def capped(n: Int): Tables =
    val f = Builtin.files
    Tables.load(f.updated(HireParams.file, f(HireParams.file).replace("hireMax\t3\t", s"hireMax\t$n\t")), catalog).fold(e => throw new AssertionError(e.mkString("；")), identity)

  /** 人机档「雇佣沃玛」改名成「雇佣沃玛二」（雇佣表跟着引用新名字）：换图时旧档名查不到了 */
  private lazy val renamed: Tables =
    val f    = Builtin.files
    val rank = f(BotRankTable.File).split("\n", -1).map(l => if l.startsWith("雇佣沃玛\t") then "雇佣沃玛二" + l.drop("雇佣沃玛".length) else l).mkString("\n")
    val hire = f(BotHireTable.File).replace("\t雇佣沃玛\t", "\t雇佣沃玛二\t")
    Tables.load(f.updated(BotRankTable.File, rank).updated(BotHireTable.File, hire), catalog).fold(e => throw new AssertionError(e.mkString("；")), identity)

  /** 可挑的时长加上 30 天（表的上限）：星王档总价超过身上金币上限（#1891 改按 3 小时计价后 1 周已不超） */
  private lazy val longest: Tables =
    val f = Builtin.files
    val r = f(HireParams.file).split("\n", -1).map { line =>
      val cs = line.split("\t", -1)
      if cs.headOption.contains(HireParams.hireTerms.name) then cs.updated(1, "180 43200").mkString("\t") else line
    }.mkString("\n")
    Tables.load(f.updated(HireParams.file, r), catalog).fold(e => throw new AssertionError(e.mkString("；")), identity)

  /** 雇佣表去掉沃玛档：存档里的沃玛契约放回时作废（#1882） */
  private lazy val gone: Tables =
    val f    = Builtin.files
    val hire = f(BotHireTable.File).split("\n", -1).filterNot(_.contains("\t雇佣沃玛\t")).mkString("\n")
    Tables.load(f.updated(BotHireTable.File, hire), catalog).fold(e => throw new AssertionError(e.mkString("；")), identity)

  /** 每档只雇 1 分钟（#1733：按表里的 60 分钟逐 50 毫秒跑，Node 上一个用例一分多钟） */
  private lazy val oneMinute: Tables = ShortTerms(1, catalog)

  def spec = suite("雇佣兵（#1712）")(
    test("游戏数据和表：盟重安全区外紧贴下边一格有雇佣兵头领（#1739）；六档（沃玛～星王）都有人机档，写了等级、三个职业任挑、经验掉率空着；上限 3") {
      val s = Sim()
      val t = Tuning.current.botHire.hire
      assertTrue(
        HireRules.terms == List(180, 360, 1440, 10080),
        HireRules.terms.map(HireRules.termText) == List("3小时", "6小时", "1天", "1周"),
        catalog.merchants.count(m => m.service == MerchantService.Hire && m.map == TrialRules.ExitMap) == 1,
        !SafeZone.covers(s.town.mapId, s.boss.cell), SafeZone.covers(s.town.mapId, s.boss.cell.step(Dir.Up)),
        t.offered.map(_._1) == GearTier.values.toList,
        t.rows.values.forall(r => Tuning.current.botRanks(r.rank).exists(rk => rk.level.isDefined && rk.pickable && rk.spoils.isEmpty)),
        HireRules.max == 3,
        BotHireTable.check(Tuning.current.botHire, Tuning.current.botRanks).isEmpty
      )
    },
    test("表的校验：引用的人机档没有、没写等级、一组不是这个职业都报错") {
      val all   = Tuning.current.botHire
      val t     = all.hire
      val ranks = Tuning.current.botRanks
      val wom0  = t.rows(GearTier.Woma)
      def with_(rank: String) = all.copy(hire = BotTermsRows(t.rows.updated(GearTier.Woma, wom0.copy(rank = rank))))
      assertTrue(
        BotHireTable.check(with_("没有这档"), ranks).exists(_.contains("没有")),
        BotHireTable.check(with_("试炼沃玛"), ranks).exists(_.contains("等级要写")),
        BotHireTable.check(with_("护卫"), ranks).exists(e => e.contains("战士|法师|道士")),
        BotHireTable.check(with_("赏金沃玛"), ranks).exists(e => e.contains("要空着（有主人的死了谁也不给）"))
      )
    },
    test("雇一个：扣价钱，刷在身边（城里也能站）、认主、跟着走；界面上列出名字、血、几点到期") {
      val s      = Sim()
      val (p, n) = s.join("甲")
      val why    = s.hire(p, n)
      val bs     = hired(s.town, p)
      val b      = bs.head
      s.run(3000)
      val st = s.town.visibility.selfView(p).status.hirelings
      assertTrue(
        why.isEmpty,
        p.gold == Gold(100_000_000 - cost.toInt),
        bs.size == 1,
        b.master.contains(p.id),
        b.charName == "沃玛道士【雇】",
        b.level == 40,
        b.cell.chebyshev(p.cell) <= 3,
        st.size == 1 && st.head.name == b.charName && st.head.endsAt.contains(Millis(0) + termMs) && st.head.hp > 0,
        // 道士开局带满宝宝（随从的随从）
        s.town.retinue.retinueOf(p).count(_.isInstanceOf[Monster]) == 4
      )
    },
    test("钱不够、价钱对不上（换了表）、离头领太远：都拒绝，不扣钱、不刷人") {
      val s      = Sim()
      val (p, n) = s.join("甲", gold = cost.toInt - 1)
      val poor   = s.hire(p, n)
      p.gold = Gold(100_000_000)
      val stale = s.cmd(p, GameCmd.Hire(n.id, GearTier.Woma, Job.Warrior, HireRules.terms.head, cost + 1))
      s.town.grid.teleportActor(p, Cell(n.cell.x + 15, n.cell.y + 15))
      val far = s.hire(p, n)
      assertTrue(
        poor.exists(_.contains("金币不足")),
        stale.exists(_.contains("价钱变了")),
        far.exists(_.contains("太远")),
        p.gold == Gold(100_000_000),
        hired(s.town, p).isEmpty
      )
    },
    test("挑时长（#1744、#1891）：总价 = 单价 × 分钟 ÷ 计价分钟（表里 180 = 每 3 小时）、跟挑的时长；3 小时起租，1 小时、表里没有的时长拒绝；总价超过金币上限照样报价、只提示金币不足") {
      val s      = Sim()
      val (p, n) = s.join("甲")
      val three  = s.hire(p, n, minutes = 180)
      val st     = s.town.visibility.selfView(p).status.hirelings
      val star   = HireRules.open(GearTier.Star).toOption.get
      val week   = HireRules.price(star, 10_080)
      p.gold = Gold(Int.MaxValue)
      val (month, rich) = Tuning.withTables(longest) {
        (HireRules.price(star, 43_200), s.hire(p, n, tier = GearTier.Star, minutes = 43_200))
      }
      val hour  = s.cmd(p, GameCmd.Hire(n.id, GearTier.Woma, Job.Warrior, 60, (wom.price.value.toLong + 2) / 3))
      val odd   = s.cmd(p, GameCmd.Hire(n.id, GearTier.Woma, Job.Warrior, 120, (wom.price.value.toLong * 2 + 2) / 3))
      assertTrue(
        HireRules.priceMinutes == 180,
        HireRules.priceSpanText == "3小时",
        HireRules.terms == List(180, 360, 1440, 10_080),
        wom.price == Gold(1_500_000),
        three.isEmpty,
        st.size == 1 && st.head.endsAt.contains(Millis(0) + 3 * 3_600_000L),
        HireRules.price(wom, 180) == wom.price.value.toLong,
        HireRules.price(wom, 360) == 2L * wom.price.value,
        HireRules.price(wom, 1440) == 8L * wom.price.value,
        week == 56L * star.price.value,
        month == 240L * star.price.value && month > Int.MaxValue,
        rich.exists(_.contains("金币不足")),
        hour.exists(_.contains("没有这个时长")),
        odd.exists(_.contains("没有这个时长")),
        p.gold == Gold(Int.MaxValue),
        hired(s.town, p).size == 1
      )
    },
    test("满额：雇满 3 个第 4 个拒绝；换表把上限改成 1，已雇的 3 个不赶走、还是不能再雇；改成 5 能再雇") {
      val s      = Sim()
      val (p, n) = s.join("甲")
      val three  = List(Job.Warrior, Job.Wizard, Job.Taoist).map(j => s.hire(p, n, job = j))
      val fourth = s.hire(p, n)
      val (kept, low) = Tuning.withTables(capped(1)) {
        s.run(500)
        (hired(s.town, p).size, s.hire(p, n))
      }
      val more = Tuning.withTables(capped(5))(s.hire(p, n))
      assertTrue(
        three.forall(_.isEmpty),
        fourth.exists(_.contains("最多同时雇 3 个")),
        kept == 3,
        low.exists(_.contains("最多同时雇 1 个")),
        more.isEmpty,
        hired(s.town, p).size == 4
      )
    },
    test("到期：雇佣期满告诉主人、人和宝宝一起走掉，存档里不再有契约")(Tuning.withTables(oneMinute) {
      val s      = Sim()
      val (p, n) = s.join("甲")
      s.hire(p, n)
      s.run(termMs - 1000)
      val still = hired(s.town, p).size
      s.got("甲") = Vector.empty
      s.run(2000)
      val told = s.got("甲").exists { case ServerMsg.Notice(t, _) => t.contains("雇佣期满"); case _ => false }
      assertTrue(
        still == 1,
        hired(s.town, p).isEmpty,
        told,
        s.town.retinue.retinueOf(p).isEmpty,
        p.followers.isEmpty, // #1737 第 13 条：到期走掉后主人的随从名单里也没它（#1747 补测）
        s.town.roster.snapshot(p).hires.isEmpty
      )
    }),
    test("下线：人机消失、存档记着剩多久；隔一阵上线回到身边，接着算剩下的（离线不计时）")(Tuning.withTables(oneMinute) {
      val s      = Sim()
      val (p, n) = s.join("甲")
      s.hire(p, n)
      s.run(20_000)
      val data = s.town.leave(p.id).get
      s.settle()
      val gone = s.town.characters.collect { case b: Bot => b }.isEmpty
      s.run(2 * termMs) // 离线比整个雇佣期还长，计时的话早就到期了
      val q = s.town.player(s.town.join(data)).get
      s.settle()
      val back = s.town.bots.hirelings(q)
      assertTrue(
        gone,
        data.hires.size == 1 && data.hires.head.leftMs == termMs - 20_000,
        back.size == 1,
        back.head._2.clock.left(s.town.now) == termMs - 20_000,
        back.head._1.master.contains(q.id)
      )
    }),
    test("换图：跟到新图（血、契约照旧、只一个），去卧龙山庄也跟着进") {
      val s      = Sim()
      val (p, n) = s.join("甲")
      s.hire(p, n)
      s.run(1000)
      val b0 = hired(s.town, p).head
      b0.hp = b0.hp - 1
      val hp = b0.hp
      s.town.roster.transfer(p, CharacterData.start)
      s.settle()
      val w1   = s.where("甲")
      val p1   = s.me("甲")
      val got1 = w1.bots.hirelings(p1)
      val (left1, hp1) = (got1.head._2.clock.left(w1.now), got1.head._1.hp)
      w1.roster.transfer(p1, Place(ManorRules.venues.head.map, ManorRules.venues.head.entry))
      s.settle()
      val w2 = s.where("甲")
      val p2 = s.me("甲")
      assertTrue(
        w1.mapId == CharacterData.start.map,
        got1.size == 1,
        hp1 == hp,
        left1 == termMs - 1000,
        w2.mapId == ManorRules.venues.head.map,
        hired(w2, p2).size == 1,
        hired(s.town, p).isEmpty
      )
    },
    test("换图时档已不在表里（换表改了名，#1747）：有契约的照现在的雇佣表重雇（新档、满血、接着算剩下的时长、会喝药），没契约的跟来的不放回") {
      val s      = Sim()
      val (p, n) = s.join("甲")
      s.hire(p, n)
      s.run(1000)
      val b0 = hired(s.town, p).head
      b0.hp = b0.hp - 1
      val tag = s.town.bots.enlist("雇佣沃玛", Job.Warrior, p)
      val (got, all, mp) = Tuning.withTables(renamed) {
        s.town.roster.transfer(p, CharacterData.start)
        s.settle()
        val w1 = s.where("甲")
        val p1 = s.me("甲")
        (w1.bots.hirelings(p1), w1.characters.collect { case b: Bot => b }, w1.bots.hirelings(p1).headOption.map(_._1.drugs))
      }
      assertTrue(
        tag.isDefined,
        got.size == 1,
        all.size == 1,
        got.head._1.rank.contains("雇佣沃玛二"),
        got.head._1.hp == got.head._1.maxHp,
        got.head._2.clock.left(s.where("甲").now) == termMs - 1000,
        mp.exists(_.contains(SupplyUse.Hp))
      )
    },
    test("试炼房：雇佣兵在外面等（不在房里、不计时，界面上写着在等），出来回到身边接着算") {
      val s      = Sim()
      val (p, n) = s.join("甲")
      s.hire(p, n)
      s.run(1000)
      val room = catalog.data.trialRooms.head
      // 带着凭证进房（没凭证会被直接送回盟重）
      p.trial = Some(TrialPass(GearTier.Woma, Job.Warrior, s.town.now + 600_000))
      s.town.desk.book(p.charName, s.town.now + 600_000, s.town.now)
      s.town.roster.transfer(p, Place(room, TrialRules.Entry))
      s.settle()
      val w1 = s.where("甲")
      val p1 = s.me("甲")
      val inRoom = hired(w1, p1).size
      val waiting = w1.visibility.selfView(p1).status.hirelings
      p1.stats = p1.stats.copy(maxHp = 10_000_000)
      p1.hp = 10_000_000
      s.run(20_000)
      w1.roster.transfer(p1, Place(s.town.mapId, s.boss.cell.step(Dir.Down)))
      s.settle()
      val p2 = s.me("甲")
      val back = s.town.bots.hirelings(p2)
      assertTrue(
        w1.mapId == room,
        inRoom == 0,
        p1.parkedHires.size == 1,
        waiting.size == 1 && waiting.head.endsAt.isEmpty && waiting.head.leftMs == termMs - 1000,
        back.size == 1,
        back.head._2.clock.left(s.town.now) == termMs - 1000,
        p2.parkedHires.isEmpty
      )
    },
    test("停服快照：存档和带着走的都有这份契约，重连只放回一个") {
      val s      = Sim()
      val (p, n) = s.join("甲")
      s.hire(p, n)
      s.run(1000)
      val carried = s.town.carriedOf(p.id).get
      val data    = s.town.leave(p.id).get
      s.settle()
      val q = s.town.player(s.town.join(data, carried)).get
      s.settle()
      assertTrue(
        carried.retainers.flatMap(_.hire).size == 1,
        data.hires.size == 1,
        s.town.bots.hirelings(q).size == 1,
        s.town.characters.collect { case b: Bot => b }.size == 1
      )
    },
    test("主人在城里：雇佣兵跟着走进安全区（不卡在边上）") {
      val s      = Sim()
      val (p, n) = s.join("甲")
      // 头领在安全区外紧贴下边一格（#1739）：在他身边雇好，走远一点，再走进城里头领正上方 6 格处
      val home   = Cell(n.cell.x, n.cell.y - 6)
      s.hire(p, n)
      val out = Cell(home.x + 20, home.y + 20)
      s.town.grid.teleportActor(p, out)
      s.town.retinue.gather(p, out)
      s.run(2000)
      s.town.grid.teleportActor(p, home)
      s.run(15_000)
      val b = hired(s.town, p).head
      assertTrue(!SafeZone.covers(s.town.mapId, out), SafeZone.covers(s.town.mapId, home), SafeZone.covers(s.town.mapId, b.cell), b.cell.chebyshev(home) <= 3)
    },
    test("日志（#1882）：雇用记谁、哪档、职业、多久、花多少、雇着几个；到期记一条结束")(Tuning.withTables(oneMinute) {
      val s      = Sim()
      val (p, n) = s.join("甲")
      s.hire(p, n)
      s.hire(p, n, job = Job.Warrior)
      val names = hired(s.town, p).map(_.charName)
      s.run(termMs + 1000)
      assertTrue(
        s.hireLogs == Vector(
          Chronicle.HireSigned("甲", names(0), GearTier.Woma, Job.Taoist, HireRules.terms.head, cost, 1),
          Chronicle.HireSigned("甲", names(1), GearTier.Woma, Job.Warrior, HireRules.terms.head, cost, 2),
          Chronicle.HireEnded("甲", names(0), GearTier.Woma, Job.Taoist, 0L, HireEnd.Expired),
          Chronicle.HireEnded("甲", names(1), GearTier.Woma, Job.Warrior, 0L, HireEnd.Expired)
        )
      )
    }),
    test("日志（#1882）：战死记谁打死的和契约还剩多久；主人死了跟着死另记；上线时这档不雇了记作废") {
      val s      = Sim()
      val (p, n) = s.join("甲")
      s.hire(p, n)
      s.hire(p, n, job = Job.Warrior)
      s.run(1000)
      val Vector(b1, b2) = hired(s.town, p)
      val (q, _) = s.join("乙")
      s.town.vitals.damage(b1, b1.hp, Some(q.id))
      s.settle()
      s.town.vitals.killWithoutReward(p)
      s.settle()
      val ends = s.hireLogs.collect { case e: Chronicle.HireEnded => e }
      // 存档里的契约放回身边时这档不雇了
      val (r, _) = s.join("丙")
      s.logs.clear()
      Tuning.withTables(gone)(s.town.bots.rehire(r, Hireling(1L, GearTier.Woma, Job.Wizard, 5000L)))
      s.settle()
      assertTrue(
        ends == Vector(
          Chronicle.HireEnded("甲", b1.charName, GearTier.Woma, Job.Taoist, termMs - 1000, HireEnd.Slain(Some("「乙」"))),
          Chronicle.HireEnded("甲", b2.charName, GearTier.Woma, Job.Warrior, termMs - 1000, HireEnd.MasterDied)
        ),
        s.hireLogs == Vector(Chronicle.HireEnded("丙", "沃玛法师", GearTier.Woma, Job.Wizard, 5000L, HireEnd.Withdrawn))
      )
    },
    test("日志（#1882）：雇佣兵和它的宝宝打的，boss 死亡的「最后一下」写明是主人的哪个雇佣兵；主人亲手打的只写主人") {
      val s      = Sim()
      val (p, n) = s.join("甲")
      s.hire(p, n)
      s.run(1000)
      val b    = hired(s.town, p).head
      val pet  = s.town.retinue.retinueOf(p).collectFirst { case m: Monster => m }.get
      val at   = p.cell.step(Dir.Right).step(Dir.Right)
      def boss = s.town.spawner.spawnMonster(catalog.monster(MonsterName("牛魔王")).get, None, at, 0).get
      val whos = List[Actor](b, pet, p).map { hit =>
        val m = boss
        s.logs.clear()
        s.town.vitals.damage(m, m.hp, Some(hit.id))
        s.settle()
        s.logs.collectFirst { case e: Chronicle.BossSlain => e.killer }.flatten
      }
      val tag = s"甲的雇佣兵${b.charName}"
      assertTrue(whos == List(Some(tag), Some(tag), Some("甲"))) &&
      assertTrue(s.town.retinue.blame(b).contains(tag))
    },
    test("主人死了雇佣兵跟着死、契约没了，告诉主人") {
      val s      = Sim()
      val (p, n) = s.join("甲")
      s.hire(p, n)
      s.got("甲") = Vector.empty
      s.town.vitals.killWithoutReward(p)
      s.settle()
      assertTrue(
        hired(s.town, p).isEmpty,
        s.town.roster.snapshot(p).hires.isEmpty,
        s.got("甲").exists { case ServerMsg.Notice(t, _) => t.contains("雇佣兵"); case _ => false }
      )
    }
  )
