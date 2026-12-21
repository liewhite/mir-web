package mir.world

import mir.core.*
import mir.data.*
import mir.model.*
import mir.protocol.*
import mir.rules.{BotSquads, Drugs, ManorRules, Paralysis, RandomMove, Rng, SpellRules, TamedBan}
import mir.terrain.Terrain
import mir.testkit.TestFiles
import mir.tuning.{BotDropTable, BotRankTable, BotSpot, BotSpotTable, Builtin, SpotBeat, Tables, Tuning}
import zio.json.*
import zio.test.*

/** 卧龙山庄（#1570）：卧龙笔记收门票放人、开关和放行账号、开图按人机站点表（#1626 起各图通用）放各组人机、全组仇恨和追出地盘回来、死了补齐、掉火龙珠、图里的规矩、麻痹戒指、火龙珠。 */
object ManorSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  private lazy val manorDef = catalog.map(ManorRules.venues.head.map).get
  private val town = MapId("3")

  private def open(id: MapId, seed: Long = 1): World =
    val md = catalog.map(id).get
    World(catalog, md, Terrain.open(md.width, md.height), Rng.seeded(seed), UidSource.counter(1_000_000), Millis(0))

  /**
   * 测奖励机制用的各档奖励（名号 → 经验、每件装备掉率%）和人机爆率表（庄主必掉一颗火龙珠）：不跟内置表走，
   * 内置表的值用户会改（12-03 #1607 测强度期间全设 0，#1611 改正式值）。
   */
  private val rewards = Map("护卫" -> List("300000", "0.5"), "庄主" -> List("5000000", "5"))
  private val Orb     = ItemName("火龙珠")
  private val botDrops = List("人机\t职业\t物品\t掉率\t数量\t次数", "庄主\t\t火龙珠\t1\t1\t1").mkString("", "\n", "\n")

  /** bot-ranks.tsv 里 rewards 列出的档换上测试用的奖励（经验、每件装备掉率% 是第 5、6 列） */
  private def ranksWithRewards: String =
    Builtin.files(BotRankTable.File).split("\n").map { l =>
      val c = l.split("\t", -1).toList
      rewards.get(c.head).filter(_ => !l.startsWith("#")).fold(l)(r => (c.take(4) ++ r ++ c.drop(6)).mkString("\t"))
    }.mkString("\n")

  /** 山庄图上的一个守点站点 */
  private def spot(rank: String, at: Cell, range: Int = 12, groups: Int = 1): BotSpot = BotSpot(manorDef.id, "卧龙山庄", rank, SpotBeat.Hold(at), range, groups, 10,
      // 补齐照内置站点表：庄主 60 分钟，其余 15 分钟
      Some(mir.tuning.BotRefill((if rank == "庄主" then 60 else 15) * 60_000L, 0)))

  /** 内置表改几处：manor.tsv 的整行换掉、站点换成 spots、人机档表再经 ranks 改；各档奖励用 rewards */
  private def tables(manorEdits: (String, String)*)(spots: Option[Vector[BotSpot]] = None, ranks: String => String = identity): Tables =
    val text = manorEdits.foldLeft(Builtin.files("manor.tsv")) { case (t, (k, v)) =>
      t.split("\n").map(l => if l.startsWith(s"$k\t") then (k :: v :: l.split("\t").toList.drop(2)).mkString("\t") else l).mkString("\n")
    }
    val files = Builtin.files.updated("manor.tsv", text).updated(BotRankTable.File, ranks(ranksWithRewards)).updated(BotDropTable.File, botDrops)
    val t     = Tables.decode(files).fold(e => throw new AssertionError(e.mkString("；")), identity)
    spots.fold(t)(s => t.updated(BotSpotTable)(BotSpotTable(s)))

  private def join(w: World, name: String, at: Cell, account: Option[String] = None, level: Int = 50, job: Job = Job.Warrior): Player =
    val d = CharacterData.newbie(catalog, name, job, Sex.Male, UidSource.counter(name.hashCode.abs.toLong * 1000))
    val p = w.player(w.join(d.copy(place = Place(w.mapId, at), level = level), Carried(), account)).get
    p.stats = p.stats.copy(maxHp = 10_000_000)
    p.hp = 10_000_000
    p.arrivedAt = Millis(-mir.rules.Pk.ArrivalGraceMs)
    p

  private def run(w: World, ms: Long, step: Long = 50): Unit = (0L until ms by step).foreach { _ =>
    w.tick(w.now + step)
    w.flush(): Unit
  }

  private def bots(w: World): Vector[Bot] = w.characters.collect { case b: Bot => b }

  /** 一个护卫站点（一组道法战三人） */
  private lazy val oneGuard = Some(Vector(spot("护卫", Cell(100, 100))))

  def spec = suite("卧龙山庄（#1570）")(
    test("游戏数据和表：山庄图、小地图、盟重卧龙笔记；各站点在图内，庄主穿星王套和麻痹戒指") {
      def rank(k: String) = BotSquads.rank(k).get
      val lord  = BotSquads.outfit(rank("庄主"), Job.Warrior, Sex.Male)
      val spots = Tuning.current.botSpots.on(manorDef.id)
      assertTrue(
        manorDef.width == 250, catalog.data.minimaps.get(manorDef.id).contains(302),
        catalog.merchants.count(m => m.service == MerchantService.Manor && m.map == town) == 3, // 卧龙笔记、火龙将军、藏宝图（#2216）
        Tables.check(Tables.builtin, catalog).isEmpty,
        spots.groupBy(_.rank).view.mapValues(_.map(_.groups).sum).toMap == Map("护卫" -> 10, "将军" -> 13, "护法" -> 6, "长老" -> 3, "庄主" -> 1), // 12-09 #1810 路线外空地补 11 组
        spots.forall(_.beat match { case SpotBeat.Hold(_) => true; case _ => false }),
        rank("长老").jobs == List(Job.Warrior, Job.Wizard, Job.Taoist), rank("庄主").jobs == List(Job.Warrior, Job.Wizard, Job.Taoist), // 12-03 #1627 庄主和星王长老并成三个庄主
        BotSquads.outfit(rank("庄主"), Job.Wizard, Sex.Female).get(EquipSlot.Weapon).contains(ItemName("星王魔剑")),
        lord.get(EquipSlot.RingR).contains(ItemName("麻痹戒指")), lord.get(EquipSlot.Weapon).contains(ItemName("星王圣剑")),
        catalog.item(ItemName("火龙珠")).exists(_.kind == ItemKind.ExpOrb(100_000_000L))
      )
    },
    test("卧龙笔记：没开放时只放行表里的账号；够 45 级、交门票（这里写成 100 万）传到入口") {
      Tuning.withTables(tables("manorOpen" -> "0", "manorFee" -> "1000000")()) {
        val w   = open(town)
        val npc = w.actorsNow.collectFirst { case n: Npc if n.defn.name == "卧龙笔记" => n }.get
        def tryIn(p: Player): Vector[String] =
          w.handle(p.id, GameCmd.EnterManor(npc.id))
          w.flush().messages.getOrElse(p.id, Vector.empty).collect { case ServerMsg.Refused(why, _) => why }
        val stranger = join(w, "路人", npc.cell.step(Dir.Down), Some("someone"))
        stranger.gold = Gold(2_000_000)
        val low = join(w, "小号", npc.cell.step(Dir.Left), Some("liewhite2"), level = 44)
        low.gold = Gold(2_000_000)
        val poor = join(w, "穷人", npc.cell.step(Dir.Right), Some("LieWhite"))
        poor.gold = Gold(999_999)
        val me = join(w, "我", npc.cell.step(Dir.Up), Some("liewhite"))
        me.gold = Gold(1_500_000)
        val r1 = tryIn(stranger)
        val r2 = tryIn(low)
        val r3 = tryIn(poor)
        w.handle(me.id, GameCmd.EnterManor(npc.id))
        val out = w.flush()
        val went = out.departures.find(_.player == me.id)
        assertTrue(
          r1.exists(_.contains("还没开放")), r2.exists(_.contains("45 级")), r3.exists(_.contains("金币不够")),
          went.exists(d => d.to == Place(manorDef.id, Cell(215, 206))), me.gold == Gold(500_000)
        )
      }
    },
    test("开关打开后谁都能进") {
      Tuning.withTables(tables("manorOpen" -> "1", "manorFee" -> "1000000")()) {
        val w   = open(town)
        val npc = w.actorsNow.collectFirst { case n: Npc if n.defn.name == "卧龙笔记" => n }.get
        val p   = join(w, "路人", npc.cell.step(Dir.Down), None)
        p.gold = Gold(1_000_000)
        w.handle(p.id, GameCmd.EnterManor(npc.id))
        assertTrue(w.flush().departures.exists(_.player == p.id), p.gold == Gold.zero)
      }
    },
    test("开图按表放人机：名字、等级、穿戴、放大倍数和走跑快慢照各档；包裹里只带慢回的药") {
      val w  = open(manorDef.id)
      val bs = bots(w)
      val lord   = bs.find(_.charName == "卧龙庄主【战】").get
      val elder  = bs.find(_.charName == "卧龙长老【道】").get
      val guard  = bs.find(_.charName == "卧龙护卫【战】").get
      val star   = bs.find(_.charName == "卧龙庄主【道】").get
      val bagged = elder.bag.flatten.map(_.name).toSet
      assertTrue(
        bs.size == (10 + 13 + 6 + 3) * 3 + 3,
        star.level == 80, star.worn.get(EquipSlot.Weapon).map(_.name).contains(ItemName("星王道剑")),
        lord.level == 80, lord.scalePct == 150, lord.gait.contains(Gait(450, 450)),
        lord.worn.get(EquipSlot.RingR).map(_.name).contains(ItemName("麻痹戒指")),
        lord.look.asInstanceOf[Look.Human].scale == 150,
        guard.level == 45, guard.scalePct == 100, elder.level == 60,
        bagged.contains(ItemName("强效金创药")), !bagged.contains(ItemName("万年雪霜")),
        elder.bag.flatten.find(_.name == ItemName("强效金创药")).exists(_.count == 9999),
        elder.followers.nonEmpty
      )
    },
    test("一个挨打全组都打他；人跑出地盘就放下目标回去") {
      Tuning.withTables(tables()(oneGuard)) {
        val w  = open(manorDef.id)
        val bs = bots(w)
        val p  = join(w, "勇士", Cell(100, 125)) // 离站点 25 格，不在任何人机的视线里
        run(w, 2_000)
        val calm = bs.forall(b => w.bots.targetOf(b).isEmpty)
        w.grid.teleportActor(p, Cell(100, 111))
        val one = bs.head
        w.vitals.strike(Some(p), one, Blow(Defence.Pierce, 1)): Unit
        run(w, 1_000)
        val all = bs.forall(b => w.bots.targetOf(b).contains(p.id))
        w.grid.teleportActor(p, Cell(100, 140))
        run(w, 2_000)
        val dropped = bs.forall(b => w.bots.targetOf(b).isEmpty)
        assertTrue(calm, all, dropped)
      }
    },
    test("各自选目标（#1591）：站在警戒圈外放魔法也被追打，身边 10 格内的人机一起记仇、远处站点的不管；跑出范围 + 施法距离就放下") {
      val spots = Some(Vector(spot("护卫", Cell(100, 100)), spot("护卫", Cell(100, 140))))
      Tuning.withTables(tables()(spots)) {
        val w    = open(manorDef.id)
        val all  = bots(w)
        val (near, far) = all.partition(_.cell.chebyshev(Cell(100, 100)) <= 12)
        val p    = join(w, "法师", Cell(100, 115), job = Job.Wizard) // 离站点 15 格：警戒圈 12 格外、12 + 8 格内
        run(w, 2_000)
        val calm = all.forall(b => w.bots.targetOf(b).isEmpty) // 没打过它们的不理
        w.vitals.strike(Some(p), near.head, Blow(Defence.Pierce, 1)): Unit
        run(w, 6_000)
        val chased = near.forall(b => w.bots.targetOf(b).contains(p.id))
        val hurt   = p.hp < p.maxHp
        val aloof  = far.forall(b => w.bots.targetOf(b).isEmpty)
        w.grid.teleportActor(p, Cell(100, 75)) // 离站点 25 格：超出 12 + 8
        run(w, 2_000)
        val dropped = near.forall(b => w.bots.targetOf(b).isEmpty)
        assertTrue(near.size == 3, far.size == 3, calm, chased, hurt, aloof, dropped)
      }
    },
    test("警戒：站点范围里有人就各自去打，没人挨打也一样") {
      Tuning.withTables(tables()(oneGuard)) {
        val w  = open(manorDef.id)
        val bs = bots(w)
        val p  = join(w, "路人", Cell(100, 110))
        run(w, 2_000)
        assertTrue(bs.forall(b => w.bots.targetOf(b).contains(p.id)))
      }
    },
    test("站点表：同一图同一名号同一坐标写两行报错；图名、名号写错也不要") {
      val spots = Builtin.files(BotSpotTable.File)
      // 内置表第一个站点再写一遍（不点名坐标，站点重排时不用跟着改）
      val first = spots.linesIterator.filterNot(_.startsWith("#")).drop(1).next()
      val cols  = first.split('\t')
      val dup   = Tables.decode(Builtin.files.updated(BotSpotTable.File, spots + first + "\n"))
      def bad(row: String) = Tables.load(Builtin.files.updated(BotSpotTable.File, spots + row + "\n"), catalog).left.getOrElse(Nil)
      assertTrue(
        dup.left.exists(_.exists(e => e.contains(s"${cols(0)} ${cols(2)} ${cols(3)},${cols(4)} 写了 2 行"))),
        bad("HERO1\t卧龙\t护卫\t10\t10\t5\t1\t\t10\t15\t0").exists(_.contains("地图 HERO1 叫「卧龙山庄」")),
        bad("HERO1\t卧龙山庄\t门卫\t10\t10\t5\t1\t\t10\t15\t0").exists(_.contains("名号「门卫」bot-ranks.tsv 里没有")),
        bad("HERO1\t卧龙山庄\t护卫\t10\t10\t5\t1\t10,9999\t10\t15\t0").exists(_.contains("超出 HERO1")),
        Tables.swapErrors(Tables.builtin, tables("manorMinLevel" -> "50")()).isEmpty
      )
    },
    test("一组死光：归属者拿经验，过 15 分钟整组补齐") {
      Tuning.withTables(tables()(oneGuard)) {
        val w  = open(manorDef.id)
        val p  = join(w, "勇士", Cell(100, 140))
        val bs = bots(w)
        val lv = p.level
        val ex = p.exp.value
        bs.foreach { b =>
          w.vitals.strike(Some(p), b, Blow(Defence.Pierce, 1)): Unit
          w.vitals.damage(b, b.hp, Some(p.id))
        }
        val gained = p.level > lv || p.exp.value > ex
        run(w, 14 * 60_000, 1_000)
        val before = bots(w).count(!_.dead)
        run(w, 2 * 60_000, 1_000)
        val after = bots(w).filter(!_.dead)
        assertTrue(bs.forall(_.dead), gained, before == 0, after.size == 3, after.forall(_.cell.chebyshev(Cell(100, 100)) <= 12))
      }
    },
    test("换表改了一档的「一组」或名字模板：站点上的这组撤掉按新表满血重刷；没改的组原样接着用（#1629）") {
      /** 护卫那一行的名字模板（第 2 列）、一组（第 3 列）换掉 */
      def guards(name: String, jobs: String)(text: String): String =
        text.split("\n").map { l =>
          val c = l.split("\t", -1)
          if c.head == "护卫" then c.updated(1, name).updated(2, jobs).mkString("\t") else l
        }.mkString("\n")
      val w = Tuning.withTables(tables()(oneGuard))(open(manorDef.id))
      val hurt = bots(w).find(_.job == Job.Warrior).get
      w.vitals.damage(hurt, 1, None)
      val same = Tuning.withTables(tables()(oneGuard)) {
        w.retune()
        bots(w)
      }
      val solo = Tuning.withTables(tables()(oneGuard, guards("卧龙护卫【{职}】", "战士"))) {
        w.retune()
        bots(w)
      }
      val renamed = Tuning.withTables(tables()(oneGuard, guards("山庄卫兵【{职}】", "战士"))) {
        w.retune()
        run(w, 100)
        bots(w)
      }
      assertTrue(
        same.size == 3, same.exists(_ eq hurt), hurt.hp < hurt.stats.maxHp,
        solo.map(_.charName) == Vector("卧龙护卫【战】"), !solo.exists(_ eq hurt), solo.forall(b => b.hp == b.stats.maxHp),
        solo.forall(_.cell.chebyshev(Cell(100, 100)) <= 12),
        renamed.map(_.charName) == Vector("山庄卫兵【战】"), w.garrisonSpots.isEmpty
      )
    },
    test("打死庄主：身上每件 5% 掉，火龙珠必掉一颗，带归属者的保护") {
      Tuning.withTables(tables()(Some(Vector(spot("庄主", Cell(75, 75)))))) {
        val w    = open(manorDef.id)
        val p    = join(w, "勇士", Cell(75, 100))
        val lord = bots(w).head
        w.vitals.strike(Some(p), lord, Blow(Defence.Pierce, 1)): Unit
        w.vitals.damage(lord, lord.hp, Some(p.id))
        val orbs = w.groundItems.collect { case g @ GroundItem(_, _, Loot.Item(it), _, _) if it.name == Orb => g }
        assertTrue(lord.dead, orbs.size == 1, orbs.forall(_.warden.contains("勇士")))
      }
    },
    test("boss报告档（庄主）：开图、死了、补齐各报一条日志，现状列出这组（#1620）；没写 boss报告的档（护卫）不报") {
      Tuning.withTables(tables()(Some(Vector(spot("庄主", Cell(75, 75)), spot("护卫", Cell(100, 140)))))) {
        val w      = open(manorDef.id)
        val opened = w.flush().chronicle
        val p      = join(w, "勇士", Cell(75, 100))
        // 12-03 #1627 起庄主一组三个（战法道），三个都打死
        val lords  = Vector("卧龙庄主【战】", "卧龙庄主【法】", "卧龙庄主【道】")
        val guard  = bots(w).find(_.charName.startsWith("卧龙护卫")).get
        (lords.map(n => bots(w).find(_.charName == n).get) :+ guard).foreach { b =>
          w.vitals.strike(Some(p), b, Blow(Defence.Pierce, 1)): Unit
          // 法师庄主戴护身戒指（#1731），掉血先扣蓝，打到死为止
          while !b.dead do w.vitals.damage(b, b.hp, Some(p.id))
        }
        val t0    = w.now
        val due   = t0 + 60 * 60_000L // 庄主补齐 60 分钟（12-03 #1627，原 120）
        val died  = w.flush().chronicle
        val dead  = w.garrisonSpots
        val later = (0 until 61 * 60).flatMap { _ =>
          w.tick(w.now + 1_000)
          w.flush().chronicle
        }
        val slain = died.collect { case e: Chronicle.GarrisonSlain => e }
        assertTrue(
          opened == Vector(Chronicle.GarrisonMustered(Cell(75, 75), lords)),
          slain.map(_.name) == lords,
          slain.forall(e =>
            e.owner.contains("勇士") && e.killer.contains("勇士") && e.lost.exists(_.name == Orb) && e.refillAt.contains(due)
          ),
          dead == Vector(GarrisonSpot("庄主", Cell(75, 75), lords.map(GarrisonMember(_, None)), Some(due))),
          later.collect { case e: Chronicle.GarrisonMustered => e } == Vector(Chronicle.GarrisonMustered(Cell(75, 75), lords)),
          w.garrisonSpots.flatMap(_.members).forall(_.alive.isDefined),
          w.garrisonSpots.forall(_.refillAt.isEmpty)
        )
      }
    },
    test("停服快照（#1748）：死光的庄主组、死了一个的护卫组开服后照样缺人，到原来的补齐时刻才补；开服只报留下的人刷出；旧快照照表满员放") {
      Tuning.withTables(tables()(Some(Vector(spot("庄主", Cell(75, 75)), spot("护卫", Cell(100, 100)))))) {
        val w1    = open(manorDef.id)
        val p     = join(w1, "勇士", Cell(75, 100))
        val lords = bots(w1).filter(_.charName.startsWith("卧龙庄主"))
        val guard = bots(w1).find(_.charName.startsWith("卧龙护卫")).get
        (lords :+ guard).foreach { b =>
          w1.vitals.strike(Some(p), b, Blow(Defence.Pierce, 1)): Unit
          while !b.dead do w1.vitals.damage(b, b.hp, Some(p.id))
        }
        run(w1, 1_000)
        w1.leave(p.id): Unit
        val due       = w1.garrisonSpots.head.refillAt
        val guardsUp  = bots(w1).filter(b => !b.dead && b.charName.startsWith("卧龙护卫")).map(_.charName).toSet
        val frozen    = w1.freeze()
        val decoded   = frozen.toJson.fromJson[FrozenMap]
        val oldFormat = frozen.copy(garrisons = Nil).toJson.replace(""","garrisons":[]""", "")

        def reopen() = World(catalog, manorDef, Terrain.open(manorDef.width, manorDef.height), Rng.seeded(2), UidSource.counter(2_000_000), w1.now + 5_000)
        val w2       = reopen()
        val thawed   = decoded.map(w2.thaw)
        val opened   = w2.flush().chronicle
        val spot2    = w2.garrisonSpots
        val guards2  = bots(w2).filter(b => !b.dead && b.charName.startsWith("卧龙护卫")).map(_.charName).toSet
        join(w2, "路人", Cell(30, 30))
        val dueAt    = due.get
        // 护卫 15 分钟补齐：从死的那刻算，开服前的 6 秒也算过去了
        run(w2, 15 * 60_000L - 7_000, 1_000)
        val guardsBefore = bots(w2).count(b => !b.dead && b.charName.startsWith("卧龙护卫"))
        run(w2, 60_000, 1_000)
        val guardsAfter = bots(w2).count(b => !b.dead && b.charName.startsWith("卧龙护卫"))
        run(w2, dueAt.value - w2.now.value - 2_000, 1_000)
        val lordsBefore = w2.garrisonSpots.head.members.count(_.alive.isDefined)
        run(w2, 4_000, 1_000)
        val lordsAfter = w2.garrisonSpots.head.members.count(_.alive.isDefined)

        val w3 = reopen()
        val oldThawed = oldFormat.fromJson[FrozenMap].map(w3.thaw)
        // #1775：档表改了「一组」的职业（位数没变）——快照里的各位职业对不上，照满员放
        val w4 = reopen()
        val rejobbed = w4.thaw(frozen.copy(garrisons = frozen.garrisons.map(g => g.copy(seats = g.seats.map(_ => List(Job.Warrior))))))
        assertTrue(
          frozen.garrisons.forall(_.seats.size == 3), rejobbed.garrisons == 0,
          !oldFormat.contains("garrisons"),
          decoded == Right(frozen),
          frozen.garrisons.map(_.fallen.size).sorted == List(1, 3),
          thawed.map(_.garrisons) == Right(2),
          opened.isEmpty,
          spot2.map(s => (s.members.map(_.alive.isDefined), s.refillAt)) == Vector((Vector(false, false, false), due)),
          guards2 == guardsUp, guards2.size == 2,
          guardsBefore == 2, guardsAfter == 3,
          lordsBefore == 0, lordsAfter == 3,
          oldThawed.map(_.garrisons) == Right(0),
          w3.garrisonSpots.flatMap(_.members).forall(_.alive.isDefined)
        )
      }
    },
    test("图里的规矩：不能喝一次回满的药、不能随机传送、诱惑来的宝宝不许进") {
      val w = open(manorDef.id)
      val p = join(w, "勇士", Cell(30, 30))
      val sun = w.newItem(ItemName("太阳水")).get
      val red = w.newItem(ItemName("金创药(中量)")).get
      p.bag(0) = Some(sun)
      p.bag(1) = Some(red)
      p.hp = 100
      w.handle(p.id, GameCmd.UseItem(sun.uid))
      val refused = w.flush().messages.getOrElse(p.id, Vector.empty).collect { case ServerMsg.Refused(why, _) => why }
      w.handle(p.id, GameCmd.UseItem(red.uid))
      w.flush(): Unit
      assertTrue(
        Drugs.at(manorDef) == DrugRule.NoInstant, refused.exists(_.contains("一次回满")), p.refill.exists(_.pools.hp > 0), p.bag(0).isDefined,
        RandomMove.scrollRefusal(manorDef, true).contains("卧龙山庄里不能随机传送"), RandomMove.spaceMoveRefusal(manorDef).isDefined,
        SpellRules.tamedBan(manorDef).contains(TamedBan.Venue("卧龙山庄")), SpellRules.tamedBan(catalog.map(town).get).isEmpty
      )
    },
    test("烧钱图（#2216）：藏宝图不收门票、50 级放进；图里活着的真人每秒扣钱（收钱声、头上飘字），钱不够送回盟重城里那一点，死了不扣") {
      val v    = ManorRules.venueOf("藏宝图").get
      val toll = v.toll.get
      val w0   = open(town)
      val npc  = w0.actorsNow.collectFirst { case n: Npc if n.defn.name == "藏宝图" => n }.get
      val low  = join(w0, "小号", npc.cell.step(Dir.Left), level = v.minLevel - 1)
      val ok   = join(w0, "大号", npc.cell.step(Dir.Down), level = v.minLevel)
      ok.gold = Gold(123)
      w0.handle(low.id, GameCmd.EnterManor(npc.id))
      val refused = w0.flush().messages.getOrElse(low.id, Vector.empty).collect { case ServerMsg.Refused(why, _) => why }
      w0.handle(ok.id, GameCmd.EnterManor(npc.id))
      val entered = w0.flush()
      val w    = open(v.map)
      val rich = join(w, "富人", Cell(30, 30))
      rich.gold = Gold(toll.gold.value * 3 + 5)
      val dead = join(w, "死人", Cell(40, 40))
      dead.gold = Gold(toll.gold.value * 10)
      dead.dead = true
      run(w, 50) // 进图后第一步起算
      def round(): Outbox =
        w.tick(w.now + toll.everyMs)
        w.flush()
      val first = round()
      round(): Unit
      round(): Unit
      val third = rich.gold
      val last  = round()
      assertTrue(
        v.fee == Gold.zero, toll.everyMs == 1000L, toll.homeMap == town, Some(toll.homeAt) == Tuning.current.maps.town(town),
        refused.exists(_.contains(s"${v.minLevel} 级")),
        entered.departures.find(_.player == ok.id).exists(_.to == Place(v.map, v.entry)), ok.gold == Gold(123),
        first.messages(rich.id).contains(ServerMsg.Spent(toll.gold)), first.messages(rich.id).contains(ServerMsg.Sound(Sounds.money, None)),
        third == Gold(5), dead.gold == Gold(toll.gold.value * 10),
        last.departures.find(_.player == rich.id).exists(_.to == Place(town, toll.homeAt)), rich.gold == Gold(5),
        last.messages(rich.id).exists { case ServerMsg.Notice(t, Tone.Bad) => t.contains("金币不够"); case _ => false }
      )
    },
    test("人机不满血就喝药（不看门槛）") {
      Tuning.withTables(tables()(oneGuard)) {
        val w = open(manorDef.id)
        join(w, "旁观", Cell(100, 140))
        val b = bots(w).find(_.job == Job.Warrior).get
        b.hp = b.maxHp * 8 / 10 // 照 bot-tactics.tsv 的门槛（一半）不会喝
        run(w, 2_500) // 两次喝药至少隔 1.5 秒（从 0 算起）；之后最多再等一次走路（约 0.6 秒）加一轮反应（0.3～0.4 秒）才想到喝
        assertTrue(b.refill.exists(_.pools.hp > 0))
      }
    },
    test("火龙珠：双击得 1 亿经验，用掉一颗") {
      val w   = open(town)
      val p   = join(w, "勇士", Cell(300, 300), level = 40)
      val orb = w.newItem(ItemName("火龙珠")).get.copy(count = 2)
      p.bag(0) = Some(orb)
      w.handle(p.id, GameCmd.UseItem(orb.uid))
      w.flush(): Unit
      assertTrue(p.level > 40, p.bag(0).exists(_.count == 1))
    },
    test("麻痹戒指：戴着砍中有机会让对方麻痹，不戴不会") {
      def paralyzedHits(ring: Boolean): Int =
        val w = open(town, seed = 5)
        w.monsters.filter(_.master.isEmpty).foreach(w.remove)
        val p = join(w, "勇士", Cell(300, 300))
        if ring then p.worn(EquipSlot.RingL) = w.newItem(ItemName("麻痹戒指")).get
        p.stats = p.stats.copy(dc = Span(60, 60), hit = 100)
        val md = catalog.monster(MonsterName("沃玛卫士")).get
        val m  = w.spawner.spawnMonster(md, None, Cell(301, 300), 0).get
        (1 to 60).count { _ =>
          m.statuses.remove(StatusKind.Paralyzed) // 先清掉上一下的麻痹
          p.busyUntil = Millis.zero
          Combat.attack(w, p, Dir.Right): Unit
          val stunned = m.statuses.has(StatusKind.Paralyzed)
          run(w, 100)
          m.hp = m.maxHp
          stunned
        }
      val with_ = paralyzedHits(true)
      assertTrue(with_ > 0, with_ < 60, paralyzedHits(false) == 0, Paralysis.odds == 5, Paralysis.ms == 5000)
    }
  )
