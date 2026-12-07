package mir.world

import mir.core.*
import mir.data.*
import mir.model.*
import mir.rules.{BotSquads, Rng, SafeZone}
import mir.terrain.Terrain
import mir.testkit.TestFiles
import mir.tuning.{BotRankTable, BotRefill, BotRuleParams, BotSeat, BotSpot, BotSpotTable, Builtin, SpotBeat, Tables, Tuning}
import zio.test.*

/**
 * 强盗（#1722，用户 12-07 定）：站点表 X、Y 空着 = 整图随机落点（安全区外、离真人至少 landingAway 格），路线「游荡」= 满图挑远处一格走过去、到了再挑；
 * 守点警戒挑目标（只打玩家和他的宝宝，不打怪）；死了照「补齐分钟」上下浮动 refillJitterPct 后在别处重刷。
 */
object BanditSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  /** 盟重：有安全区的大图 */
  private lazy val town = catalog.map(MapId("3")).get
  private val field     = MapDef(MapId("T"), "T", "测试", Set.empty, 100, 100)
  private val Rank      = "雷霆强盗"

  private def open(md: MapDef, seed: Long): World =
    World(catalog, md, Terrain.open(md.width, md.height), Rng.seeded(seed), UidSource.counter(1_000_000), Millis(0))

  /** 内置表，站点换成 spots */
  private def tables(spots: BotSpot*): Tables = Tables.builtin.updated(BotSpotTable)(BotSpotTable(spots.toVector))

  /** 表里强盗站点的补齐：30 分钟、浮动 30% */
  private val Refill = BotRefill(30 * 60_000L, 30)

  private def roamer(md: MapDef, from: Option[Cell], groups: Int, range: Int = 10): BotSpot =
    BotSpot(md.id, md.title, Rank, SpotBeat.Roam(from), range, groups, help = 10, refill = Some(Refill))

  private def join(w: World, at: Cell): Player =
    val d = CharacterData.newbie(catalog, "路人", Job.Warrior, Sex.Male, UidSource.counter(9_000))
    val p = w.player(w.join(d.copy(place = Place(w.mapId, at), level = 50))).get
    p.stats = p.stats.copy(maxHp = 10_000_000)
    p.hp = 10_000_000
    p.arrivedAt = Millis(-mir.rules.Pk.ArrivalGraceMs)
    p.settings = p.settings.copy(autoHunt = false, autoFightBack = false)
    w.grid.teleportActor(p, at)
    p

  private def tick(w: World, step: Long): Unit =
    w.tick(w.now + step)
    w.flush(): Unit

  private def bots(w: World): Vector[Bot] = w.characters.collect { case b: Bot => b }

  /** 盟重安全区里的一格（城的中心） */
  private def safeCell: Cell = Tuning.current.maps.town(town.id).get

  def spec = suite("强盗（#1722）")(
    test("表：X、Y 空着只能配「游荡」；整图随机的站点按「地图 + 名号」认重；内置表的强盗站点都是整图随机游荡、档写了等级、风格是强盗") {
      val spots = Builtin.files(BotSpotTable.File)
      def bad(row: String) = Tables.load(Builtin.files.updated(BotSpotTable.File, spots + row + "\n"), catalog).left.getOrElse(Nil)
      val roams = Tables.builtin.botSpots.rows.filter(_.beat == SpotBeat.Roam(None))
      val ranks = Builtin.files(BotRankTable.File)
      // 雷霆强盗那一行的「一组」（第 3 列）换掉
      def badJobs(jobs: String) = Tables.load(Builtin.files.updated(BotRankTable.File,
        ranks.split("\n").map(l => if l.startsWith(s"$Rank\t") then l.split("\t", -1).updated(2, jobs).mkString("\t") else l).mkString("\n")), catalog).left.getOrElse(Nil)
      def onMap(m: String) = roams.filter(_.map == MapId(m)).map(sp => sp.rank -> sp.groups).toMap
      val moLong  = Set("65", "66").map(MapId(_))
      val illusion = (5 to 10).map(i => MapId(f"H$i%03d")).toSet
      assertTrue(
        bad("66\t魔龙血域\t雷霆强盗\t\t\t10\t1\t\t10\t30\t30").exists(_.contains("只能配「路线」写「游荡」")),
        bad("66\t魔龙血域\t雷霆强盗\t\t\t10\t1\t10,10\t10\t30\t30").exists(_.contains("只能配「路线」写「游荡」")),
        bad("66\t魔龙血域\t雷霆强盗\t\t\t10\t1\t游荡\t10\t30\t30").exists(_.contains("66 雷霆强盗 整图随机 写了 2 行")),
        Tables.load(Builtin.files.updated(BotSpotTable.File, spots + "66\t魔龙血域\t雷霆强盗\t30\t30\t10\t1\t游荡\t10\t30\t30\n"), catalog).isRight,
        // 用户 12-07 16:28：幻境五层以后才有，魔龙血域 5 个雷霆、2 个终极，职业随机；12-07 22:43：魔龙这边只有魔龙血域（雷霆+终极）和龙源血路（只雷霆）
        roams.map(_.map).toSet == moLong ++ illusion, onMap("66") == Map("雷霆强盗" -> 5, "终极强盗" -> 2), onMap("65").keySet == Set("雷霆强盗"),
        // 用户 12-08 02:39：幻境每层两种——五六层沃玛+祖玛、七八层祖玛+赤月、九层赤月+雷霆（低档 2、高档 1），十层 5 个雷霆、2 个终极
        Map(5 -> ("沃玛", "祖玛"), 6 -> ("沃玛", "祖玛"), 7 -> ("祖玛", "赤月"), 8 -> ("祖玛", "赤月"), 9 -> ("赤月", "雷霆")).forall { case (i, (lo, hi)) =>
          onMap(f"H$i%03d") == Map(s"${lo}强盗" -> 2, s"${hi}强盗" -> 1)
        }, onMap("H010") == Map("雷霆强盗" -> 5, "终极强盗" -> 2),
        roams.forall(sp => BotSquads.rank(sp.rank).exists(rk => rk.level.isDefined && rk.style == "强盗" && rk.seats == List(BotSeat(Job.values.toList)))),
        // 强盗带满红蓝药、不带瞬回药（用户 12-07 16:31）
        roams.forall(sp => BotSquads.rank(sp.rank).exists(rk => Job.values.forall { j =>
          val kit = BotSquads.supplies(rk, j).toMap.map((n, c) => n.value -> c)
          kit.get("强效金创药").contains(9999) && kit.get("强效魔法药").contains(9999) && !kit.contains("万年雪霜") && !kit.contains("太阳水")
        })),
        badJobs("战士|战士").exists(_.contains("「战士|战士」里职业写重了")),
        badJobs("战士|剑客").exists(_.contains("不认识的职业「剑客」")),
        badJobs("战士|法师 法师").isEmpty,
        { val s = Tuning.current.botRules; (s(BotRuleParams.roamMinDist), s(BotRuleParams.roamMaxDist), s(BotRuleParams.roamGiveUpMs), s(BotRuleParams.landingAway)) == (15, 40, 60_000L, 20) },
        // 补齐 30 分钟、浮动 30%（#1743 起写在站点表）
        roams.forall(_.refill.contains(Refill))
      )
    },
    test("整图随机落点：都在安全区外；死了照补齐分钟上下浮动重刷，重刷的离真人至少 landingAway 格；游荡不进安全区、满图走") {
      Tuning.withTables(tables(roamer(town, None, 12))) {
        val w     = open(town, 3)
        val first = bots(w)
        val p     = join(w, safeCell)
        val r     = Tuning.current.botRules
        val refillMs = Refill.afterMs
        val spread   = refillMs * Refill.jitterPct / 100
        // 游荡三分钟：每秒看一次
        val starts = first.map(b => b.id -> b.cell).toMap
        val seen   = scala.collection.mutable.Map.empty[ActorId, Set[Cell]].withDefaultValue(Set.empty)
        var inSafe = 0
        (0 until 180).foreach { _ =>
          (0 until 4).foreach(_ => tick(w, 250))
          first.foreach { b =>
            seen(b.id) = seen(b.id) + b.cell
            if SafeZone.covers(town.id, b.cell) then inSafe += 1
          }
        }
        val farthest = first.map(b => seen(b.id).map(_.chebyshev(starts(b.id))).max)
        // 法师有魔法盾，一下打不死，打到死为止
        first.foreach(b => while !b.dead do w.vitals.damage(b, b.hp, Some(p.id)))
        val dead = w.now
        def alive = bots(w).filter(b => !b.dead && w.present(b))
        // 重刷出来那一刻在哪（之后会游荡走开；刷出的那一步里最多已经跑了一次两格）
        val landed = scala.collection.mutable.Map.empty[ActorId, Cell]
        def runUntil(at: Long): Unit = while w.now.value < at do
          tick(w, 250)
          alive.foreach(b => if !landed.contains(b.id) then landed(b.id) = b.cell)
        runUntil(dead.value + refillMs - spread - 1_000)
        val early = alive.size
        runUntil(dead.value + refillMs)
        val middle = alive.size
        runUntil(dead.value + refillMs + spread + 2_000)
        val back = alive
        assertTrue(
          first.size == 12, first.forall(b => !SafeZone.covers(town.id, b.cell)), first.map(_.job).toSet == Job.values.toSet,
          back.map(_.job).toSet == Job.values.toSet, back.map(_.job) != first.map(_.job),
          inSafe == 0,
          farthest.forall(_ >= r(BotRuleParams.roamMinDist)), seen.values.forall(_.size >= 60),
          early == 0, middle > 0, middle < 12, back.size == 12,
          back.forall(b => !SafeZone.covers(town.id, b.cell)), landed.size == 12,
          landed.values.forall(_.chebyshev(p.cell) >= r(BotRuleParams.landingAway) - 2)
        )
      }
    },
    test("刚刷出的落点离真人至少 landingAway 格（刷出时图上有人）") {
      Tuning.withTables(tables(roamer(field, None, 1))) {
        val w = open(field, 5)
        bots(w).foreach(b => w.bots.disband(s"$Rank@${BotSpotTable.placeText(None)}#0"))
        val p = join(w, Cell(50, 50))
        val away = Tuning.current.botRules(BotRuleParams.landingAway)
        val cells = (1 to 30).map { i =>
          w.bots.garrison(s"t$i", Rank, None, BotOrder.Roam(Watch(1, 1)), Some(Refill))
          val b = bots(w).filter(!_.dead).last
          val c = b.cell
          w.bots.disband(s"t$i")
          c
        }
        assertTrue(cells.forall(_.chebyshev(p.cell) >= away), cells.distinct.size > 20)
      }
    },
    test("见人就打、不打怪：游荡中警戒圈里有玩家就砍他，身边的怪不碰") {
      Tuning.withTables(tables(roamer(field, Some(Cell(50, 50)), 1))) {
        val w   = open(field, 7)
        w.monsters.filter(_.master.isEmpty).foreach(w.remove)
        val p   = join(w, Cell(95, 95))
        val b   = bots(w).head
        w.grid.teleportActor(b, Cell(20, 20))
        val hen = w.spawner.spawnMonster(catalog.monster(MonsterName("鸡")).get, None, Cell(21, 20), 0).get
        val hen0 = hen.hp
        var aimedHen = false
        (0 until 100).foreach { _ =>
          tick(w, 50)
          if w.bots.targetOf(b).contains(hen.id) then aimedHen = true
        }
        w.grid.teleportActor(p, b.cell.step(Dir.Right).step(Dir.Right).step(Dir.Right))
        val hp0 = p.hp
        var ms = 0
        while p.hp == hp0 && ms < 10_000 do
          tick(w, 50)
          ms += 50
        assertTrue(!aimedHen, hen.dead || hen.hp == hen0, p.hp < hp0)
      }
    }
  )
