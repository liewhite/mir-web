package mir.server

import mir.core.*
import mir.data.Catalog
import mir.model.*
import mir.protocol.*
import mir.server.admin.{AdminCmd, AdminReply}
import mir.server.game.{BossReport, ChronicleLog, Farewell, GameServer, Link, LinkEvent, LoadLog, Maps, NetLog}
import mir.server.store.{Db, Freezer, Frozen, Snapshots}
import mir.social.Social
import mir.rules.PetBody
import mir.world.{BossAlive, BossSpot, GarrisonMember, GarrisonSpot, Carried, CharacterData, Place, Chronicle, DeathVerdict, Loot, PetData, Slayer}
import zio.test.*

import java.nio.file.{Files, Path, Paths}
import scala.collection.mutable

/**
 * 游戏主循环（不起网络，假连接 + 假时钟）：掉线超时（#1218）、交易成交双方立刻存档（#1222）。
 */
object GameServerSpec extends ZIOSpecDefault:
  private val assets = Paths.get(sys.props.getOrElse("mir.assets", "../public/assets"))
  private lazy val catalog =
    Catalog.decode(Files.readString(assets.resolve("data/game.json"))).fold(e => throw AssertionError(e), identity)

  /** 记下发来的消息和是否被关的连接。 */
  private final class FakeLink(val id: LinkId, val account: Account) extends Link:
    val remote = "203.0.113.9"
    val got    = mutable.ArrayBuffer.empty[ServerMsg]
    var farewell = Option.empty[Farewell]
    def closed: Boolean            = farewell.isDefined
    def send(msg: ServerMsg): Unit = got += msg
    def close(why: Farewell): Unit = farewell = Some(why)

  /** 一套假时钟的游戏服务端 + 一个已有角色的账号。 */
  private final class Fixture(dbFile: Path = Files.createTempDirectory("mir-game-test").resolve("mir.db"), freezer: Freezer = Freezer.Off):
    var now   = Millis(1_000_000L)
    val store = Store(Db.open(dbFile))
    val acc   = store.accounts.find("alice").getOrElse(store.accounts.add("alice", "secret1").fold(e => throw AssertionError(e.toString), identity))
    val char  = store.chars.list(acc.id).headOption.getOrElse(
      store.chars.create(acc.id, CharacterData.newbie(catalog, "阿狸", Job.Warrior, Sex.Male, store.uids)).fold(e => throw AssertionError(e), identity))
    val social = Social()
    val siege = mir.siege.Siege()
    val maps  = Maps(catalog, assets, store.uids, () => now, social, siege, mir.world.TrialRooms(mir.rules.TrialRules.rooms(catalog.data)))
    val game  = GameServer(catalog, maps, store.chars, store.uids, None, () => now,
      social = social, freezer = freezer, siege = siege)
    def advance(ms: Long): Unit = { now = now + ms; game.step() }
    def connect(n: Long): FakeLink =
      val l = FakeLink(LinkId(n), acc)
      game.post(LinkEvent.Opened(l))
      game.step()
      l
    def say(l: Link, cmd: ClientCmd): Unit = { game.post(LinkEvent.Received(l, cmd)); game.step() }

  def spec = suite("游戏主循环")(
    test("试炼房（#1515）：在盟重试炼使者那里交门票，经服务端换图进空着的试炼房（真地图：落点、人机刷出点能站），房里放了对手人机") {
      val f    = Fixture()
      val rule = mir.rules.TrialRules
      val npcAt = catalog.data.merchants.find(_.service == mir.data.MerchantService.Trial).get.at
      val jewels = List("绿色项链", "骑士手镯", "骑士手镯", "力量戒指", "力量戒指").map(n => ItemInstance.fresh(f.store.uids.next(), catalog.item(ItemName(n)).get))
      val data = CharacterData.newbie(catalog, "试炼者", Job.Taoist, Sex.Female, f.store.uids)
      val sc = f.store.chars.create(f.acc.id, data.copy(
        place = Place(rule.ExitMap, npcAt.step(Dir.Down)), gold = Gold(1_600_000),
        bag = jewels.map(Some(_)).toVector ++ Vector.fill(data.bag.size - jewels.size)(None)
      )).toOption.get
      val a = f.connect(1)
      f.say(a, SessionCmd.EnterGame(sc.id))
      val town = f.maps.opened(rule.ExitMap).get
      val npc  = town.occupant(npcAt).get.id
      f.say(a, GameCmd.EnterTrial(npc, GearTier.Woma.next.get, Job.Warrior, jewels.map(_.uid).toSet))
      f.advance(50)
      val room  = rule.rooms(catalog.data).head
      val arena = f.maps.opened(room)
      f.advance(3_000)
      val foes = a.got.collect { case ServerMsg.Appear(v) => v.look }.collect { case l: Look.Human if l.pilot == Pilot.Bot => l }
      assertTrue(
        a.got.collect { case ServerMsg.EnterMap(_, m, _, _, _) => m }.lastOption.contains(room),
        arena.exists(w => w.terrain.walkable(rule.Entry) && w.terrain.walkable(rule.FoeAt)),
        foes.size == 1,
        !a.got.exists { case ServerMsg.Refused(_, _) => true; case _ => false }
      )
    },
    test("页面报来的网络统计和断线经过写成一行日志（#1401；#1418「上线」带来源 IP），断线按关闭码、后台、卡住判断原因；deploy/jvm/netstats.py 按这些例句解析") {
      def rejoin(hidden: Long, stall: Long, atDrop: Boolean, code: Int): NetReport.Rejoined = NetReport.Rejoined(34_200L, hidden, stall, atDrop, 3_100L, code)
      val minute = NetLog.line("bob", Some("阿狸"), Device.Phone, NetReport.Minute(60_000L, Some(RttStats(12, 85L, 240L, 1_200L)), 1, 2, 1_400L, 0L))
      val empty  = NetLog.line("bob", None, Device.Desktop, NetReport.Minute(59_800L, None, 0, 0, 0L, 59_800L))
      val lost   = NetLog.line("bob", Some("阿狸"), Device.Phone, rejoin(0L, 0L, atDrop = false, 1006))
      assertTrue(
        NetLog.joined("阿狸", "bob", Some(Device.Phone), "203.0.113.9", 42) == "上线 阿狸（bob），手机，来自 203.0.113.9，在线 42 人",
        NetLog.joined("阿狸", "bob", None, "", 1) == "上线 阿狸（bob），在线 1 人",
        minute == "网络统计 阿狸（bob）：手机，往返 中位 85 毫秒、九成 240、最慢 1200（12 次），没回应 1 次；卡住 2 次、最长 1.4 秒；后台 0.0 秒；统计 60.0 秒",
        empty == "网络统计 bob：电脑，往返 无样本，没回应 0 次；卡住 0 次、最长 0.0 秒；后台 59.8 秒；统计 59.8 秒",
        lost == "断线经过 阿狸（bob）：手机，断前 34.2 秒没收到消息（其间后台 0.0 秒、最长卡住 0.0 秒），发现断开时在前台，断开 3.1 秒后连上，关闭码 1006，判断：网络",
        NetLog.cause(rejoin(20_000L, 0L, atDrop = true, 1006)) == NetLog.Cause.Background,
        NetLog.cause(rejoin(0L, 0L, atDrop = true, 1006)) == NetLog.Cause.Background,
        NetLog.cause(rejoin(0L, 30_000L, atDrop = false, 1006)) == NetLog.Cause.Frozen,
        NetLog.cause(rejoin(20_000L, 0L, atDrop = true, CloseCode.Restarting)) == NetLog.Cause.Restart,
        NetLog.cause(rejoin(0L, 0L, atDrop = false, CloseCode.Resync)) == NetLog.Cause.Resync
      )
    },
    test("页面报来的设备和加载耗时写成一行日志（#1327；#1345 人输入、选人和下载分开）；进游戏时不影响上线") {
      val fresh    = LoadLog.line("bob", None, Device.Phone, LoadStage.Connected(LoginPath.Typed(3_210L, 25_000L, 1_460L, register = true), 3_400L))
      val relogin  = LoadLog.line("bob", None, Device.Phone, LoadStage.Connected(LoginPath.Typed(900L, 8_000L, 1_000L, register = false), 3_400L))
      val back     = LoadLog.line("bob", None, Device.Phone, LoadStage.Connected(LoginPath.Remembered(200L), 800L))
      val playable = LoadLog.line("bob", Some("阿狸"), Device.Desktop, LoadStage.Playable(Some(20_000L), 5_100L, 40_260L))
      val resumed  = LoadLog.line("bob", Some("阿狸"), Device.Desktop, LoadStage.Playable(None, 900L, 2_000L))
      val f = Fixture()
      val a = f.connect(1)
      f.say(a, SessionCmd.Loaded(Device.Phone, LoadStage.Connected(LoginPath.Remembered(100L), 200L)))
      f.say(a, SessionCmd.EnterGame(f.char.id))
      assertTrue(
        fresh == "bob：手机，连上服务器；新号注册，打开页面到出登录框 3.2 秒（下载），输账号密码 25.0 秒，提交到开门完 1.5 秒；读游戏数据 3.4 秒",
        relogin == "bob：手机，连上服务器；没 cookie 登录，打开页面到出登录框 0.9 秒（下载），输账号密码 8.0 秒，提交到开门完 1.0 秒；读游戏数据 3.4 秒",
        back == "bob：手机，连上服务器；带 cookie 回来，打开页面到确认登录 0.2 秒；读游戏数据 0.8 秒",
        playable == "阿狸（bob）：电脑，进图可玩；选人画面停留 20.0 秒，点进游戏到可玩 5.1 秒，打开页面到可玩 40.3 秒",
        resumed == "阿狸（bob）：电脑，进图可玩；没经过选人（刷新后接着玩），点进游戏到可玩 0.9 秒，打开页面到可玩 2.0 秒",
        a.got.exists(_.isInstanceOf[ServerMsg.EnterMap]),
        !a.got.exists(_.isInstanceOf[ServerMsg.Refused])
      )
    },
    test("掉线超时：30 秒内有 Ping 或协议层 pong 不断；超过 30 秒没消息就关连接、存档下线；之后再来的事件忽略、能重新进游戏") {
      val f = Fixture()
      val a = f.connect(1)
      f.say(a, SessionCmd.EnterGame(f.char.id))
      val entered = a.got.exists(_.isInstanceOf[ServerMsg.EnterMap])
      // 每 10 秒一次 Ping，一分钟都不断
      (1 to 6).foreach { _ => f.advance(10_000); f.say(a, SessionCmd.Ping(0)) }
      val aliveWithPings = (!a.closed, f.game.onlineCount == 1)
      // 后台标签页：页面不发 Ping，只有网络层自动回的 pong（Alive），一分钟都不断（#1238）
      (1 to 6).foreach { _ => f.advance(10_000); f.game.post(LinkEvent.Alive(a)); f.game.step() }
      val aliveWithPongs = (!a.closed, f.game.onlineCount == 1)
      // 断网：30 秒内还在，超过 30 秒下线
      f.advance(30_000)
      val at30 = (!a.closed, f.game.onlineCount == 1)
      f.advance(100)
      val after = (a.farewell == Some(Farewell.Dropped), f.game.onlineCount == 0)
      // 迟到的消息和关闭事件都忽略
      val before = a.got.size
      f.say(a, SessionCmd.ListChars)
      f.game.post(LinkEvent.Closed(a)); f.game.step()
      val ignored = a.got.size == before
      // 大厅里的连接同样超时
      val lobby = f.connect(2)
      f.advance(30_001)
      val lobbyClosed = lobby.closed
      // 重连能接着进游戏
      val b = f.connect(3)
      f.say(b, SessionCmd.EnterGame(f.char.id))
      val back = (b.got.exists(_.isInstanceOf[ServerMsg.EnterMap]), f.game.onlineCount == 1)
      f.store.db.close()
      assertTrue(
        entered, aliveWithPings == (true, true), aliveWithPongs == (true, true), at30 == (true, true), after == (true, true),
        ignored, lobbyClosed, back == (true, true)
      )
    },
    test("页面刷新换新版（#1289）：先说要刷新再断开，角色不下线、小组还在，新页面进同一角色接上（旧连接不收踢下线）；没回来的 30 秒后下线") {
      val f  = Fixture()
      val c2 = f.store.chars.create(f.acc.id, CharacterData.newbie(catalog, "阿乙", Job.Taoist, Sex.Female, f.store.uids))
        .fold(e => throw AssertionError(e), identity)
      val a = f.connect(1)
      val b = f.connect(2)
      f.say(a, SessionCmd.EnterGame(f.char.id))
      f.say(b, SessionCmd.EnterGame(c2.id))
      f.say(b, SocialCmd.AllowGroup(true))
      f.say(a, SocialCmd.CreateGroup("阿乙"))
      val grouped = f.social.mates("阿狸")
      // 阿狸的页面刷新：说一声再断开
      f.say(a, SessionCmd.Reloading)
      f.game.post(LinkEvent.Closed(a)); f.game.step()
      f.advance(2_000)
      val waiting = (f.game.onlineCount, f.social.mates("阿狸"))
      val a2 = f.connect(3)
      f.say(a2, SessionCmd.EnterGame(f.char.id))
      val back = (
        f.game.onlineCount, f.social.mates("阿狸"), a2.got.exists(_.isInstanceOf[ServerMsg.EnterMap]),
        a.got.exists(_.isInstanceOf[ServerMsg.Kicked]), b.got.collect { case ServerMsg.Notice(t, _) => t }.exists(_.contains("离开"))
      )
      // 阿乙的页面也刷新，但一直没回来：照掉线超时下线
      f.say(b, SessionCmd.Reloading)
      f.game.post(LinkEvent.Closed(b)); f.game.step()
      f.advance(10_000)
      val stillThere = f.game.onlineCount
      (1 to 3).foreach { _ => f.game.post(LinkEvent.Alive(a2)); f.advance(10_000) }
      val gone = f.game.onlineCount
      f.store.db.close()
      assertTrue(
        grouped.toSet == Set("阿狸", "阿乙"), waiting == (2, grouped),
        back == (2, grouped, true, false, false),
        stillThere == 2, gone == 1
      )
    },
    test("攻沙巴克（#1441）：没组队、不是队长报不了名；队长报攻方，全队传到城门外、城里放 2 倍人机、收到这一场的样子；同时第二场不行；全队下线就输、人机清掉") {
      val f  = Fixture()
      val c2 = f.store.chars.create(f.acc.id, CharacterData.newbie(catalog, "阿乙", Job.Taoist, Sex.Female, f.store.uids))
        .fold(e => throw AssertionError(e), identity)
      val a = f.connect(1)
      val b = f.connect(2)
      f.say(a, SessionCmd.EnterGame(f.char.id))
      f.say(b, SessionCmd.EnterGame(c2.id))
      def refusals(l: FakeLink) = l.got.collect { case ServerMsg.Refused(t, _) => t }
      f.say(a, SiegeCmd.EnlistSiege(Banner.Attack))
      val alone = refusals(a).lastOption
      f.say(b, SocialCmd.AllowGroup(true))
      f.say(a, SocialCmd.CreateGroup("阿乙"))
      f.say(b, SiegeCmd.EnlistSiege(Banner.Attack))
      val notLeader = refusals(b).lastOption
      f.say(a, SiegeCmd.EnlistSiege(Banner.Attack))
      f.advance(50)
      val maps  = List(a, b).map(_.got.collect { case ServerMsg.EnterMap(_, m, c, _, _) => (m, c) }.last)
      val city  = f.maps.opened(mir.rules.SiegeRules.CityMap).get
      val bots  = city.census.get(Banner.Defend)
      val people = city.census.get(Banner.Attack)
      f.advance(50)
      val views = a.got.collect { case ServerMsg.Siege(v) => v }.lastOption.flatten
      f.say(b, SiegeCmd.EnlistSiege(Banner.Defend))
      val busy = refusals(b).lastOption
      f.game.post(LinkEvent.Closed(a)); f.game.post(LinkEvent.Closed(b))
      f.advance(5_000)
      val after = (f.siege.running, city.census.get(Banner.Defend))
      f.store.db.close()
      assertTrue(
        alone.exists(_.contains("组好队")), notLeader.exists(_.contains("队长")),
        maps.forall((m, c) => m == mir.rules.SiegeRules.CityMap && c.chebyshev(mir.rules.SiegeRules.AttackStart) <= 6),
        bots.contains(4), people.contains(2), views.exists(v => v.side == Banner.Attack && v.allies == 2 && v.foes == 4),
        busy.contains("正在攻城，请稍后"), after == (false, None)
      )
    },
    test("攻沙巴克（#1441）在真地图上：攻城的人机从城门外沿路走到皇宫门口、进皇宫；回防的守军也走得进去") {
      val f      = Fixture()
      val rules  = mir.rules.SiegeRules
      val city   = f.maps.get(rules.CityMap).toOption.get
      val palace = f.maps.get(rules.PalaceMap).toOption.get
      def watch(guard: Int) = mir.world.Watch(guard, rules.HelpRange)
      val inside = mir.world.BotOrder.Hold(rules.PalaceHeart, watch(40))
      val crew   = Vector(GearTier.Woma -> Job.Warrior, GearTier.Woma -> Job.Wizard, GearTier.Woma -> Job.Taoist)
      city.enlistBots(Banner.Attack, Vector(mir.world.SiegeSquad(0, crew, rules.AttackStart, mir.world.BotOrder.March(rules.Approach, rules.PalaceMap, watch(rules.MarchReach), inside))))
      val post = rules.Posts.head
      city.enlistBots(Banner.Defend, Vector(mir.world.SiegeSquad(1, crew, post, mir.world.BotOrder.Hold(post, watch(rules.PostLeash),
        Some(mir.world.BotOrder.March(rules.fallBack(post), rules.PalaceMap, watch(rules.MarchReach), inside))))))
      // 守军先叫回防（不然两边在城门打起来），攻方跟在后面冲
      city.raiseAlarm()
      var t = 0L
      while t < 240_000L && palace.census.values.sum < 6 do
        t += 50
        f.now = f.now + 50
        List(city, palace).foreach { w =>
          w.tick(f.now)
          w.flush().botsLeaving.foreach(palace.admitBot)
        }
      f.store.db.close()
      assertTrue(palace.census.getOrElse(Banner.Attack, 0) + palace.census.getOrElse(Banner.Defend, 0) >= 5)
    },
    test("交易成交：不等 30 秒定时存档，双方存档里就是交易后的样子") {
      val f  = Fixture()
      val c2 = f.store.chars.create(f.acc.id, CharacterData.newbie(catalog, "阿乙", Job.Taoist, Sex.Female, f.store.uids))
        .fold(e => throw AssertionError(e), identity)
      val a = f.connect(1)
      val b = f.connect(2)
      f.say(a, SessionCmd.EnterGame(f.char.id))
      f.say(b, SessionCmd.EnterGame(c2.id))
      def me(l: FakeLink)   = l.got.collect { case ServerMsg.EnterMap(you, _, _, _, _) => you }.last
      val pot = f.char.data.belt.flatten.head // 新人的 4 瓶小红
      f.say(a, GameCmd.DealTry(me(b)))
      f.say(b, GameCmd.DealTry(me(a)))
      val opened = b.got.exists { case ServerMsg.Deal(Some(_)) => true; case _ => false }
      f.say(a, GameCmd.DealPut(pot.uid, Some(3)))
      f.say(a, GameCmd.DealGold(Gold(100)))
      f.advance(1_100)
      f.say(a, GameCmd.DealConfirm)
      f.say(b, GameCmd.DealConfirm)
      def red(d: CharacterData) = (d.belt.flatten ++ d.bag.flatten).filter(_.name == pot.name).map(_.count).sum
      val sa = f.store.chars.get(f.char.id).get.data
      val sb = f.store.chars.get(c2.id).get.data
      f.store.db.close()
      assertTrue(opened, red(sa) == 1, red(sb) == 7, sa.gold == Gold(200), sb.gold == Gold(400))
    },
    test("无感重启（#1279）：停服写快照、开服接上：地上的东西还在且不复制，角色带的等重连领回，小组接上、过 2 分钟没回来的队员按下线处理；快照只用一次") {
      val dbFile = Files.createTempDirectory("mir-game-test").resolve("mir.db")
      /** 存进数据库，顺便记下存了什么 */
      final class Recording(db: Db) extends Freezer:
        val inner = Snapshots(db)
        var last  = Option.empty[Frozen]
        def put(f: Frozen): Unit = { last = Some(f); inner.put(f) }
        def take(): Frozen       = inner.take()
      val first = Fixture(dbFile)
      val rec   = Recording(first.store.db)
      val f1    = Fixture(dbFile, rec) // 同一个库上带快照的服务端
      val c2 = f1.store.chars.create(f1.acc.id, CharacterData.newbie(catalog, "阿乙", Job.Taoist, Sex.Female, f1.store.uids))
        .fold(e => throw AssertionError(e), identity)
      val a = f1.connect(1)
      val b = f1.connect(2)
      f1.say(a, SessionCmd.EnterGame(f1.char.id))
      f1.say(b, SessionCmd.EnterGame(c2.id))
      f1.say(b, SocialCmd.AllowGroup(true))
      f1.say(a, SocialCmd.CreateGroup("阿乙"))
      val pot = f1.char.data.belt.flatten.head
      f1.say(a, GameCmd.UpdateSettings(f1.char.data.settings.copy(autoPickup = false))) // 不然扔下就自动捡回来
      f1.say(a, GameCmd.DropItem(pot.uid))
      val map = f1.char.data.place.map
      val dropped = f1.maps.opened(map).exists(_.groundItems.exists(_.loot == Loot.Item(pot)))
      f1.game.shutdown()
      val saved = rec.last.get
      val stillHeld = f1.store.chars.get(f1.char.id).get.data.allItems.exists(_.uid == pot.uid)

      // 开服：新的游戏服务端（新 Maps、新 Social）接上快照
      val f2 = Fixture(dbFile, Snapshots(first.store.db))
      f2.game.resume()
      val onGround = f2.maps.opened(map).toVector.flatMap(_.groundItems).count(_.loot == Loot.Item(pot))
      val a2 = f2.connect(3)
      f2.say(a2, SessionCmd.EnterGame(f2.char.id))
      val regrouped = a2.got.collect { case ServerMsg.Group(g) => g.members }.lastOption
      // 阿乙一直没回来：2 分钟后按下线处理，小组只剩一人就散了（阿狸照常在线：每 10 秒回 pong）
      (1 to 13).foreach { _ => f2.game.post(LinkEvent.Alive(a2)); f2.advance(10_000) }
      val afterWait = (f2.game.onlineCount, f2.social.mates("阿狸"), a2.got.collect { case ServerMsg.Notice(t, _) => t }.contains("小组解散了。"))
      // 快照只用一次：再开一次什么也没有
      val again = Snapshots(first.store.db).take()
      first.store.db.close()
      assertTrue(
        dropped, !stillHeld,
        saved.carried.keySet == Set("阿狸", "阿乙"), saved.parties == Vector(Vector("阿狸", "阿乙")), saved.maps.contains(map),
        onGround == 1,
        regrouped.contains(List("阿狸", "阿乙")),
        afterWait == (1, Vector.empty, true),
        again.isEmpty
      )
    },
    test("宝宝跟着存档（#1383）：下线再上线宝宝还在；旧版停服快照里带的宝宝开服后领回并转进存档，不重复") {
      val dbFile = Files.createTempDirectory("mir-game-test").resolve("mir.db")
      val f      = Fixture(dbFile)
      val defn   = catalog.monster(MonsterName("多钩猫")).get
      val pet    = PetData(defn.name, 7, PetBody.of(defn), 2)
      f.store.chars.save(f.char.id, f.char.data.copy(pets = List(pet, pet)))
      val a = f.connect(1)
      f.say(a, SessionCmd.EnterGame(f.char.id))
      f.game.post(LinkEvent.Closed(a)); f.game.step()
      val afterLogout = f.store.chars.get(f.char.id).get.data.pets
      // 旧版（#1383 之前）停服时宝宝记在快照的 carried 里、存档里没有
      f.store.chars.save(f.char.id, f.char.data.copy(pets = Nil))
      Snapshots(f.store.db).put(Frozen(carried = Map("阿狸" -> Carried(pets = List(pet)))))
      val f2 = Fixture(dbFile, Snapshots(f.store.db))
      f2.game.resume()
      val b = f2.connect(2)
      f2.say(b, SessionCmd.EnterGame(f2.char.id))
      f2.game.post(LinkEvent.Closed(b)); f2.game.step()
      val migrated = f2.store.chars.get(f2.char.id).get.data.pets
      // 再上线一次：存档里一只，快照已用完，还是一只
      val c = f2.connect(3)
      f2.say(c, SessionCmd.EnterGame(f2.char.id))
      f2.game.post(LinkEvent.Closed(c)); f2.game.step()
      val again = f2.store.chars.get(f2.char.id).get.data.pets
      f.store.db.close()
      assertTrue(afterLogout == List(pet, pet), migrated == List(pet), again == List(pet))
    },
    test("死着下线的人再上线照原版回城复活、血回三分之一，不原地复活；活着下线的回原处（#1510）") {
      val f     = Fixture()
      val field = Place(MapId("D601"), Cell(41, 24))
      def enterAt(link: Long): Option[ServerMsg.EnterMap] =
        val l = f.connect(link)
        f.say(l, SessionCmd.EnterGame(f.char.id))
        val got = l.got.collectFirst { case m: ServerMsg.EnterMap => m }
        f.game.post(LinkEvent.Closed(l)); f.game.step()
        got
      f.store.chars.save(f.char.id, f.char.data.copy(place = field, hp = Hp(0)))
      val dead  = enterAt(1)
      val saved = f.store.chars.get(f.char.id).get.data
      f.store.chars.save(f.char.id, f.char.data.copy(place = field))
      val alive = enterAt(2)
      f.store.db.close()
      assertTrue(
        dead.map(_.map) == Some(CharacterData.start.map), saved.place.map == CharacterData.start.map, saved.hp.value > 0,
        alive.map(_.map) == Some(field.map)
      )
    },
    test("管理命令 tables（#1452、#1529）：选人时发和内置不同的表；目录里的表整份校验过才换上，只把改了的表发给收过表的连接，坏表回原因、线上照旧") {
      import mir.tuning.{Builtin, TablePatch, Tuning}
      val f = Fixture()
      def ask(dir: Path): AdminReply =
        var got: Option[AdminReply] = None
        mir.server.game.TableFiles.read(dir) match
          case Left(e) => got = Some(AdminReply.Failed(e.mkString("\n")))
          case Right(files) =>
            f.game.admin(AdminCmd.ReloadTables(dir.toString, files), r => got = Some(r))
            f.game.step()
        got.getOrElse(throw AssertionError("没回话"))
      def write(files: Map[String, String]): Path =
        val d = Files.createTempDirectory("mir-tables")
        files.foreach((n, t) => Files.writeString(d.resolve(n), t))
        d
      val a       = f.connect(1)
      val idle    = f.connect(2) // 连上了还没选人：换表不发给它，选人时按「和内置不同的表」拿
      // 连上只发 LoggedIn，比过版本要选人（ListChars）时才发表：要刷新的旧页面收不到不认识的消息。
      // 用的是内置那份就是空差量，不发原文；一个连接只发一次（#1520、#1529）
      def tables(l: FakeLink) = l.got.collect { case ServerMsg.Tables(p) => p }.toList
      val atOpen  = tables(a)
      f.say(a, SessionCmd.ListChars)
      f.say(a, SessionCmd.ListChars)
      val onOpen  = tables(a)
      val before  = Tuning.current
      // 只改说明行：数值不变（别的测试同时在跑，不能真改倍率），但算一次换表
      val same    = ask(write(Builtin.files.updated("rates.tsv", Builtin.files("rates.tsv") + "# 测试加的一行说明\n")))
      val pushed  = tables(a)
      val swapped = Tuning.current
      val again   = ask(write(swapped.files))
      val quiet   = tables(a)
      val kept    = Tuning.current
      val idleBefore = tables(idle)
      f.say(idle, SessionCmd.ListChars)
      val idleOpen = tables(idle)
      val typo    = ask(write(Builtin.files.updated("spell-vs.tsv", Builtin.files("spell-vs.tsv") + "雷电数\t\t200\n")))
      val noDir   = ask(Paths.get("/nonexistent/mir-tables"))
      val after   = Tuning.current
      Tuning.install(before)
      f.store.db.close()
      assertTrue(
        atOpen.isEmpty, onOpen == List(TablePatch.OverBuiltin(Map.empty)), before.files == Builtin.files,
        same match { case AdminReply.Done(t) => t.contains("改了 rates.tsv") && t.contains("1 个连接"); case _ => false },
        pushed.size == 2 && pushed.last == TablePatch.OverCurrent(Map("rates.tsv" -> swapped.files("rates.tsv"))) && swapped.rates == before.rates,
        again match { case AdminReply.Done(t) => t.contains("没有变化") && !t.contains("连接"); case _ => false }, quiet.size == 2,
        idleBefore.isEmpty, idleOpen == List(TablePatch.OverBuiltin(Map("rates.tsv" -> swapped.files("rates.tsv")))),
        typo match { case AdminReply.Failed(t) => t.contains("游戏数据里没有技能「雷电数」") && t.contains("线上照旧"); case _ => false },
        noDir match { case AdminReply.Failed(t) => t.contains("没有目录"); case _ => false },
        after eq kept
      )
    },
    test("传送菜单（#1532）、城的那一点（#1545）、攻沙巴克和试炼房的落点（#1577）、试炼出口（#1581）、卧龙山庄入口和站点（#1591）：内置表的落点都能走；换表时新加、挪了的落点或城不能走就整份不换") {
      import mir.tuning.{Builtin, ManorParams, ManorSpotTable, MapTable, SiegeParams, TeleportTable, TrialRoomParams}
      val f = Fixture()
      val builtin = mir.tuning.Tables.builtin
      val blocked = builtin.teleports.rows.flatMap(d => f.maps.terrain(d.map).fold(e => Some(s"${d.name}：$e"), t => Option.unless(t.walkable(d.at))(s"${d.name} (${d.x},${d.y})")))
      val rooms   = mir.rules.TrialRules.rooms(catalog.data)
      val cells   = SiegeParams.landings(builtin.siege, builtin.maps) ++
        TrialRoomParams.landingCells(builtin.trialRoom).flatMap((k, c) => rooms.map(r => (k, r, c))) :+
        ("试炼出口", builtin.maps.trialExitMap, builtin.maps.trialExitAt) :++
        ManorParams.landings(builtin)
      val blockedCells = cells.filterNot((_, m, c) => f.maps.terrain(m).exists(_.walkable(c)))
      def wallOn(m: String) =
        val tr = f.maps.terrain(MapId(m)).fold(e => throw AssertionError(e), identity)
        (for y <- 0 until tr.height; x <- 0 until tr.width yield Cell(x, y)).find(!tr.walkable(_)).get
      val wall  = wallOn("2")
      val wall3 = wallOn("3")
      val manorMap = ManorParams.mapId(builtin(ManorParams))
      val wallM = wallOn(manorMap.value)
      val dir   = Files.createTempDirectory("mir-tables")
      val maps  = Builtin.files(MapTable.File).split("\n", -1).map(l => if l.startsWith("3\t") then l.replace("\t330,330\t", s"\t${wall3.x},${wall3.y}\t").replace("\t355,345\t", s"\t${wall3.x},${wall3.y}\t") else l).mkString("\n")
      val siege = Builtin.files(SiegeParams.File).split("\n", -1).map(l => if l.startsWith("attackStart\t") then s"attackStart\t${wall3.x},${wall3.y}" else l).mkString("\n")
      Builtin.files
        .updated(TeleportTable.File, Builtin.files(TeleportTable.File) + s"城市\t墙里\t2\t\t${wall.x}\t${wall.y}\t\n")
        .updated(MapTable.File, maps)
        .updated(SiegeParams.File, siege)
        .updated(ManorSpotTable.File, Builtin.files(ManorSpotTable.File) + s"护卫\t${wallM.x}\t${wallM.y}\t12\t1\t\n")
        .foreach((n, t) => Files.writeString(dir.resolve(n), t))
      var got: Option[AdminReply] = None
      mir.server.game.TableFiles.read(dir).foreach(files => f.game.admin(AdminCmd.ReloadTables(dir.toString, files), r => got = Some(r)))
      f.game.step()
      f.store.db.close()
      assertTrue(
        blocked.isEmpty,
        cells.size == 3 + builtin.siege(SiegeParams.approach).size + 2 * rooms.size + 1 + 1 + builtin(ManorSpotTable).rows.size, rooms.nonEmpty, builtin.maps.trialExitMap == MapId("3"),
        blockedCells.isEmpty,
        maps != Builtin.files(MapTable.File),
        got.exists { case AdminReply.Failed(t) =>
          t.contains(s"「城市 · 墙里」的落点 (${wall.x},${wall.y}) 在图 2 上不能走") && t.contains(s"图「3」的「城」 (${wall3.x},${wall3.y}) 在图 3 上不能走") &&
            t.contains(s"siege.tsv：attackStart (${wall3.x},${wall3.y}) 在图 3 上不能走") &&
            t.contains(s"图「3」的「试炼出口」 (${wall3.x},${wall3.y}) 在图 3 上不能走") &&
            t.contains(s"manor-spots.tsv：护卫的站点 (${wallM.x},${wallM.y}) 在图 ${manorMap.value} 上不能走")
        case _ => false }
      )
    },
    test("管理命令 bosses（#1277）：没开过的图写「没人进过」；开过的图写活着的坐标血量或死了几点刷（北京时间）") {
      val f = Fixture()
      def ask(): String =
        var got: Option[AdminReply] = None
        f.game.admin(AdminCmd.Bosses(), r => got = Some(r))
        f.game.step()
        got match
          case Some(AdminReply.Done(text)) => text
          case other                       => throw AssertionError(other.toString)
      val before = ask()
      f.store.db.close()
      val spot  = BossSpot(MonsterName("牛魔王"), Cell(52, 51), 1, Vector.empty, Some(Millis(1_764_050_400_000L))) // 2025-11-25 14:00 北京时间
      val alive = spot.copy(alive = Vector(BossAlive(Cell(53, 50), 100, 200)))
      def status(s: BossSpot, now: Long) =
        BossReport.status(catalog, id => Option.when(id == MapId("D2079"))(Vector(s)), None, Millis(now)).linesIterator.find(_.startsWith("牛魔王 牛魔寺庙大厅")).get // 幻境十层也刷牛魔王（#1317）
      // 卧龙山庄 boss报告 档（#1620）：两人一组，一个活着、一个死了
      val due = Millis(1_764_050_400_000L)
      val elders = GarrisonSpot("星王长老", Cell(78, 50), Vector(GarrisonMember("星王长老【法】", Some(BossAlive(Cell(79, 51), 10, 20))), GarrisonMember("星王长老【道】", None)), Some(due))
      def manor(g: GarrisonSpot, now: Long) =
        BossReport.status(catalog, _ => None, Some(Vector(g)), Millis(now)).linesIterator.find(_.startsWith(g.title)).get
      assertTrue(
        before.linesIterator.contains("牛魔王 牛魔寺庙大厅(D2079) (52,51)：没人进过这张图，有人进图就刷"),
        before.linesIterator.contains("虎卫 虎卫堂(1002) (13,14)：没人进过这张图，有人进图就刷"), // #1404
        before.linesIterator.contains("鹰卫 丛林迷宫(12) (175,246)：没人进过这张图，有人进图就刷"),
        before.linesIterator.contains("卧龙庄主 卧龙山庄(HERO1) (78,50)：没人进过这张图，有人进图就刷"),
        before.linesIterator.contains("星王长老 卧龙山庄(HERO1) (78,50)：没人进过这张图，有人进图就刷"),
        !before.contains("卧龙护卫"),
        manor(elders, due.value - 30 * 60_000L) ==
          "星王长老 卧龙山庄(HERO1) (78,50)：活着 1/2：星王长老【法】 (79,51) 血 10/20；缺的 最早 11-25 14:00 补齐（还有 30 分钟；到点这组还在打人就等打完）",
        manor(elders.copy(members = elders.members.map(_.copy(alive = None))), due.value + 1) ==
          "星王长老 卧龙山庄(HERO1) (78,50)：死了，到点了，等图上有人、这组没在打人时补齐",
        ChronicleLog.line(catalog, MapId("HERO1"), Chronicle.ManorSlain("卧龙庄主", Cell(78, 51), Some("甲"), Some("乙"), Vector(ItemName("火龙珠")), Some(due)), _ => None) ==
          "boss 死亡：卧龙庄主 卧龙山庄(HERO1) (78,51)，归属 甲，最后一下 乙，掉了：火龙珠，这组最早 11-25 14:00 补齐（到点这组还在打人、或图上没人就往后推）",
        ChronicleLog.line(catalog, MapId("HERO1"), Chronicle.ManorMustered(Cell(78, 50), Vector("星王长老【法】", "星王长老【道】")), _ => None) ==
          "boss 刷出：星王长老【法】、星王长老【道】 卧龙山庄(HERO1) 站点 (78,50)",
        ChronicleLog.line(catalog, MapId("1002"), Chronicle.BossTamed(MonsterName("虎卫"), Cell(13, 15), "甲", Some(Millis(1_764_050_400_000L))), n => Option.when(n == "甲")("alice")) ==
          "boss 被诱惑：虎卫 虎卫堂(1002) (13,15)，被 甲（账号 alice） 收成宝宝，下次刷新 11-25 14:00",
        status(spot, 1_764_050_400_000L - 30 * 60_000L) == "牛魔王 牛魔寺庙大厅(D2079) (52,51)：死了，11-25 14:00 刷（还有 30 分钟）",
        status(spot, 1_764_050_400_000L + 1) == "牛魔王 牛魔寺庙大厅(D2079) (52,51)：死了，到点时图上没人，有人进图就刷",
        status(alive, 0) == "牛魔王 牛魔寺庙大厅(D2079) (52,51)：活着 (53,50) 血 100/200",
        ChronicleLog.line(catalog, MapId("D2079"), Chronicle.BossSlain(MonsterName("牛魔王"), Cell(53, 50), Some("甲"), None, Some(Millis(1_764_050_400_000L))), _ => None) ==
          "boss 死亡：牛魔王 牛魔寺庙大厅(D2079) (53,50)，归属 甲，最后一下 无，下次刷新 11-25 14:00",
        ChronicleLog.line(catalog, MapId("D2079"), Chronicle.PlayerSlain("乙", 35, Cell(10, 12), Slayer.Pet(MonsterName("神兽"), Some("甲")), DeathVerdict.Murder, 0, Vector.empty), n => Option.when(n == "乙")("bob")) ==
          "玩家死亡：乙（账号 bob） 35 级 牛魔寺庙大厅(D2079) (10,12)，被甲的宝宝「神兽」杀死，算谋杀（凶手 PK 值涨），死时 PK 值 0",
        ChronicleLog.line(catalog, MapId("D2079"), Chronicle.PlayerSlain("丙", 40, Cell(1, 2), Slayer.Human("丁"), DeathVerdict.Ordinary, 250, Vector(ItemName("金创药(中量)"), ItemName("裁决之杖"))), _ => None) ==
          "玩家死亡：丙 40 级 牛魔寺庙大厅(D2079) (1,2)，被玩家「丁」杀死，不算 PK，死时 PK 值 250，掉了：金创药(中量)、裁决之杖",
        ChronicleLog.line(catalog, MapId("D2079"), Chronicle.PetSlain("甲", MonsterName("虎卫"), 3, Cell(5, 6), Slayer.Mob(MonsterName("虎卫"))), n => Option.when(n == "甲")("alice")) ==
          "宝宝死亡：甲（账号 alice） 的宝宝「虎卫」3 级 牛魔寺庙大厅(D2079) (5,6)，被怪物「虎卫」杀死"
      )
    }
  )
