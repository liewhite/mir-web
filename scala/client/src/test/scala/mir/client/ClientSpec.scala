package mir.client

import mir.client.assets.MapData
import mir.client.game.*
import mir.client.input.{Input, Joystick, KeyMove, KeyStick, MoveKey, Pt, Stick}
import mir.client.net.{LinkEvent, NetWatch, ServerClock, Transport}
import mir.client.render.{Frames, Hit, Picking}
import mir.core.*
import mir.data.*
import mir.model.*
import mir.protocol.*
import mir.rules.Rng
import mir.terrain.Terrain
import mir.world.*
import zio.json.*
import zio.test.*

import scala.concurrent.Future
import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport
import scala.scalajs.js.typedarray.{ArrayBuffer, DataView}

@js.native
@JSImport("node:fs", JSImport.Namespace)
private object NodeFs extends js.Object:
  def readFileSync(path: String, encoding: String): String = js.native

@js.native
@JSImport("node:process", JSImport.Namespace)
private object NodeProcess extends js.Object:
  val env: js.Dictionary[String] = js.native

/**
 * 客户端纯逻辑：帧号、摇杆、对时、本地先走，以及客户端核心 + 意图接在真世界（mir.world.World，同步跑）上：
 * 摇杆走路时本地画的位置和服务端一致、被拒能拉回、锁怪攻击能打死怪。
 */
object ClientSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    val p = NodeProcess.env.get("MIR_GAME_JSON").getOrElse(sys.error("缺环境变量 MIR_GAME_JSON（用 sbt test 跑）"))
    Catalog.decode(NodeFs.readFileSync(p, "utf8")).fold(e => throw new AssertionError(e), identity)

  /** 造一个 w×h 的地图文件（M176 格式），blocked 里的格子不能走。 */
  private def mapBin(w: Int, h: Int, blocked: Set[Cell]): ArrayBuffer =
    val n   = w * h
    val buf = new ArrayBuffer(8 + n * 9)
    val dv  = new DataView(buf)
    "M176".zipWithIndex.foreach((c, i) => dv.setUint8(i, c.toByte))
    dv.setUint16(4, w, true)
    dv.setUint16(6, h, true)
    blocked.foreach(c => dv.setUint8(8 + c.y * w + c.x, 1))
    buf

  /** 已下好的 0 号图：进 0 号图时不等下载，马上进入画面 */
  private def map0: MapData = MapData.parse(MapId("0"), "0", mapBin(40, 40, Set.empty)).fold(e => throw new AssertionError(e), identity)

  private val testMap = MapDef(MapId("T"), "T", "测试", Set.empty, 40, 40)

  /** 世界 + 客户端，同步推进：每 50 毫秒 tick 一次，消息立刻交给客户端。 */
  private final class Rig(blocked: Set[Cell] = Set.empty, size: Int = 40):
    val mapDef = testMap.copy(width = size, height = size)
    val md    = MapData.parse(testMap.id, "T", mapBin(size, size, blocked)).fold(e => throw new AssertionError(e), identity)
    var now   = 0.0
    val world = World(catalog, mapDef, md.terrain, Rng.seeded(3), UidSource.counter(1), Millis(0))
    /** 客户端的数据表里也要有这张测试图（安全区看地图标记，PK 判定要查 MapDef） */
    val client = GameClient(Catalog(catalog.data.copy(maps = mapDef :: catalog.data.maps)), ClientEnv(() => now, _ => Future.successful(md), (_, _, _) => ()))
    val ctl    = Controller(client)
    var me     = ActorId(0)
    val sent   = scala.collection.mutable.ArrayBuffer.empty[ClientCmd]
    client.map = Some(md) // 测试里不等下载

    client.connect(new Transport:
      def send(cmd: ClientCmd): Unit =
        sent += cmd
        cmd match
          case g: GameCmd => world.handle(me, g)
          case _          => ()
      def close(): Unit = ()
    )

    def join(at: Cell): Unit =
      val d = CharacterData.newbie(catalog, "甲", Job.Warrior, Sex.Male, UidSource.counter(1000))
      me = world.join(d.copy(place = Place(mapDef.id, at)))
      deliver()

    def deliver(): Unit =
      // 走一遍 JSON，和网络上一样
      world.flush().messages.getOrElse(me, Vector.empty).foreach { m =>
        client.receive(LinkEvent.Received(m.toJson.fromJson[ServerMsg].fold(e => throw new AssertionError(e), identity)))
      }

    /** 推进 ms 毫秒：每 50 毫秒客户端走一帧、世界 tick 一次。 */
    def run(ms: Int): Unit = (0 until ms by 50).foreach { _ =>
      now += 50
      ctl.update()
      world.tick(Millis(now.toLong))
      deliver()
    }

    def serverCell: Cell = world.player(me).get.currentCell

  def spec = suite("客户端")(
    test("素材地址带所在目录的版本（#1420）；本机开发页的旧格式全素材一个版本，认不出当 0") {
      import mir.client.assets.{AssetCache, Assets}
      import Assets.Versions
      val perDir  = Assets(Versions.parse(js.JSON.parse("""{"dirs":{"data":"d1","img/hum":"h1","":"r1"}}""")), AssetCache.Off)
      val uniform = Assets(Versions.parse(js.JSON.parse("""{"v":1795848493}""")), AssetCache.Off)
      val unknown = Assets(Versions.parse(js.JSON.parse("""{}""")), AssetCache.Off)
      assertTrue(
        perDir.url("data/game.json") == "assets/data/game.json?v=d1",
        perDir.url("img/hum/0_0.png") == "assets/img/hum/0_0.png?v=h1",
        perDir.url("version.json") == "assets/version.json?v=r1",
        perDir.url("img/new/0.json") == "assets/img/new/0.json?v=0",
        uniform.url("img/hum/0_0.png") == "assets/img/hum/0_0.png?v=1795848493",
        unknown.url("data/game.json") == "assets/data/game.json?v=0",
        AssetCache.versioned("https://mir.leeliewhite.com/assets/ground/0/3_5.webp?v=abc").contains("ground/0/3_5.webp" -> "abc"),
        AssetCache.versioned("https://mir.leeliewhite.com/other").isEmpty
      )
    },
    test("人物帧号照原版动作表：走路第 3 帧、站立循环、死后停在最后一帧") {
      val walk = ActionView(ActKind.Walk, Millis(0), 600, from = Some(Cell(0, 0)))
      assertTrue(
        Frames.human(walk, Dir.Right, Millis(250), dead = false) == 64 + 2 * 8 + 2,
        Frames.human(walk, Dir.Up, Millis(5000), dead = false) == (5000 / 200) % 4,
        Frames.human(ActionView(ActKind.Die, Millis(0), 480), Dir.Down, Millis(9000), dead = true) == 536 + 4 * 8 + 3,
        Frames.npcOffset(24) == 1470,
        // 身上特效（#1769）：站着时自己在 方向×8 起的 8 帧里每 200ms 换一帧，其余动作跟身子同帧；朝下画在身后
        Frames.humEffect(15, 3, Dir.Right, Millis(1000)) == 14 * 600 + 2 * 8 + 5,
        Frames.humEffect(15, 64 + 2 * 8 + 2, Dir.Right, Millis(1000)) == 14 * 600 + 64 + 2 * 8 + 2,
        Frames.humEffectBehind(Dir.Down), !Frames.humEffectBehind(Dir.Up),
        Frames.goldLook(500) == 115
      )
    },
    test("剑术照原版（#1361）：身子用普通攻击动作，刀光帧跟身子同一帧，烈火用 3480；挖矿用重击动作没刀光") {
      def heavy(s: HitStyle) = ActionView(ActKind.Heavy, Millis(0), 510, hit = Some(s))
      val fire = heavy(HitStyle.Fire)
      val dig  = ActionView(ActKind.Heavy, Millis(0), 510)
      val at   = Millis(255) // 6 帧摊 510ms，第 3 帧
      assertTrue(
        Frames.human(fire, Dir.Right, at, dead = false) == 200 + 2 * 8 + 3,
        Frames.swordLightFrame(fire, Dir.Right, at) == Some("magic" -> (3480 + 2 * 10 + 3)),
        Frames.swordLightFrame(heavy(HitStyle.Wide), Dir.Up, Millis(0)) == Some("magic" -> 1700),
        // 逐日剑法（#1764）：magic6 512 起每方向 10 帧，身子同普通一刀
        Frames.swordLightFrame(heavy(HitStyle.Sun), Dir.Right, at) == Some("magic6" -> (512 + 2 * 10 + 3)),
        Frames.human(heavy(HitStyle.Sun), Dir.Right, at, dead = false) == 200 + 2 * 8 + 3,
        Frames.human(heavy(HitStyle.Power), Dir.Up, Millis(0), dead = false) == 200,
        Frames.swordLightFrame(fire, Dir.Right, Millis(510)).isEmpty,
        Frames.human(dig, Dir.Up, Millis(0), dead = false) == 264,
        Frames.swordLightFrame(dig, Dir.Up, Millis(0)).isEmpty
      )
    },
    test("怪物帧号：石像停在 ActDeath 第一帧，埋着的食人花钻出用走路帧") {
      val m     = catalog.monster(MonsterName("祖玛雕像")).get
      val t     = catalog.actions(m).get
      val stand = ActionView(ActKind.Stand, Millis(0), 0)
      val herb  = catalog.monster(MonsterName("食人花")).get
      val ht    = catalog.actions(herb).get
      val dig   = ActionView(ActKind.DigUp, Millis(0), ht.walk.frames * 100)
      assertTrue(
        Frames.monster(t, MonsterLook.of(m), stand, Dir.Up, Millis(100), dead = false, Cover.Stone) == t.death.start,
        Frames.monster(ht, MonsterLook.of(herb), dig, Dir.Left, Millis(0), dead = false, Cover.Open) == ht.walk.start
      )
    },
    test("点选角色（#1284）：像素命中优先，大图的透明边不抢点击；再退到正中 40×70；自己不算；手机放宽兜底") {
      type Body = (Int, Int) => Boolean
      val full: Body = (_, _) => true
      // 神兽：200×200 的大图，只有右下 (120..200, 120..200) 是实的，站在人前一行
      val beastBody: Body = (x, y) => x >= 120 && y >= 120
      val man   = Hit[Body](ActorId(1), 100, 100, 40, 70, row = 10, full)
      val beast = Hit[Body](ActorId(2), 0, 0, 200, 200, row = 11, beastBody)
      val me    = Hit[Body](ActorId(9), 0, 0, 300, 300, row = 12, full)
      val hits  = Vector(man, beast, me)
      def at(x: Double, y: Double, slop: Double = 0) = Picking.pick(hits, x, y, slop, ActorId(9))((b, x, y) => b(x, y))
      assertTrue(
        at(110, 110).contains(ActorId(1)), // 人身上：神兽框盖着但那里透明
        at(150, 150).contains(ActorId(2)), // 神兽实处，且盖在人前面
        at(119, 150).contains(ActorId(1)), // 实处边缘一格（左邻点透明）不算神兽
        at(85, 95).contains(ActorId(2)),   // 都没按像素点中：神兽正中 40×70（80..120, 65..135）
        at(10, 10).isEmpty,                // 神兽透明边、不在正中：谁也不算（自己也不算）
        at(10, 10, slop = 20).isEmpty,     // 放宽也从正中算起，透明边不算
        at(70, 60, slop = 14).contains(ActorId(2)), // 离神兽正中 10 以内
        Picking.pick(Vector(man), 145, 100, 10, ActorId(9))((b, x, y) => b(x, y)).contains(ActorId(1))
      )
    },
    test("摇杆：死区不动、8 方向取整、推远了跑") {
      val j = Joystick()
      j.start(1, Pt(100, 100))
      val still = j.move(Pt(105, 103))
      val right = j.move(Pt(130, 102))
      val upFar = j.move(Pt(100, 20))
      val knob  = j.knob
      val diag  = j.move(Pt(70, 130))
      assertTrue(
        still.isEmpty,
        right.contains(Stick(Dir.Right, run = false)),
        upFar.contains(Stick(Dir.Up, run = true)),
        knob == Pt(100, 100 - Joystick.Radius),
        diag.map(_.dir).contains(Dir.DownLeft)
      )
    },
    test("底栏血球当摇杆（#1278）：按在摇杆区算摇杆、也算界面占用；被上层窗口或按钮盖住的地方不算；区外照旧") {
      import mir.client.ui.{Button, Hits, Rect}
      val h = Hits()
      h.area(Rect(0, 349, 800, 251))  // 底栏
      h.stick(Rect(0, 349, 200, 251)) // 血/魔球一块
      h.area(Rect(150, 300, 100, 100)) // 盖在上面的窗口
      h.button(Button(Rect(20, 560, 20, 20), () => ()))
      assertTrue(
        h.stickAt(60, 480),
        h.covers(60, 480),
        !h.stickAt(160, 380), // 窗口盖住
        !h.stickAt(30, 570),  // 上层按钮
        !h.stickAt(300, 480), // 区外（聊天框那边）
        !h.stickAt(60, 300)
      )
    },
    test("键盘摇杆：单键 4 方向、组合斜走、默认跑 Shift 走、斜走松一键先等等、全松开停") {
      val k     = KeyStick()
      val w     = k.press(MoveKey.W)
      val wd    = k.press(MoveKey.D)
      val again = k.press(MoveKey.D)
      val slow  = k.shift(true)
      val fast  = k.shift(false)
      val wOff  = k.release(MoveKey.W) // 斜走松一个：等一下
      val left  = k.current
      val dOff  = k.release(MoveKey.D)
      val sa    = (k.press(MoveKey.S), k.press(MoveKey.A))._2
      val ad    = k.press(MoveKey.D) // A+D 抵消只剩 S
      val lost  = k.clear()
      val idle  = k.clear()
      val ws    = (k.press(MoveKey.W), k.press(MoveKey.S))._2 // 相对两键抵消：停
      assertTrue(
        w == KeyMove.Go(Stick(Dir.Up, run = true)),
        wd == KeyMove.Go(Stick(Dir.UpRight, run = true)),
        again == KeyMove.Same,
        slow == KeyMove.Go(Stick(Dir.UpRight, run = false)),
        fast == KeyMove.Go(Stick(Dir.UpRight, run = true)),
        wOff == KeyMove.Settle,
        left.contains(Stick(Dir.Right, run = true)),
        dOff == KeyMove.Stop,
        sa == KeyMove.Go(Stick(Dir.DownLeft, run = true)),
        ad == KeyMove.Go(Stick(Dir.Down, run = true)),
        lost == KeyMove.Stop,
        idle == KeyMove.Same,
        ws == KeyMove.Stop,
        MoveKey.of("KeyW").contains(MoveKey.W),
        MoveKey.of("KeyQ").isEmpty
      )
    },
    test("按键事件（#1298）：浏览器自动填充发的不带 key/code 的事件不算真按键；F 键照常认") {
      def ev(fields: (String, js.Any)*) = js.Dynamic.literal(fields*).asInstanceOf[org.scalajs.dom.KeyboardEvent]
      assertTrue(
        Input.realKey(ev("key" -> "w", "code" -> "KeyW")),
        !Input.realKey(ev()),
        !Input.realKey(ev("key" -> "w")),
        !Input.realKey(ev("code" -> "KeyW")),
        !Input.realKey(ev("key" -> null, "code" -> null)),
        Input.fKey("F3").contains(3),
        Input.fKey("F9").isEmpty,
        Input.fKey("f").isEmpty
      )
    },
    test("聊天栏翻看（#1364）：在最底下跟着新消息走；往回翻着时新消息不拉走视图、记条数，翻回最底下清零；翻不过头；超出只留最近的行") {
      import mir.client.ui.{ChatLine, ChatLog}
      def line(s: String)   = Vector(ChatLine(s, "#fff", "#000"))
      def texts(l: ChatLog) = l.visible.map(_.text)
      val l                 = ChatLog(keep = 10, view = 3)
      (1 to 5).foreach(i => l.add(line(s"m$i")))
      val following = texts(l)
      l.scroll(1)
      val back1 = texts(l)
      l.add(line("m6"))
      l.add(Vector(ChatLine("m7a", "#fff", "#000"), ChatLine("m7b", "#fff", "#000")))
      val stayed = texts(l)
      val unseen = l.unseenCount
      l.pageUp()
      val top = texts(l) // 只有 8 行，最多翻到最早那行在最上面
      l.pageDown(); l.pageDown()
      val bottom = (texts(l), l.unseenCount, l.scrolledBack)
      (1 to 5).foreach(i => l.add(line(s"n$i")))
      val trimmed = l.rows.size
      l.scroll(100)
      val oldest = texts(l)
      assertTrue(
        following == Vector("m3", "m4", "m5"),
        back1 == Vector("m2", "m3", "m4"),
        stayed == Vector("m2", "m3", "m4"),
        unseen == 2,
        top == Vector("m1", "m2", "m3"),
        bottom == (Vector("m6", "m7a", "m7b"), 0, 0),
        trimmed == 10,
        oldest == Vector("m4", "m5", "m6")
      )
    },
    test("聊天栏折行和拖动、滚轮的步子（#1364）：超宽按字折；移动攒够一行高才翻一行，余下的留着") {
      import mir.client.ui.ChatLog
      val measure = (s: String) => s.length * 10.0
      val steps   = ChatLog.Steps(12)
      val moves   = List(5.0, 5.0, 5.0, 30.0, -40.0).map(steps.move)
      assertTrue(
        ChatLog.wrap("abc", 30, measure) == Vector("abc"),
        ChatLog.wrap("abcdefg", 30, measure) == Vector("abc", "def", "g"),
        moves == List(0, 0, 1, 2, -2)
      )
    },
    test("对时：按往返的一半校正，往返太慢的不采信") {
      val c = ServerClock()
      c.roughly(Millis(10_000), 100)
      c.pong(sentLocal = 1000, server = Millis(11_000), local = 1100) // 往返 100：服务器此刻 ≈ 11050
      val good = c.now(1100)
      c.pong(sentLocal = 2000, server = Millis(50_000), local = 2500) // 往返 500，不采信
      assertTrue(good == Millis(11_050), c.now(1200) == Millis(11_150))
    },
    test("地图文件解析：宽高、能不能走和共用的 Terrain.parseBin 一致") {
      val buf = mapBin(5, 4, Set(Cell(2, 1)))
      val md  = MapData.parse(MapId("x"), "x", buf).toOption.get
      val bad = MapData.parse(MapId("x"), "x", new ArrayBuffer(12))
      assertTrue(md.width == 5, md.height == 4, !md.terrain.walkable(Cell(2, 1)), md.terrain.walkable(Cell(1, 1)), md.objectAt(0, 0).isEmpty, bad.isLeft)
    },
    test("摇杆一直推：本地先走，每一步服务端都同意，停下后本地和服务端在同一格") {
      val r = Rig()
      r.join(Cell(10, 10))
      r.ctl.stick(Dir.Right, run = false)
      r.run(3000)
      r.ctl.stickReleased()
      r.run(1000)
      val walks  = r.sent.count(_.isInstanceOf[GameCmd.Walk])
      val denied = r.client.motion.blockedUntil > Millis.zero
      assertTrue(walks >= 4, !denied, r.client.self.map(_.cell).contains(r.serverCell), r.serverCell == Cell(10 + walks, 10))
    },
    test("中了寒冰掌减速（#1773）：本地先走按同样拉长的时长预测，一直推摇杆不被拉回、走得比平时少，换回服务端的自己时步长一致") {
      def walk(slowed: Boolean): (Int, Boolean, Boolean, Option[Int]) =
        val r = Rig()
        r.join(Cell(10, 10))
        if slowed then WorldAccess.slow(r.world, r.me, 60_000)
        r.deliver()
        r.ctl.stick(Dir.Right, run = false)
        r.run(3000)
        val dur = r.client.self.map(_.action.duration)
        r.ctl.stickReleased()
        r.run(2000)
        val walks = r.sent.count(_.isInstanceOf[GameCmd.Walk])
        (walks, r.client.motion.blockedUntil > Millis.zero, r.client.self.map(_.cell).contains(r.serverCell) && r.serverCell == Cell(10 + walks, 10), dur)
      val (fast, fastDenied, fastSame, fastDur) = walk(slowed = false)
      val (slow, slowDenied, slowSame, slowDur) = walk(slowed = true)
      assertTrue(
        !fastDenied, !slowDenied, fastSame, slowSame, slow >= 2, slow < fast,
        fastDur.contains(mir.rules.Pace.WalkMs), slowDur.contains(mir.rules.Pace.stepMs(mir.rules.Pace.WalkMs, slowed = true)),
        slowDur.exists(_ > mir.rules.Pace.WalkMs)
      )
    },
    test("推着跑：两格一步，撞墙前绕开，不被拉回") {
      val r = Rig(blocked = (0 until 40).map(y => Cell(20, y)).filter(_.y != 25).toSet)
      r.join(Cell(10, 10))
      r.ctl.stick(Dir.Right, run = true)
      r.run(4000)
      val runs = r.sent.count(_.isInstanceOf[GameCmd.Run])
      assertTrue(runs >= 2, r.serverCell.x < 20, r.client.self.map(_.cell).contains(r.serverCell))
    },
    test("服务端不同意（本地以为能走、其实被挡）：拉回到服务端的位置") {
      val r = Rig()
      r.join(Cell(10, 10))
      // 服务端先把人挪走（模拟自动功能移动），客户端还按旧位置发
      val stale = r.client.self.get
      r.client.motion = r.client.motion.step(stale, Dir.Down, run = false, r.client.serverNow)._1
      r.client.send(GameCmd.Walk(Cell(9, 9), Dir.Down))
      r.deliver()
      r.run(100)
      assertTrue(r.client.self.map(_.cell).contains(Cell(10, 10)), r.serverCell == Cell(10, 10))
    },
    test("点怪锁定、按攻击键：走过去打死它，拿到经验") {
      val r = Rig()
      r.join(Cell(10, 10))
      val chick = WorldAccess.spawn(r.world, catalog.monster(MonsterName("鸡")).get, Cell(14, 10)).get
      r.deliver()
      r.ctl.tapActor(chick.id)
      val locked = r.client.locked
      r.ctl.attack()
      r.run(15000)
      assertTrue(
        locked.contains(chick.id),
        r.sent.exists(_.isInstanceOf[GameCmd.Attack]),
        r.world.actor(chick.id).forall(_.isDead),
        r.client.view.stats.exists(_.exp.value > 0)
      )
    },
    test("点宝宝锁定后放治愈术：目标是宝宝（不是旁边的怪）；攻击键不打宝宝、改打怪；没锁自己人就治自己") {
      val r = Rig()
      r.join(Cell(10, 10))
      val chick = WorldAccess.spawn(r.world, catalog.monster(MonsterName("鸡")).get, Cell(11, 10)).get
      val pet   = WorldAccess.spawn(r.world, catalog.monster(MonsterName("蛤蟆")).get, Cell(14, 10)).get
      WorldAccess.adopt(r.world, pet, r.me)
      r.deliver()
      def lastCast = r.sent.collect { case c: GameCmd.Cast => c }.lastOption
      r.ctl.tapActor(pet.id)
      r.ctl.castSkill(mir.model.Skill.Healing.id)
      val onPet = lastCast
      r.ctl.attack()
      val afterAttack = r.client.locked
      r.ctl.castSkill(mir.model.Skill.Healing.id)
      val onSelf = lastCast
      assertTrue(
        onPet.exists(c => c.target.contains(pet.id) && r.client.actor(pet.id).exists(_.cell == c.cell)),
        afterAttack.contains(chick.id),
        onSelf.exists(c => c.target.isEmpty && c.cell == Cell(10, 10))
      )
    },
    test("原版鼠标操作（#1353）：左键点怪走过去打死；点别的玩家只锁定、按住 Shift 才打；点空地按着朝鼠标走、Shift 点空地原地空砍；电脑默认、触屏没有") {
      import mir.client.input.ControlMode
      import mir.client.render.ViewOptions
      val r = Rig()
      r.join(Cell(10, 10))
      val d     = CharacterData.newbie(catalog, "乙", Job.Taoist, Sex.Male, UidSource.counter(5000))
      val other = r.world.join(d.copy(place = Place(r.mapDef.id, Cell(10, 13))))
      val chick = WorldAccess.spawn(r.world, catalog.monster(MonsterName("鸡")).get, Cell(14, 10)).get
      WorldAccess.attackMode(r.world, r.me, mir.model.AttackMode.All) // 全体攻击才打得到人（#1438）
      r.run(3000) // 过了进图保护（Pk.ArrivalGraceMs）
      val onPlayer = r.ctl.leftClick(Pointing(Cell(10, 13), Some(other)), force = false)
      val playerOnlyLocked = r.client.locked.contains(other) && r.ctl.intent == mir.client.game.Intent.Idle
      r.ctl.leftClick(Pointing(Cell(10, 13), Some(other)), force = true)
      val forced = r.ctl.intent == mir.client.game.Intent.Fight(other)
      val onChick = r.ctl.leftClick(Pointing(Cell(14, 10), Some(chick.id)), force = false)
      val fights  = r.ctl.intent == mir.client.game.Intent.Fight(chick.id) && r.client.locked.contains(chick.id)
      r.run(15000)
      val killed = r.world.actor(chick.id).forall(_.isDead)
      val start  = r.serverCell
      val ground = r.ctl.leftClick(Pointing(start.step(Dir.Left, 3), None), force = false)
      r.ctl.steer(-3, 0, run = false)
      r.run(1500)
      r.ctl.stickReleased()
      r.run(1000)
      val walkedWest = r.serverCell.x < start.x && r.serverCell.y == start.y
      // Shift+点空地：原地朝那边空砍，人不动；松开就停
      val before = r.sent.count(_.isInstanceOf[GameCmd.Attack])
      val here   = r.serverCell
      val swing  = r.ctl.leftClick(Pointing(here.step(Dir.Up, 3), None), force = true)
      r.run(2000)
      val swung = r.sent.collect { case GameCmd.Attack(d, None) => d }.lastOption
      val swings = r.sent.count(_.isInstanceOf[GameCmd.Attack]) - before
      r.ctl.swingReleased()
      r.run(500)
      val stopped = r.ctl.intent == mir.client.game.Intent.Idle && r.serverCell == here
      assertTrue(
        onPlayer == LeftClick.Done, playerOnlyLocked, forced,
        onChick == LeftClick.Done, fights, killed,
        ground == LeftClick.Walk, walkedWest,
        swing == LeftClick.Swing, swung.contains(Dir.Up), swings >= 2, stopped,
        ControlMode.of(touch = false, ViewOptions()) == ControlMode.Classic,
        ControlMode.of(touch = true, ViewOptions()) == ControlMode.Touch,
        ControlMode.of(touch = false, ViewOptions(classicControls = false)) == ControlMode.Touch,
        // 旧页面存的设置没有技能环这项（#1830）：读出来默认开，别的项照旧
        zio.json.DecoderOps("""{"soundOn":false}""").fromJson[ViewOptions] == Right(ViewOptions(soundOn = false, classicSkillRing = true))
      )
    },
    test("原版走向照 GetNextDirection：离得远时差一格算正方向，同一格算下") {
      def t(dx: Int, dy: Int) = Controller.towards(Cell(0, 0), Cell(dx, dy))
      assertTrue(
        t(1, 5) == Dir.Down, t(-1, -5) == Dir.Up, t(5, 1) == Dir.Right, t(-5, -1) == Dir.Left,
        t(3, 3) == Dir.DownRight, t(2, -1) == Dir.UpRight, t(0, 0) == Dir.Down
      )
    },
    test("原版鼠标操作放技能（#1353）：指着怪打它并锁定；指着空地打锁定的，没锁就打向那格；火墙落在指着的格子、不管锁定") {
      val r = Rig()
      r.join(Cell(10, 10))
      val a = WorldAccess.spawn(r.world, catalog.monster(MonsterName("鸡")).get, Cell(13, 10)).get
      val b = WorldAccess.spawn(r.world, catalog.monster(MonsterName("鸡")).get, Cell(10, 14)).get
      r.deliver()
      def lastCast = r.sent.collect { case c: GameCmd.Cast => c }.last
      val thunder  = mir.model.Skill.Thunder.id
      val fireWall = mir.model.Skill.FireWall.id
      r.ctl.castSkill(thunder, Aim.Mouse(Pointing(Cell(15, 15), None)))
      val nothing = lastCast
      r.ctl.castSkill(thunder, Aim.Mouse(Pointing(Cell(10, 14), Some(b.id))))
      val pointed = lastCast
      val lockedB = r.client.locked.contains(b.id)
      r.ctl.castSkill(thunder, Aim.Mouse(Pointing(Cell(12, 8), None)))
      val keepsLock = lastCast
      r.ctl.castSkill(fireWall, Aim.Mouse(Pointing(Cell(12, 8), None)))
      val wall = lastCast
      r.ctl.castSkill(fireWall, Aim.Mouse(Pointing(Cell(13, 10), Some(a.id))))
      val wallOnA = lastCast
      assertTrue(
        nothing.target.isEmpty && nothing.cell == Cell(15, 15),
        pointed.target.contains(b.id) && pointed.cell == Cell(10, 14), lockedB,
        keepsLock.target.contains(b.id),
        wall.target.isEmpty && wall.cell == Cell(12, 8),
        wallOnA.target.isEmpty && wallOnA.cell == Cell(13, 10),
        r.client.locked.contains(b.id)
      )
    },
    test("PK（#1225）：锁定别的玩家按攻击键就走过去打他，自己名字变灰；没锁定时攻击键只找怪") {
      val r = Rig()
      r.join(Cell(10, 10))
      val d     = CharacterData.newbie(catalog, "乙", Job.Taoist, Sex.Male, UidSource.counter(5000))
      val other = r.world.join(d.copy(place = Place(r.mapDef.id, Cell(13, 10))))
      WorldAccess.attackMode(r.world, r.me, mir.model.AttackMode.All)
      r.run(3000) // 过了进图保护（Pk.ArrivalGraceMs）
      r.ctl.attack()
      val noMonster = r.client.locked.isEmpty
      r.ctl.tapActor(other)
      val attackable = r.client.actor(other).exists(r.client.canAttack)
      r.ctl.attack()
      r.run(3000)
      val hurt = r.world.actor(other).exists(a => a.isDead || a.currentHp < a.maxHp)
      val gray = r.client.self.map(_.look).collect { case h: Look.Human => h.pk }.contains(mir.rules.PkStanding.Brawler)
      assertTrue(noMonster, attackable, !r.client.isEnemy(r.client.actor(other).get), hurt, gray)
    },
    test("攻击模式（#1438）：和平模式别的玩家点了只锁定；编组不打队友；全体队友也打；善恶白名只打红名") {
      import mir.model.AttackMode
      val r = Rig()
      r.join(Cell(10, 10))
      val d     = CharacterData.newbie(catalog, "乙", Job.Taoist, Sex.Male, UidSource.counter(5000))
      val other = r.world.join(d.copy(place = Place(r.mapDef.id, Cell(13, 10))))
      r.run(3000)
      def can(mode: AttackMode) =
        WorldAccess.attackMode(r.world, r.me, mode)
        r.run(100)
        r.client.view.attackMode == mode && r.client.actor(other).exists(r.client.canAttack)
      val peace = !can(AttackMode.Peace)
      val all   = can(AttackMode.All)
      val good  = !can(AttackMode.RedWhite) // 对方不是红名
      r.client.view = r.client.view.copy(group = mir.protocol.GroupView(members = List("乙")))
      val group = !can(AttackMode.Group)
      val mate  = can(AttackMode.All)
      assertTrue(peace, all, good, group, mate)
    },
    test("连点攻击键（关着按住攻击）：每刀都被服务端收下，间隔等于攻击间隔（#1321：原来 600 毫秒发一刀、一半被丢、实际 1200）") {
      val r = Rig()
      r.join(Cell(10, 10))
      WorldAccess.settings(r.world, r.me, _.copy(stickyAttack = false))
      val dummy = WorldAccess.spawn(r.world, catalog.monster(MonsterName("鸡")).get, Cell(11, 10)).get
      r.run(500)
      r.ctl.tapActor(dummy.id)
      val hits = scala.collection.mutable.LinkedHashSet.empty[Millis]
      (0 until 200).foreach { _ =>
        WorldAccess.setHp(dummy, 1_000_000)
        if r.ctl.intent == mir.client.game.Intent.Idle then r.ctl.attack()
        r.run(50)
        r.client.view.self.map(_.action).filter(a => a.kind == ActKind.Attack || a.kind == ActKind.Heavy).foreach(a => hits += a.startedAt)
      }
      val sent = r.sent.count(_.isInstanceOf[GameCmd.Attack])
      val gaps = hits.toVector.sliding(2).collect { case Vector(a, b) => b - a }.toVector
      val want = r.client.view.stats.get.stats.hitInterval.toLong
      assertTrue(sent == hits.size, hits.size >= 9, gaps.forall(g => g >= want && g <= want + 50))
    },
    test("砍完马上推摇杆走开（按住攻击开着、服务端替你接着砍）：不被拉回（#1321）") {
      val r = Rig()
      r.join(Cell(10, 10))
      val dummy = WorldAccess.spawn(r.world, catalog.monster(MonsterName("鸡")).get, Cell(9, 10)).get
      r.run(500)
      r.ctl.tapActor(dummy.id)
      r.ctl.attack()
      (0 until 40).foreach { _ =>
        WorldAccess.setHp(dummy, 1_000_000)
        r.run(50)
      }
      val attacking = r.client.view.self.exists(a => a.action.kind == ActKind.Attack || a.action.kind == ActKind.Heavy)
      r.ctl.stick(Dir.Right, run = false)
      (0 until 40).foreach { _ =>
        WorldAccess.setHp(dummy, 1_000_000)
        r.run(50)
      }
      assertTrue(attacking, r.client.motion.blockedUntil == Millis.zero, r.serverCell.x > 10)
    },
    test("自己下一个动作的时刻（#1321）：自己发的按发出时刻+服务端的忙；视野里的动作按开始时刻+忙−允许早到+误差余地，取晚的") {
      import mir.rules.Pace
      def act(kind: ActKind, at: Long, dur: Int) = ActionView(kind, Millis(at), dur)
      val own     = SelfPace().sent(Millis(1000), Pace.hitBusyMs(900))
      val ownHit  = own.readyAt(act(ActKind.Attack, 1030, Pace.HitAnimMs), 900)
      val autoHit = SelfPace().readyAt(act(ActKind.Attack, 1000, Pace.HitAnimMs), 900)
      val autoMag = SelfPace().readyAt(act(ActKind.Spell, 1000, Pace.SpellAnimMs), 900)
      val fast    = SelfPace().readyAt(act(ActKind.Attack, 1000, Pace.HitAnimMs), 300)
      val walking = SelfPace().readyAt(act(ActKind.Walk, 1000, Pace.WalkMs), 900)
      // #1525：放完魔法走跑只等施法动作，下一个魔法等满施法间隔
      val ownMag   = SelfPace().spellSent(Millis(1000), Pace.SpellIntervalMs)
      val ownMagAt = ownMag.readyAt(act(ActKind.Spell, 1030, Pace.SpellAnimMs), 900)
      val spell    = act(ActKind.Spell, 1000, Pace.SpellAnimMs)
      assertTrue(
        ownHit == Millis(1900), autoHit == Millis(1000 + 900 - Pace.EarlyMs + SelfPace.LagMs), autoMag == Millis(1000 + Pace.SpellAnimMs),
        fast == Millis(1510), walking == Millis.zero,
        ownMagAt == Millis(1030 + Pace.SpellAnimMs), !ownMag.spellReady(spell, Pace.SpellIntervalMs, Millis(1000 + Pace.SpellIntervalMs - 1)),
        ownMag.spellReady(spell, Pace.SpellIntervalMs, Millis(1000 + Pace.SpellIntervalMs)),
        !SelfPace().spellReady(spell, Pace.SpellIntervalMs, Millis(1000 + Pace.SpellIntervalMs - Pace.EarlyMs + SelfPace.LagMs - 1)),
        SelfPace().spellReady(spell, Pace.SpellIntervalMs, Millis(1000 + Pace.SpellIntervalMs - Pace.EarlyMs + SelfPace.LagMs)),
        // 攻速缩短了施法间隔（#1668）：按自己的间隔排
        SelfPace().spellSent(Millis(1000), 640).spellReady(spell, 640, Millis(1640)),
        !SelfPace().spellSent(Millis(1000), 640).spellReady(spell, 640, Millis(1639))
      )
    },
    test("点全景地图走过去：寻路走到那一格停下") {
      val r = Rig(blocked = (8 to 14).map(y => Cell(12, y)).toSet)
      r.join(Cell(10, 10))
      r.ctl.goTo(Cell(16, 11))
      r.run(8000)
      assertTrue(r.serverCell == Cell(16, 11), r.ctl.intent == mir.client.game.Intent.Idle)
    },
    test("全景地图点长墙对面：先算好整条路绕过去（只靠就近寻路会卡在墙前），点墙里走到最近处") {
      val wall = (0 to 110).map(y => Cell(60, y)).toSet
      val r    = Rig(blocked = wall, size = 120)
      r.join(Cell(55, 10))
      r.ctl.goTo(Cell(65, 10))
      r.run(120000)
      val far = r.serverCell
      r.ctl.goTo(Cell(60, 5)) // 墙里
      r.run(10000)
      assertTrue(far == Cell(65, 10), r.serverCell.chebyshev(Cell(60, 5)) == 1, r.ctl.intent == mir.client.game.Intent.Idle)
    },
    test("沿路走：走过的去掉、朝前面第 8 格走，到了算到，被挤离路要重算") {
      import mir.client.game.Travel
      val route = Travel.plan(_.y == 0, Cell(0, 0), Cell(20, 0)).get
      val on    = Travel.follow(route, Cell(3, 0))
      val near  = Travel.follow(route, Cell(3, 1))
      assertTrue(
        route.cells.size == 20, route.dest == Cell(20, 0),
        on == Travel.Step.Next(Travel.Route.of((4 to 20).map(Cell(_, 0)).toVector).get, Cell(11, 0)),
        near match { case Travel.Step.Next(rest, to) => rest.cells.head == Cell(4, 0) && to == Cell(11, 0); case _ => false },
        Travel.follow(route, Cell(20, 0)) == Travel.Step.Arrived,
        Travel.follow(route, Cell(10, 5)) == Travel.Step.OffRoute,
        Travel.plan(_ => false, Cell(0, 0), Cell(5, 5)).isEmpty,
        Travel.snap(c => c.x != 5, Cell(5, 3), Cell(9, 3)) == Cell(6, 3), Travel.snap(c => c.x != 5, Cell(5, 3), Cell(0, 3)) == Cell(4, 3)
      )
    },
    test("素材下载缓存（#1251）：失败不记死，过了重试间隔再要就重下；404 记成没有不再下；同一块同时只下一份") {
      import mir.client.assets.{Assets, LoadCache, Loaded}
      import zio.ZIO
      var clock    = 0.0
      var failures = List.empty[String]
      var calls    = 0
      val cache    = LoadCache[String, Int](5000, (k, _) => failures = k :: failures, () => clock)
      def flaky(n: Int): Future[Int] =
        calls += 1
        if calls <= n then Future.failed(Exception("断网")) else Future.successful(42)
      for
        first   <- ZIO.succeed(cache.get("a")(flaky(1)))
        again   <- ZIO.succeed(cache.get("a")(flaky(1))) // 还在下：不另起一份
        _       <- ZIO.fromFuture(_ => cache.settled("a")(flaky(1)))
        failed  <- ZIO.succeed(cache.get("a")(flaky(1))) // 刚失败：等着，不马上重下
        before  = calls
        _       <- ZIO.succeed { clock = 5000 }
        retried <- ZIO.succeed(cache.get("a")(flaky(1)))
        _       <- ZIO.fromFuture(_ => cache.settled("a")(flaky(1)))
        ready   <- ZIO.succeed(cache.get("a")(flaky(1)))
        _       <- ZIO.fromFuture(_ => cache.settled("m")(Future.failed(Assets.Missing("m"))))
        _       <- ZIO.succeed { clock = 1e9 }
        absent  <- ZIO.succeed(cache.get("m")(Future.failed(Exception("不该再下"))))
      yield assertTrue(
        first == Loaded.Pending, again == Loaded.Pending, failed == Loaded.Pending, before == 1,
        retried == Loaded.Pending, calls == 2, ready == Loaded.Ready(42),
        absent == Loaded.Absent, failures == List("a")
      )
    },
    test("全景地图：图片等比缩放居中、格子和屏幕互换、出口格合并成门、名字重叠的不写") {
      import mir.client.ui.{Rect, WorldMap}
      import mir.client.input.Pt
      // 600×400 的图放进 800×600：宽撑满，放大 4/3，上下居中
      val fit = WorldMap.Fit(600, 400, Rect(0, 0, 800, 600), 3)
      val c   = Cell(100, 200)
      val big = WorldMap.Fit(60, 40, Rect(0, 0, 800, 600), 3)
      val gates = WorldMap.exits(List(
        RouteDef(MapId("0"), 10, 10, MapId("A"), 0, 0), RouteDef(MapId("0"), 11, 10, MapId("A"), 0, 0),
        RouteDef(MapId("0"), 30, 10, MapId("A"), 0, 0), RouteDef(MapId("0"), 12, 10, MapId("B"), 0, 0)
      ))
      val marks = List(
        WorldMap.Mark(Pt(100, 100), "甲门", "#fff"), WorldMap.Mark(Pt(100, 102), "乙", "#fff"),
        WorldMap.Mark(Pt(101, 101), "丁", "#fff"), WorldMap.Mark(Pt(395, 100), "丙", "#fff")
      )
      val placed = WorldMap.placeLabels(marks, Rect(0, 0, 400, 300), _.length * 12.0, 14, 6)
      assertTrue(
        fit.scale == 800.0 / 600, fit.y == (600 - 400 * fit.scale) / 2,
        fit.toCell(fit.toScreen(c)).contains(c), fit.toCell(Pt(1, 1)).isEmpty,
        big.scale == 3.0,
        gates == List(WorldMap.Exit(Cell(10, 10), MapId("A")), WorldMap.Exit(Cell(30, 10), MapId("A")), WorldMap.Exit(Cell(12, 10), MapId("B"))),
        placed.map(_._1.text) == List("甲门", "乙", "丙"), placed(1)._2.x == 100 - 6 - 12, placed(2)._2.x == 395 - 6 - 12
      )
    },
    test("全景地图的「传送」开关（#1975）：戴着传送戒指才有；禁传的图是「不能传送」，冷却中写剩几秒（向上取整）") {
      import mir.client.ui.WorldMap.Teleport
      def ring(dura: Int) = ItemInstance(ItemUid(1), ItemName("传送戒指"), dura, 5000)
      val open   = catalog.map(MapId("D003"))
      val barred = catalog.map(MapId("D5061"))
      def of(worn: List[ItemInstance], m: Option[MapDef], ready: Option[Long]) =
        Teleport.of(worn, catalog.item, m, ready.map(Millis(_)), Millis(10_000))
      assertTrue(
        of(Nil, open, None).isEmpty, of(List(ring(0)), open, None).isEmpty,
        of(List(ring(5000)), open, None).contains(Teleport.Ready),
        of(List(ring(5000)), open, Some(9_000)).contains(Teleport.Ready),
        of(List(ring(5000)), open, Some(12_001)).contains(Teleport.Cooling(3)),
        of(List(ring(5000)), barred, None).contains(Teleport.Barred)
      )
    },
    test("高级物品提醒：换下身上同部位那件后主属性净提升就算，不看等级/属性要求（#1215），性别不符不算，戒指和较弱那只比、空位算 0（#1200）") {
      import mir.rules.{Stats, Upgrade}
      import mir.client.ui.{Describe, Line, Tint}
      def item(n: String)                      = catalog.item(ItemName(n)).get
      var uid                                  = 0L
      def inst(n: String, dura: Int = 9000, bonus: Option[ItemBonus] = None) =
        uid += 1
        ItemInstance(ItemUid(uid), ItemName(n), dura, 9000, 1, bonus)
      val stats = Stats(100, 100, Span.zero, Span.zero, Span(0, 30), Span(0, 30), Span(0, 30), 5, 5, 1000, 0, 0, 0, 0, 0, 0)
      def who(job: Job, worn: (EquipSlot, ItemInstance)*) = Upgrade.Wearer(job, Sex.Male, worn.toMap)
      def gain(w: Upgrade.Wearer, n: String, bonus: Option[ItemBonus] = None) = Upgrade.gain(w, item(n), bonus, catalog.item)
      val warrior = who(Job.Warrior, EquipSlot.Weapon -> inst("木剑"))
      // 道士：左戒指天尊（道术 2-7）、右戒指玻璃（0-1）；左手镯戴护身符、右手镯道士手镯（0-1）
      val taoist = who(Job.Taoist,
        EquipSlot.RingL -> inst("天尊戒指"), EquipSlot.RingR -> inst("玻璃戒指"),
        EquipSlot.BraceletL -> inst("护身符"), EquipSlot.BraceletR -> inst("道士手镯"))
      val bothStrong = who(Job.Taoist, EquipSlot.RingL -> inst("天尊戒指"), EquipSlot.RingR -> inst("天尊戒指"))
      val me   = SelfStats(30, Exp(0), Exp(1), Hp(1), Mp(1), Gold(0), stats)
      val up   = gain(warrior, "青铜剑")
      val desc = Describe.itemLines(catalog, item("青铜剑"), Some(inst("青铜剑")), Job.Warrior, me, Some(item("木剑") -> None), up)
      val taoUp   = gain(who(Job.Taoist, EquipSlot.Weapon -> inst("降魔")), "无极棍")
      val weakTao = me.copy(level = 26, stats = stats.copy(sc = Span(0, 16)))
      val taoDesc = Describe.itemLines(catalog, item("无极棍"), Some(inst("无极棍")), Job.Taoist, weakTao, Some(item("降魔") -> None), taoUp)
      assertTrue(
        // 战士比攻击：青铜剑 3-7 比木剑 2-5，下限+上限多 3
        up.contains(Upgrade.Gain("攻击", Some(ItemName("木剑")), 3)),
        gain(warrior, "匕首").map(_.amount).contains(2),
        // 道士不看攻击
        gain(who(Job.Taoist, EquipSlot.Weapon -> inst("木剑")), "青铜剑").isEmpty,
        // 穿不上（无极棍要道术 25）也提示：道术 3-5 比降魔 1-2 多 5（#1215）
        taoUp.contains(Upgrade.Gain("道术", Some(ItemName("降魔")), 5)),
        taoDesc(1) == Line("比身上的降魔道术高 5　下限+上限合计", Tint.Upgrade),
        taoDesc.contains(Line("需要道术上限 25（你现在 16）", Tint.Bad)),
        // 性别不符的衣服永远穿不上，不提示
        gain(who(Job.Taoist), "幽灵战衣(男)").map(_.amount).contains(5),
        gain(who(Job.Taoist), "幽灵战衣(女)").isEmpty,
        // 同名但极品多攻击上限 2：算提升
        gain(who(Job.Warrior, EquipSlot.Weapon -> inst("青铜剑")), "青铜剑", Some(ItemBonus(dc = 2))).map(_.amount).contains(2),
        gain(who(Job.Warrior, EquipSlot.Weapon -> inst("青铜剑")), "青铜剑").isEmpty,
        // 身上那件持久 0 不加属性，按 0 算
        gain(who(Job.Warrior, EquipSlot.Weapon -> inst("铁剑", dura = 0)), "木剑").map(_.amount).contains(7),
        // 空位：有主属性就算
        gain(who(Job.Taoist), "珍珠戒指").contains(Upgrade.Gain("道术", None, 2)),
        gain(who(Job.Taoist), "古铜戒指").isEmpty,
        // 双戒指和较弱那只（玻璃 0-1）比；两只都比它强就不算
        gain(taoist, "珍珠戒指").contains(Upgrade.Gain("道术", Some(ItemName("玻璃戒指")), 1)),
        gain(bothStrong, "珍珠戒指").isEmpty,
        // 护身符占着的手镯位不算，和道士手镯比：三眼手镯 1-3 比 0-1 多 3
        gain(taoist, "三眼手镯").contains(Upgrade.Gain("道术", Some(ItemName("道士手镯")), 3)),
        // 说明：标题换提升色，第二行写比身上的高多少
        desc.head == Line("青铜剑", Tint.Upgrade),
        desc(1) == Line("比身上的木剑攻击高 3　下限+上限合计", Tint.Upgrade)
      )
    },
    test("拖物品：脱下武器放进包裹、双击穿回、扔掉快捷栏的药，都以服务端的结果为准") {
      import mir.client.ui.{Hand, HandStep}
      val r = Rig()
      r.join(Cell(10, 10))
      def view = r.client.view
      def apply(step: HandStep): Option[Hand] =
        step.cmds.foreach(r.client.send)
        r.run(100)
        step.hand
      // 关掉自动捡物，扔下的药才留在地上
      r.client.send(GameCmd.UpdateSettings(CharSettings(autoPickup = false)))
      val sword = view.worn.get(EquipSlot.Weapon)
      // 拿起武器（只是界面状态，还穿着），放到包裹第 3 格
      val held   = apply(Hand.click(None, ItemPlace.Worn(EquipSlot.Weapon), sword, double = false))
      val stillOn = view.worn.contains(EquipSlot.Weapon)
      val placed = apply(Hand.click(held, ItemPlace.Bag(3), None, double = false))
      val inBag  = view.bag(3).map(_.uid) == sword.map(_.uid) && !view.worn.contains(EquipSlot.Weapon)
      // 包裹里双击：第一下拿起、第二下使用（穿上）
      val again = apply(Hand.click(None, ItemPlace.Bag(3), view.bag(3), double = false))
      apply(Hand.click(again, ItemPlace.Bag(3), view.bag(3), double = true))
      val wornBack = view.worn.get(EquipSlot.Weapon).map(_.uid) == sword.map(_.uid)
      // 穿着的不能直接扔；快捷栏的药扔到脚下
      val wornDrop = Hand.dropOnGround(Hand(ItemPlace.Worn(EquipSlot.Weapon), sword.get))
      val potion   = view.belt(0).get
      apply(Hand.dropOnGround(Hand(ItemPlace.Belt(0), potion)))
      assertTrue(
        held.exists(_.item.uid == sword.get.uid), stillOn, placed.isEmpty, inBag, wornBack,
        wornDrop.cmds.isEmpty && wornDrop.note.isDefined,
        view.belt(0).isEmpty, view.ground.values.exists(_.thing == GroundThing.Item(potion.name)),
        // 手上的东西被服务端挪走了就不再有效
        !Hand.valid(view, Hand(ItemPlace.Belt(0), potion))
      )
    },
    test("批量卖出（#1300）：点包裹里的物品直接整叠卖、金币到账，不值钱的、交易栏里的、包裹外的不卖") {
      import mir.client.ui.{BulkSell, Hand, HandStep}
      val r = Rig()
      r.join(Cell(10, 10))
      def view = r.client.view
      def gold = view.stats.get.gold.value
      val sword = view.worn.get(EquipSlot.Weapon).get
      // 先把武器脱进包裹第 3 格
      r.client.send(GameCmd.MoveItem(sword.uid, ItemPlace.Bag(3)))
      r.run(100)
      val before = gold
      val price  = mir.rules.Pricing.sell(catalog.item(sword.name).get)
      def click(place: ItemPlace, offered: Boolean = false, worthless: Boolean = false): HandStep =
        BulkSell.click(place, Hand.at(view, place), _ => !worthless, _ => offered)
      val inDeal  = click(ItemPlace.Bag(3), offered = true)
      val cheap   = click(ItemPlace.Bag(3), worthless = true)
      val belt    = click(ItemPlace.Belt(0))
      val empty   = click(ItemPlace.Bag(20))
      val sell    = click(ItemPlace.Bag(3))
      sell.cmds.foreach(r.client.send)
      r.run(100)
      assertTrue(
        inDeal.cmds.isEmpty && inDeal.note.isDefined, cheap.cmds.isEmpty && cheap.note.isDefined,
        belt.cmds.isEmpty && belt.note.isDefined, empty.cmds.isEmpty && empty.note.isEmpty,
        sell.cmds == List(GameCmd.QuickSell(sword.uid)), sell.hand.isEmpty,
        view.bag(3).isEmpty, price > 0, gold == before + price
      )
    },
    test("物品出声照原版 ItemClickSound：拿起、放到装备位按物品种类出声，放回包裹不出声") {
      import mir.client.ui.Hand
      val r = Rig()
      r.join(Cell(10, 10))
      val sword  = r.client.view.worn.get(EquipSlot.Weapon).get
      val pickUp = Hand.click(None, ItemPlace.Worn(EquipSlot.Weapon), Some(sword), double = false)
      val held   = pickUp.hand.get
      val toBag  = Hand.click(Some(held), ItemPlace.Bag(3), None, double = false)
      val toWorn = Hand.click(Some(held.copy(from = ItemPlace.Bag(3))), ItemPlace.Worn(EquipSlot.Weapon), None, double = false)
      def sound(name: String) = mir.rules.ItemSounds.click(catalog.item(ItemName(name)).get)
      assertTrue(
        pickUp.clink.contains(sword), toBag.clink.isEmpty, toWorn.clink.contains(sword),
        sound("木剑") == 111, sound("金创药(小量)") == 108, sound("铁手镯") == 117, sound("金项链") == 115,
        sound("青铜头盔") == 116, sound("古铜戒指") == 113, sound("布衣(男)") == 112, sound("鹤嘴锄") == 111, sound("回城卷") == 118, sound("铁矿") == 118
      )
    },
    test("物品、属性、技能说明：装备写清加成和穿戴要求，换下旧装备的差值，药写回多少") {
      import mir.client.ui.{Describe, Tint}
      val r = Rig()
      r.join(Cell(10, 10))
      val me     = r.client.view.stats.get
      val wood   = catalog.item(ItemName("木剑")).get
      val bronze = catalog.item(ItemName("青铜剑")).get
      val lines  = Describe.itemLines(catalog, bronze, None, Job.Warrior, me, Some(wood -> None))
      val potion = Describe.itemLines(catalog, catalog.item(ItemName("金创药(小量)")).get, None, Job.Warrior, me, None)
      val stats  = Describe.statLines("甲", Job.Warrior, me, 15, 8)
      val fire   = catalog.skill(SkillId(1)).get
      val jp     = mir.model.ItemInstance(ItemUid(5L), bronze.name, 9000, 9000, 1, Some(mir.model.ItemBonus(dc = 2, strength = 2)))
      val jpDesc = Describe.itemLines(catalog, bronze, Some(jp), Job.Warrior, me, None)
      assertTrue(
        lines.head.text == "青铜剑",
        // 极品：标题换色、总值已含附加、单列多了什么（#1191）
        jpDesc.head == mir.client.ui.Line("青铜剑(极品+2)", Tint.Special), // #1656：名字带总点数（攻击 2；强度不算）
        jpDesc.exists(_.text.startsWith(s"攻击 +${bronze.effects.dc.lo}-${bronze.effects.dc.hi + 2}")),
        jpDesc.exists(_.text == "极品：攻击上限 +2、强度 +2（比普通的青铜剑）"),
        lines.exists(_.text.startsWith("攻击 +")),
        lines.exists(l => l.text.startsWith("换下 木剑")),
        // 新人 10 级穿不了八荒（15 级）：要求标红；青铜剑（5 级）穿得上不标红
        Describe.itemLines(catalog, catalog.item(ItemName("八荒")).get, None, Job.Warrior, me, None)
          .exists(l => l.text.startsWith("需要等级") && l.tint == Tint.Bad),
        lines.exists(l => l.text.startsWith("需要等级") && l.tint != Tint.Bad),
        // 药写清共回多少、按自己等级每拍回多少（#1728：新人 10 级每 0.5 秒 6 点）
        potion.exists(_.text == "慢慢回复 体力 20"),
        me.level != 10 || potion.exists(_.text == "你 10 级：战斗中每 0.5 秒回 体力 6（等级越高回得越快）"),
        potion.exists(_.text.startsWith(s"你 ${me.level} 级：战斗中每 ")),
        // 脱离战斗加速（#1760）
        potion.exists(_.text == "脱离战斗（5 秒没挨打、没出手）回得更快：每拍至少回体力、魔法上限的 2%"),
        // 祝福油的机会按数值表 bless-oil.tsv 现算，连着写法相同的几点并成一段（#1477）
        Describe.itemLines(catalog, catalog.item(ItemName("祝福油")).get, None, Job.Warrior, me, None).exists(
          _.text == "武器现在 0 点：必成；1、2 点：2 瓶里约中 1 次；3–8 点：依次（5、7.5、10、12.5、15、17.5）×k 瓶里约中 1 次（k = 武器攻击上下限之差 ÷ 5，最少按 1 算）"
        ),
        potion.exists(_.text.contains("不会回得更快")),
        lines.exists(_.text.startsWith("持久")) == false, // 没有实例时不写持久
        stats.exists(_.text.startsWith("体力")) && stats.exists(_.text.contains("自然回")),
        stats.head.text.contains("战士"),
        Describe.skillLines(catalog, fire, LearnedSkill(fire.id, 0, 3, Some(1)), me).exists(_.text.startsWith("耗魔法")),
        // 每个技能都有具体数值（各级对照或效果行里带数字），不是空话
        catalog.skills.forall { d =>
          val ls = Describe.skillLines(catalog, d, LearnedSkill(d.id, 1, 0, None), me)
          ls.size >= 4 && ls.drop(2).exists(_.text.exists(_.isDigit)) && !ls.exists(_.text.contains("未算出"))
        }
      )
    },
    test("技能说明排版（#1295）：一件事一行、不靠自动折行，各级每级一行、当前级绿字；折行断在标点后") {
      import mir.client.ui.{Describe, Gfx, Tint}
      import mir.rules.Stats
      // 宋体 12 像素：汉字和全角符号 12，半角 6
      def w(s: String): Double = s.map(c => if c < '\u2e80' then 6 else 12).sum.toDouble
      val stats = Stats(300, 200, Span(5, 20), Span(5, 15), Span(10, 40), Span(8, 35), Span(8, 35), 15, 15, 1000, 0, 0, 0, 0, 0, 0)
      val me    = SelfStats(35, Exp(0), Exp(1), Hp(1), Mp(1), Gold(0), stats)
      val all   = catalog.skills.map(d => d -> Describe.skillLines(catalog, d, LearnedSkill(d.id, 1, 0, None), me))
      val fire  = all.find(_._1.id == SkillId(1)).get._2
      val levelRows = fire.filter(_.text.matches("\\d 级：.*"))
      assertTrue(
        // 说明框最宽 360 像素：普通属性下每行都放得下
        all.forall((_, ls) => ls.forall(l => w(l.text) <= 360)),
        // 手机横屏（如 667×375）说明框按触屏倍数放大后约放 25 行，再多就要缩小字
        all.forall((_, ls) => ls.size <= 25),
        levelRows.map(_.text.take(1)) == List("0", "1", "2", "3"),
        levelRows.filter(_.tint == Tint.Good).map(_.text.take(1)) == List("1"),
        levelRows(1).text.startsWith("1 级：耗魔法 "),
        // 折行：断在后半行的标点后，续行缩进；没有合适标点就按字硬断；空行保留
        Gfx.breakText("一二三四，五六七八", 60, w) == List("一二三四，", "　五六七八"),
        Gfx.breakText("一，二三四五六七", 60, w) == List("一，二三四", "　五六七"),
        Gfx.breakText("威力 18-55", 360, w) == List("威力 18-55"),
        Gfx.breakText("", 60, w) == List("")
      )
    },
    test("设置（#1838）：职业页只给自己职业显示；自动随机、先捡东西跟着自动打怪（先捡还跟着自动捡），治疗宝宝跟着自动治愈") {
      import mir.client.ui.{SettingRow, SettingTab}
      val s0 = CharSettings()
      def row(prefix: String) = SettingRow.all.collectFirst { case r: SettingRow.GameToggle if r.label.startsWith(prefix) => r }.get
      def shown(prefix: String, s: CharSettings) = row(prefix).shown(s, touch = false)
      val on = s0.copy(autoHunt = true, autoPickup = true, autoHeal = true)
      assertTrue(
        SettingRow.tabs.map(_._1).filter(_.visibleTo(Job.Wizard)) == List(SettingTab.General, SettingTab.AutoPlay, SettingTab.Display, SettingTab.Wizard),
        shown("自动随机", on), !shown("自动随机", on.copy(autoHunt = false)),
        shown("自动打怪时先捡东西", on), !shown("自动打怪时先捡东西", on.copy(autoPickup = false)), !shown("自动打怪时先捡东西", on.copy(autoHunt = false)),
        shown("治疗宝宝", on), !shown("治疗宝宝", on.copy(autoHeal = false)),
        shown("自动打怪（", s0)
      )
    },
    test("设置（#1839）：开关说明一行放得下（窗宽 608、从 52 起画，12px 字约 46 字）；挂机招式只给法师道士、放挂机页底部、不压关闭按钮") {
      import mir.client.ui.SettingRow
      val toggles = SettingRow.all.collect {
        case SettingRow.GameToggle(l, _, _, _)  => l
        case SettingRow.LocalToggle(l, _, _, _) => l
      }
      /** 粗算占几个中文字宽：半角字符算半个 */
      def wide(s: String): Double = s.map(c => if c < 128 then 0.5 else 1.0).sum
      val long = toggles.filter(wide(_) > 46)
      val wiz  = SettingRow.autoPlayOrder(Job.Wizard)
      assertTrue(
        long.isEmpty, wiz.exists(o => o.contains("流星火雨") && wide(o) <= 40), SettingRow.autoPlayOrder(Job.Taoist).isDefined,
        SettingRow.autoPlayOrder(Job.Warrior).isEmpty
      )
    },
    test("设置：百分比每次 5，卡在 0–95；每一行改的是自己那一项") {
      import mir.client.render.ViewOptions
      import mir.client.ui.SettingRow
      val s0 = CharSettings()
      val o0 = ViewOptions()
      /** 切换一个小勾选只动它自己那一项，再切回来复原 */
      def get1(b: mir.client.ui.SettingCheck, s: CharSettings): Boolean =
        val t = b.set(s, !b.get(s))
        t != s && b.get(t) != b.get(s) && b.set(t, b.get(s)) == s
      val flipped = SettingRow.all.map {
        case SettingRow.GameToggle(_, get, set, _) => set(s0, !get(s0)) != s0 && get(set(s0, !get(s0))) != get(s0)
        case SettingRow.GamePercent(_, get, set) => get(set(s0, 55)) == 55
        // 「捡：」那行没有金币、药品（#1762）
        case SettingRow.GameChecks(_, boxes)     =>
          boxes.forall(b => get1(b, s0)) && !boxes.exists(b => b.label == PickupKind.Gold.label || b.label == PickupKind.Potion.label)
        // 只管鼠标的行（原版鼠标操作 #1353）触屏上不显示
        case row @ SettingRow.LocalToggle(_, get, set, desktopOnly) =>
          get(set(o0, !get(o0))) != get(o0) && row.shown(s0, touch = false) && row.shown(s0, touch = true) != desktopOnly
        // 档位滑条（#1301，#1485 起每个职业一行）：开着自动捡、勾了装备才显示，关了总开关或去掉装备就藏起来
        case row @ SettingRow.GameTier(_, _) =>
          row.shown(s0, touch = false) && !row.shown(s0.copy(autoPickup = false), touch = false) &&
            !row.shown(s0.copy(pickupKinds = Set(PickupKind.Book)), touch = false)
        // 小极品拖动条（#1662）：1–10 点加「不捡」，默认那挡在里面，常显
        case row @ SettingRow.GameSpecial(_) =>
          SettingRow.specialStops == (1 to 10).toList.map(SpecialFloor.AtLeast(_)) :+ SpecialFloor.Off &&
            SettingRow.specialStops.contains(s0.smallSpecialAt) && row.shown(s0.copy(autoPickup = false), touch = true)
      }
      assertTrue(
        flipped.forall(identity),
        SettingRow.stepPercent(0, up = false) == 0,
        SettingRow.stepPercent(95, up = true) == 95,
        SettingRow.stepPercent(40, up = true) == 45
      )
    },
    test("页面和服务端版本（#1242、#1289）：同一版照常；只有提交不同能接着玩；通讯格式或数据不同马上刷新；为这一版刷新过还对不上就不再刷，不兼容的停住（#1486）") {
      val mine = Release("aaa", "w1", "d1")
      def server(commit: String, wire: String = "w1", data: String = "d1") = Release(commit, wire, data)
      assertTrue(
        Freshness.judge(mine, server("aaa"), None) == Freshness.Current,
        Freshness.judge(mine, server("aaa"), Some("aaa")) == Freshness.Current,
        Freshness.judge(mine, server("bbb"), None) == Freshness.Stale,
        Freshness.judge(mine, server("bbb", wire = "w2"), None) == Freshness.Reload,
        Freshness.judge(mine, server("bbb", data = "d2"), None) == Freshness.Reload,
        Freshness.judge(mine, server("bbb", wire = "w2"), Some("ccc")) == Freshness.Reload,
        Freshness.judge(mine, server("bbb", wire = "w2"), Some("bbb")) == Freshness.Stranded,
        Freshness.judge(mine, server("bbb", data = "d2"), Some("bbb")) == Freshness.Stranded,
        Freshness.judge(mine, server("bbb"), Some("bbb")) == Freshness.Stuck
      )
    },
    test("启动时游戏数据解不开（#1517、#1553）：服务端是另一版、没为它刷过就刷新成它，刷过还是旧页面就请玩家手动重新加载；同一版、问不到算真出错；version.json 里的 build 只认非空字符串") {
      import mir.client.assets.Assets
      assertTrue(
        Freshness.afterBadData("aaa", Some("bbb"), None) == BadData.Refresh("bbb"),
        Freshness.afterBadData("aaa", Some("bbb"), Some("ccc")) == BadData.Refresh("bbb"),
        Freshness.afterBadData("aaa", Some("bbb"), Some("bbb")) == BadData.StillStale("bbb"),
        Freshness.afterBadData("aaa", Some("aaa"), None) == BadData.Broken,
        Freshness.afterBadData("aaa", Some("aaa"), Some("aaa")) == BadData.Broken,
        Freshness.afterBadData("aaa", None, None) == BadData.Broken,
        Freshness.afterBadData("aaa", None, Some("bbb")) == BadData.Broken,
        Assets.buildOf(js.JSON.parse("""{"build":"e6e7b26","dirs":{"data":"d1"}}""")) == Some("e6e7b26"),
        Assets.buildOf(js.JSON.parse("""{"v":1795848493}""")).isEmpty,
        Assets.buildOf(js.JSON.parse("""{"build":""}""")).isEmpty,
        Assets.buildOf(js.JSON.parse("""{"build":7}""")).isEmpty
      )
    },
    test("连上后先比版本再进游戏（#1289）：要马上刷新就不进游戏也不进选人，免得把停服时留着的宝宝领了又丢；刷不成新版又不兼容的也不进、并断开（#1486）；同一版照常") {
      var logins = 0
      var closed = 0
      def run(verdict: Freshness, resume: Option[CharId]): (Int, Boolean) =
        logins = 0
        closed = 0
        val c = GameClient(catalog, ClientEnv(() => 0.0, _ => Future.never, (_, _, _) => (), _ => verdict))
        c.connect(new mir.client.net.Transport:
          def send(cmd: ClientCmd): Unit = ()
          def close(): Unit = closed += 1
        )
        c.ui = new UiEvents:
          export UiEvents.Ignore.{loggedIn as _, *}
          def loggedIn(account: String): Unit = logins += 1
        resume.foreach(c.resume)
        c.receive(LinkEvent.Up)
        val early = c.recent.exists(_.isInstanceOf[SessionCmd.EnterGame])
        c.receive(LinkEvent.Received(ServerMsg.LoggedIn("me", "x", "w", "d")))
        (logins, !early && c.recent.contains(SessionCmd.EnterGame(CharId(7))))
      val playing = Some(CharId(7))
      assertTrue(
        run(Freshness.Current, None) == (1, false), run(Freshness.Reload, None) == (0, false), run(Freshness.Stuck, None) == (1, false),
        run(Freshness.Current, playing) == (0, true), run(Freshness.Reload, playing) == (0, false),
        run(Freshness.Stale, playing) == (0, true), run(Freshness.Stuck, playing) == (0, true),
        closed == 0,
        run(Freshness.Stranded, None) == (0, false), closed == 1,
        run(Freshness.Stranded, playing) == (0, false), closed == 1
      )
    },
    test("加载耗时每页各报一次（#1327）：连上时报登录、读数据，第一次进图可玩时报选人停留、进图、整页；断线重连、换图不再报（#1345 人输入和下载分开）") {
      var now = 1000.0
      val form = LoginForm(shownAt = 300.0, submittedAt = 600.0, register = true)
      val c = GameClient(catalog, ClientEnv(() => now, _ => Future.never, (_, _, _) => (), load = Some(LoadTimer(Device.Phone, Some(form), 800.0, 1000.0))))
      c.map = Some(map0)
      def got(m: ServerMsg) = c.receive(LinkEvent.Received(m))
      def loaded = c.recent.collect { case SessionCmd.Loaded(d, s) => (d, s) }
      got(ServerMsg.LoggedIn("me", "x", "w", "d"))
      now = 2000.0
      got(ServerMsg.CharList(Nil))
      now = 5000.0
      got(ServerMsg.CharList(Nil)) // 建完角色再列一次，不重算停留
      now = 9000.0
      c.enterGame(CharId(7))
      now = 12500.0
      got(ServerMsg.EnterMap(ActorId(1), MapId("0"), Cell(10, 10), Dir.Down, Millis(0)))
      got(ServerMsg.LoggedIn("me", "x", "w", "d"))
      got(ServerMsg.EnterMap(ActorId(1), MapId("0"), Cell(10, 10), Dir.Down, Millis(0)))
      assertTrue(
        loaded == Vector(
          Device.Phone -> LoadStage.Connected(LoginPath.Typed(300L, 300L, 200L, register = true), 200L),
          Device.Phone -> LoadStage.Playable(Some(7000L), 3500L, 12500L)
        ),
        c.recent.indexWhere(_.isInstanceOf[SessionCmd.Loaded]) < c.recent.indexWhere(_.isInstanceOf[SessionCmd.EnterGame])
      )
    },
    test("带 cookie 回来、刷新后直接接着玩：报「带 cookie」和「没经过选人」（#1345）") {
      var now = 500.0
      val c = GameClient(catalog, ClientEnv(() => now, _ => Future.never, (_, _, _) => (), load = Some(LoadTimer(Device.Desktop, None, 150.0, 500.0))))
      c.map = Some(map0)
      c.resume(CharId(7))
      def got(m: ServerMsg) = c.receive(LinkEvent.Received(m))
      got(ServerMsg.LoggedIn("me", "x", "w", "d"))
      now = 1500.0
      got(ServerMsg.EnterMap(ActorId(1), MapId("0"), Cell(10, 10), Dir.Down, Millis(0)))
      assertTrue(
        c.recent.collect { case SessionCmd.Loaded(_, s) => s } == Vector(
          LoadStage.Connected(LoginPath.Remembered(150L), 350L),
          LoadStage.Playable(None, 1000L, 1500L)
        )
      )
    },
    test("网络统计（#1401）：每分钟报往返分布、没回应、前台卡住、后台时长、前台帧率和每帧耗时（#1905，连上后第一份带画面环境）；断线重连上后补报断前多久没消息、其间在不在后台") {
      var now = 1000.0
      val screen = DisplayInfo(1704, 786, 2.0, "Apple GPU")
      val w = NetWatch(Device.Phone, now, visible = true, () => Some(screen))
      val c = GameClient(catalog, ClientEnv(() => now, _ => Future.never, (_, _, _) => (), net = Some(w)))
      def got(m: ServerMsg) = c.receive(LinkEvent.Received(m))
      def nets = c.recent.collect { case SessionCmd.Net(_, r) => r }
      c.receive(LinkEvent.Up) // 连上就对一次时：1000 发出
      now = 1080.0
      got(ServerMsg.Pong(1000L, Millis(0)))
      for (at, back) <- List(6000.0 -> 6200.0, 11000.0 -> 11050.0, 16000.0 -> 17000.0) do
        now = at; c.ping()
        now = back; got(ServerMsg.Pong(at.toLong, Millis(0)))
      now = 21000.0; c.ping() // 这次一直没回应
      // 画面：前台 2.5 秒没出帧算卡一次（也算掉帧）；切到后台再回来，跨后台的间隔不算卡、后台里的帧不计
      w.frame(30000.0, 1.0); w.frame(30016.0, 2.0); w.frame(32516.0, 3.0); w.frame(32532.0, 4.0)
      w.visibility(false, 40000.0)
      w.frame(45000.0, 99.0)
      w.visibility(true, 50000.0)
      w.frame(50010.0, 5.0); w.frame(50026.0, 30.0)
      now = 61000.0
      w.minute(now).foreach(c.send)
      val minute = nets.last
      // 紧接着再报：没画帧、画面环境只在连上后第一份带
      now = 61500.0
      w.minute(now).foreach(c.send)
      val quiet = nets.last
      // 第二分钟：没对时、没卡；断线前 34 秒最后收到消息，期间切后台 20 秒，发现断开时在后台；断开 3 秒后连上
      now = 70000.0; got(ServerMsg.MoveOk)
      w.visibility(false, 84000.0)
      now = 104000.0; c.receive(LinkEvent.Down("连接断开，正在重连", 1006))
      w.minute(now).foreach(c.send) // 断着不报
      val whileDown = nets.size
      w.visibility(true, 106000.0)
      now = 107000.0; c.receive(LinkEvent.Up)
      val rejoined = nets.last
      // 前台整个冻住：断前 43 秒没消息，最后一帧在 40 秒前，断开时还没出下一帧也算卡住
      w.frame(110000.0)
      now = 150000.0; c.receive(LinkEvent.Down("连接断开，正在重连", 1006))
      now = 151000.0; c.receive(LinkEvent.Up)
      val frozen = nets.last
      val pingedLast = c.recent.last.isInstanceOf[SessionCmd.Ping] // 连上先补报，再对时
      now = 152000.0
      w.minute(now).foreach(c.send)
      val again = nets.last
      // 6 帧、前台 50 秒；间隔 16、16、16、2500（掉帧 1 次，快的一成是 16 毫秒 ≈ 63 Hz）
      val drawn = FrameStats(6, 0.1, 3.0, 30.0, 30.0, 1, 63)
      assertTrue(
        minute == NetReport.Minute(60_000L, Some(RttStats(4, 80L, 1000L, 1000L)), 1, 1, 2_500L, 10_000L, Some(drawn), Some(screen)),
        quiet == NetReport.Minute(500L, None, 0, 0, 0L, 0L, None, None),
        again.asInstanceOf[NetReport.Minute].display == Some(screen),
        RttStats.of(1L to 10L) == Some(RttStats(10, 5L, 9L, 10L)),
        RttStats.of(Nil).isEmpty,
        whileDown == 2,
        rejoined == NetReport.Rejoined(34_000L, 20_000L, 0L, hiddenAtDrop = true, 3_000L, 1006),
        frozen == NetReport.Rejoined(43_000L, 0L, 40_000L, hiddenAtDrop = false, 1_000L, 1006),
        c.recent.indexWhere(_.isInstanceOf[SessionCmd.Net]) > 0,
        pingedLast
      )
    },
    test("地上出现达到档位的装备在聊天栏提示一次（#1301）：按装备所属职业那一行（#1485），「全部」入档的都提示、「不捡」不提示，进图后重新算") {
      var notes = Vector.empty[String]
      val c = GameClient(catalog, ClientEnv(() => 0.0, _ => Future.never, (_, _, _) => ()))
      c.map = Some(map0)
      c.ui = new UiEvents:
        export UiEvents.Ignore.{notice as _, *}
        def notice(text: String, tone: Tone): Unit = notes :+= text
      def got(m: ServerMsg) = c.receive(LinkEvent.Received(m))
      def drop(id: Int, n: String) = got(ServerMsg.GroundAppear(GroundView(GroundId(id), Cell(12, 34), GroundThing.Item(ItemName(n)))))
      def enter() =
        got(ServerMsg.EnterMap(ActorId(1), MapId("0"), Cell(10, 10), Dir.Down, Millis(0)))
        got(ServerMsg.Appear(ActorView(ActorId(1), Look.Human("我", Job.Taoist, Sex.Male, 0, None, None), Cell(10, 10), Dir.Down,
          Hp(1), Hp(1), ActionView(ActKind.Stand, Millis(0), 0), false)))
      // 道士看战士的装备（炼狱沃玛、裁决之杖祖玛都归战士）走战士那一行
      enter()
      got(ServerMsg.Settings(CharSettings(pickupTiers = PickupTiers(warrior = PickupFloor.All, taoist = PickupFloor.Ultimate))))
      drop(1, "铁剑"); drop(2, "炼狱"); drop(2, "炼狱")
      got(ServerMsg.Settings(CharSettings(pickupTiers = PickupTiers(warrior = PickupFloor.Zuma, taoist = PickupFloor.All))))
      drop(3, "炼狱"); drop(4, "裁决之杖")
      enter()
      drop(4, "裁决之杖")
      got(ServerMsg.Settings(CharSettings(pickupTiers = PickupTiers(warrior = PickupFloor.Off, taoist = PickupFloor.All))))
      drop(5, "屠龙")
      // 小极品（#1628）：总点数 ≥ 2 不管档位都提示（#1656 起准确 1 点算 2、名字带「(极品+N)」），入档的合成一句；1 点、拖到不捡不提示
      def special(id: Int, n: String, b: ItemBonus) =
        got(ServerMsg.GroundAppear(GroundView(GroundId(id), Cell(12, 34), GroundThing.Item(ItemName(n), Some(b)))))
      special(6, "铁剑", ItemBonus(dc = 1, hit = 1))
      special(7, "铁剑", ItemBonus(dc = 1))
      got(ServerMsg.Settings(CharSettings(pickupTiers = PickupTiers(warrior = PickupFloor.All, taoist = PickupFloor.All))))
      special(8, "炼狱", ItemBonus(dc = 3))
      got(ServerMsg.Settings(CharSettings(smallSpecialAt = SpecialFloor.Off)))
      special(9, "铁剑", ItemBonus(dc = 2))
      // 拖动条拖到 4（#1662）：3 点的不提示，4 点的提示
      got(ServerMsg.Settings(CharSettings(smallSpecialAt = SpecialFloor.AtLeast(4))))
      special(10, "铁剑", ItemBonus(dc = 3))
      special(11, "铁剑", ItemBonus(dc = 4))
      // 自动捡「特殊」名单（#1715）：勾着就提示（默认勾着），取消就不提示；麻痹戒指本身在星王档，档位「不捡」也照提示
      got(ServerMsg.Settings(CharSettings(pickupTiers = PickupTiers.uniform(PickupFloor.Off))))
      drop(12, "沃玛号角"); drop(13, "麻痹戒指")
      got(ServerMsg.Settings(CharSettings(pickupSpecial = false, pickupTiers = PickupTiers.uniform(PickupFloor.Off))))
      drop(14, "祖玛头像")
      assertTrue(notes == Vector("[掉落] 炼狱（沃玛）在 (12,34)", "[掉落] 裁决之杖（祖玛）在 (12,34)", "[掉落] 裁决之杖（祖玛）在 (12,34)",
        "[极品] 铁剑(极品+3) 在 (12,34)", "[极品] 炼狱(极品+3)（沃玛）在 (12,34)", "[极品] 铁剑(极品+4) 在 (12,34)",
        "[掉落] 沃玛号角 在 (12,34)", "[掉落] 麻痹戒指 在 (12,34)"))
    },
    test("服务端换的数值表页面解不开（页面旧了）：接着用手上的表，提示刷新；和手上一样的不提示（#1584）") {
      var notes = Vector.empty[(String, Tone)]
      val c = GameClient(catalog, ClientEnv(() => 0.0, _ => Future.never, (_, _, _) => ()))
      c.ui = new UiEvents:
        export UiEvents.Ignore.{notice as _, *}
        def notice(text: String, tone: Tone): Unit = notes :+= (text -> tone)
      def got(m: ServerMsg) = c.receive(LinkEvent.Received(m))
      val rates = mir.tuning.GlobalRates.File
      val before = mir.tuning.Tuning.withTables(mir.tuning.Tables.builtin) {
        // 旧页面不认识的新键：整份解不开
        got(ServerMsg.Tables(mir.tuning.TablePatch.OverBuiltin(Map(rates -> (mir.tuning.Builtin.files(rates) + "newKey\t1\t\t\n")))))
        val kept = mir.tuning.Tuning.current eq mir.tuning.Tables.builtin
        val warned = notes
        notes = Vector.empty
        // 和手上一样的（服务端用的就是内置表）：不换、不提示（换成别的表会改到全局，这里不试）
        got(ServerMsg.Tables(mir.tuning.TablePatch.OverBuiltin(Map.empty)))
        (kept, warned, notes)
      }
      val (kept, warned, quiet) = before
      assertTrue(kept, warned.size == 1, warned.head._1.contains("请刷新页面"), warned.head._2 == Tone.Bad, quiet.isEmpty)
    },
    test("boss 进入视野在聊天栏红字提示一次（#1323）：写方向和坐标，宝宝、普通怪、死的不提示，进图后重新算，地图没下完不提示") {
      var notes = Vector.empty[(String, Tone)]
      val c = GameClient(catalog, ClientEnv(() => 0.0, _ => Future.never, (_, _, _) => ()))
      c.map = Some(map0)
      c.ui = new UiEvents:
        export UiEvents.Ignore.{notice as _, *}
        def notice(text: String, tone: Tone): Unit = notes :+= (text -> tone)
      def got(m: ServerMsg) = c.receive(LinkEvent.Received(m))
      def actor(id: Int, look: Look, at: Cell, dead: Boolean = false) =
        got(ServerMsg.Appear(ActorView(ActorId(id), look, at, Dir.Down, Hp(1), Hp(1), ActionView(ActKind.Stand, Millis(0), 0), dead)))
      def mon(n: String, pet: Option[PetView] = None) = Look.Monster(MonsterName(n), Cover.Open, pet, MonsterStats(1, Span(0, 0), Span(0, 0), Span(0, 0), Exp.zero))
      val pv = PetView(ActorId(1), "我")
      def enter() = got(ServerMsg.EnterMap(ActorId(1), MapId("0"), Cell(10, 10), Dir.Down, Millis(0)))
      enter()
      actor(1, Look.Human("我", Job.Warrior, Sex.Male, 0, None, None), Cell(10, 10))
      actor(2, mon("沃玛教主"), Cell(20, 0)); actor(2, mon("沃玛教主"), Cell(20, 0))
      actor(3, mon("沃玛卫士"), Cell(11, 11)); actor(4, mon("祖玛教主", Some(pv)), Cell(11, 11)); actor(5, mon("牛魔王"), Cell(1, 1), dead = true)
      enter(); actor(2, mon("沃玛教主"), Cell(10, 30))
      // 新图还没下完（界面还在选人）时来的 boss 不提示，进入画面时再补
      got(ServerMsg.EnterMap(ActorId(1), MapId("1"), Cell(10, 10), Dir.Down, Millis(0))); actor(6, mon("祖玛教主"), Cell(10, 10))
      assertTrue(
        notes == Vector("[BOSS] 沃玛教主出现在你东北方 (20,0)" -> Tone.Bad, "[BOSS] 沃玛教主出现在你南边 (10,30)" -> Tone.Bad),
        GameClient.bearing(Cell(10, 10), Cell(30, 12)) == "东边",
        GameClient.bearing(Cell(10, 10), Cell(10, 10)) == "身边",
        GameClient.bearing(Cell(10, 10), Cell(0, 0)) == "西北方",
        mir.client.ui.MiniMark.of(mon("沃玛教主")) == mir.client.ui.MiniMark.Boss,
        mir.client.ui.MiniMark.of(mon("沃玛教主", Some(pv))) == mir.client.ui.MiniMark.Pet,
        mir.client.ui.MiniMark.of(mon("沃玛卫士")) == mir.client.ui.MiniMark.Monster
      )
    },
    test("能接着玩的旧页面（#1289）：重连回原处不刷新，下一次进图（换图、回城、复活）先告诉服务端再刷新，只刷一次") {
      var refreshed = Vector.empty[String]
      val c = GameClient(catalog, ClientEnv(() => 0.0, _ => Future.never, (_, _, _) => (), _ => Freshness.Stale, commit => refreshed :+= commit))
      def enterMap(id: String) = c.receive(LinkEvent.Received(ServerMsg.EnterMap(ActorId(1), MapId(id), Cell(10, 10), Dir.Down, Millis(0))))
      c.resume(CharId(7))
      c.receive(LinkEvent.Up)
      c.receive(LinkEvent.Received(ServerMsg.LoggedIn("me", "bbb", "w", "d")))
      enterMap("0") // 重连回到原处
      val afterRejoin = (refreshed, c.view.map)
      enterMap("3") // 换图
      val afterCut = (refreshed, c.recent.lastOption)
      enterMap("0")
      assertTrue(
        afterRejoin == (Vector.empty, Some(MapId("0"))),
        afterCut == (Vector("bbb"), Some(SessionCmd.Reloading)),
        refreshed == Vector("bbb")
      )
    },
    test("断线重连（#1290）：服务器说在重启就每 0.5 秒试、重启期间连不上也不变，1 分钟没回来按普通断线；普通断线退避到 5 秒") {
      import mir.client.net.{Outage, Reconnect}
      val bye      = Reconnect.classify(CloseCode.Restarting, None, 1000)
      val stillUp  = Reconnect.classify(1006, Some(bye), 20_000)          // 新服还没起来，连不上
      val gaveUp   = Reconnect.classify(1006, Some(bye), 62_000)
      val lost     = Reconnect.classify(1006, None, 1000)
      val lostWaits = (0 to 6).map(Reconnect.delayMs(lost, _, 1000)).toList
      assertTrue(
        bye == Outage.Restarting(1000), stillUp == bye, gaveUp == Outage.Lost,
        Reconnect.delayMs(stillUp, 30, 20_000) == 500, Reconnect.notice(bye).contains("更新中"),
        Reconnect.classify(4401, None, 0) == Outage.Unauthorized,
        lostWaits == List(500, 1000, 2000, 4000, 5000, 5000, 5000)
      )
    },
    test("收到坏消息断开重连（#1393）：5 分钟内最多 3 次，用完只丢掉；滑出 5 分钟的不再算") {
      import mir.client.net.Resync
      val min = 60_000.0
      def spend(r: Resync, at: Double): Resync = r.take(at).getOrElse(throw new AssertionError(s"$at 应该还有额度"))
      val three = List(0.0, 1 * min, 2 * min).foldLeft(Resync.fresh)(spend)
      assertTrue(
        three.take(3 * min).isEmpty,                                // 5 分钟内第 4 次：只丢掉
        three.take(5 * min).map(_.spentAt) == Some(Vector(1 * min, 2 * min, 5 * min)), // 第一次滑出去了
        Resync.CloseCode >= 4000 && Resync.CloseCode <= 4999
      )
    },
    test("技能说明照技能伤害比例表写（#1452）：换表后说明跟着变") {
      import mir.tuning.{Builtin, Tables, Tuning}
      import mir.client.ui.SkillInfo
      import mir.rules.Stats
      val stats = Stats(100, 100, Span.zero, Span.zero, Span.zero, Span(10, 30), Span.zero, 5, 5, 1000, 0, 0, 0, 0, 0, 0)
      val me    = SelfStats(30, Exp(0), Exp(1), Hp(1), Mp(1), Gold(0), stats)
      def text(skill: String) =
        val d = catalog.skillNamed(skill).get
        SkillInfo.lines(catalog, d, LearnedSkill(d.id, 3, 0, None), me).map(_.text)
      val thunder = text("雷电术")
      val storm   = text("地狱雷光")
      val fire    = text("火球术")
      // 给火球术加一行：打不死系 200%
      val changed = Tables.decode(Builtin.files.updated("spell-vs.tsv", Builtin.files("spell-vs.tsv") + "火球术\t\t200\t\t\t测试\n")).toOption.get
      val fire2 = Tuning.withTables(changed)(text("火球术"))
      assertTrue(
        thunder.exists(_.startsWith("打不死系（骷髅、僵尸等） ×1.5：")),
        thunder.exists(l => l.contains("威力") && l.contains("（不死 ")),
        storm.exists(_.startsWith("打普通怪、鸡鹿羊狼、人物 ×0.1：")),
        !fire.exists(_.contains("×")),
        fire2.exists(_.startsWith("打不死系（骷髅、僵尸等） ×2："))
      )
    },
    test("死亡掉落说明（#1587）：整张安全区的室内图合成一句，不逐张列名字") {
      val text = mir.client.ui.Describe.deathDropText
      assertTrue(
        text.contains("城里的店铺、客栈、仓库、房屋"), text.contains("竞技场"), text.contains("试炼房"),
        !text.contains("虎卫堂"), !text.contains("厨房")
      )
    },
    test("说明文字里的数和名字从表里拼（#1583）：改表后跟着变") {
      import mir.tuning.{Builtin, Tables, Tuning}
      import mir.client.ui.{BestiaryText, Describe, GroupWindow, SkillInfo, TrialInfo}
      import mir.data.ItemEffects
      import mir.rules.Stats
      /** 键值表某个键改成 v */
      def kv(fs: Map[String, String], file: String, key: String, v: String) =
        fs.updated(file, fs(file).linesIterator.map(l => if l.startsWith(key + "\t") then l.split("\t", -1).updated(1, v).mkString("\t") else l).mkString("", "\n", "\n"))
      /** 一行一项的表：首列是 row 的那一行、列名 col 的格子改成 v */
      def cell(fs: Map[String, String], file: String, header: String, row: String, col: String, v: String) =
        val lines = fs(file).linesIterator.toVector
        val c     = lines.find(_.startsWith(header + "\t")).get.split("\t", -1).indexOf(col)
        fs.updated(file, lines.map(l => if l.startsWith(row + "\t") then l.split("\t", -1).updated(c, v).mkString("\t") else l).mkString("", "\n", "\n"))
      val stats = Stats(100, 100, Span.zero, Span.zero, Span.zero, Span(10, 30), Span.zero, 5, 5, 1000, 0, 0, 0, 0, 0, 0)
      val me    = SelfStats(30, Exp(0), Exp(1), Hp(1), Mp(1), Gold(0), stats)
      def skill(name: String) =
        val d = catalog.skillNamed(name).get
        SkillInfo.lines(catalog, d, LearnedSkill(d.id, 3, 0, None), me).map(_.text)
      val zuma   = catalog.monster(MonsterName("祖玛教主")).get.behavior
      val zombie = catalog.monster(MonsterName("僵尸3")).get.behavior
      def snapshot = List(
        skill("治愈术"), skill("诱惑之光"), skill("召唤神兽"),
        List(BestiaryText.strike(Strike.Spit(false)), BestiaryText.strike(Strike.Lightning)), BestiaryText.traits(zuma), BestiaryText.traits(zombie),
        GroupWindow.Hints, Describe.effectLines(ItemEffects.none.copy(attackSpeed = 2)).map(_.text),
        List(TrialInfo.drugsText(long = false), TrialInfo.prizeText, Speech.maxLength("你好"), Speech.maxLength("/甲 你好")).map(_.toString)
      ).flatten
      val before = snapshot
      val fs0 = Builtin.files
      val fs1 = kv(kv(kv(kv(fs0, "skills.tsv", "healTickMaxCutMs", "300"), "monster-ai.tsv", "spitReach", "3"), "monster-ai.tsv", "boltLength", "7"), "monster-ai.tsv", "zumaHpSteps", "4")
      val fs2 = kv(kv(kv(kv(fs1, "monster-ai.tsv", "reviveHpDiv", "3"), "social.tsv", "groupShareRange", "15"), "combat.tsv", "hitSpeedDiv", "3"), "trial-room.tsv", "drugs", "不能用药")
      val fs3 = kv(kv(kv(fs2, "social.tsv", "sayMaxChars", "60"), "social.tsv", "whisperMaxChars", "80"), "skills.tsv", "tameRollMin", "4")
      val fs4 = cell(fs3.updated("bot-drops.tsv", fs3("bot-drops.tsv").replace("\t超级祝福油\t1\t1\t1\t打赢必得", "\t祝福油\t1\t1\t1\t打赢必得")), "monsters.tsv", "怪名", "触龙神", "不能诱惑", "")
      val after = Tuning.withTables(Tables.decode(fs4).toOption.get)(snapshot)
      assertTrue(
        // 现在的表：治愈术 40 级才最快（原来写错成 20 级）、试炼房只能喝魔法药（原来写错成不能用药）
        before.contains("不是一下回满：40 级以上每 0.2 秒回 10 点"),
        before.contains("房里只能喝魔法药"), before.contains("经验和祝福油（终极档是超级祝福油）"),
        before.exists(_.startsWith("对血 300 以下的怪")), before.exists(l => l.startsWith("诱惑不了：") && l.contains("鸡")), before.exists(_.contains("触龙神")),
        before.exists(_.contains("朝前方 2 格喷火")), before.contains("朝前方 2 格喷（魔法）"), before.contains("放 8 格电光（魔法），一条线上都挨打"),
        before.contains("血每掉 20% 召一批祖玛怪"), before.contains("死后可能原地复活（每复活一次血上限 ÷2、经验 ×0.5）"),
        before.contains("同图 12 格内的队友分经验有加成。"), before.exists(_.contains("全身攻速合计每 2 点")),
        before.contains("100"), before.contains(s"${"/甲 ".length + 100}"),
        // 改表后
        after.contains("不是一下回满：30 级以上每 0.3 秒回 10 点"),
        after.contains("房里不能用药"), after.contains("经验和祝福油"), !after.exists(_.contains("超级祝福油")),
        after.exists(_.startsWith("对血 500 以下的怪")), !after.exists(_.contains("触龙神")),
        after.exists(_.contains("朝前方 3 格喷火")), after.contains("朝前方 3 格喷（魔法）"), after.contains("放 7 格电光（魔法），一条线上都挨打"),
        after.contains("血每掉 25% 召一批祖玛怪"), after.contains("死后可能原地复活（每复活一次血上限 ÷3、经验 ×0.5）"),
        after.contains("同图 15 格内的队友分经验有加成。"), after.exists(_.contains("全身攻速合计每 3 点")),
        after.contains("60"), after.contains(s"${"/甲 ".length + 80}")
      )
    },
    test("NPC 开场白进表（#1829）：内置表拼出来的对话开头和搬表前写在代码里的一字不差；改表里的开场白当场变") {
      import mir.client.ui.{ExchangeInfo, MerchantPanel, PokerInfo, TrialInfo}
      import mir.rules.{Forge, GuildRules, HireRules, ManorRules, TrialRules}
      import mir.tuning.{Builtin, Tables, Tuning}
      // 搬表前 MerchantPanel.text 和各 Info.talk 里按钮之前的那段话（照抄，数照样现查）
      def before(d: MerchantDef): String = d.service match
        case MerchantService.Storage       => s"${d.title}：\\我替你保管物品，要存还是要取？"
        case MerchantService.WeaponUpgrade =>
          s"${d.title}：\\我能帮你强化手上拿着的武器，挑一项属性，成功就 +1，失败可能倒退，但不会碎。\\会收走金币和包裹里这项最高的几件首饰，\\不想用的先存仓库。"
        case MerchantService.Shop if Forge.offeredBy(d) => s"${d.title}：\\欢迎光临，买卖武器还是强化手上的武器？"
        case MerchantService.Shop          => s"${d.title}：\\欢迎光临，看看有什么需要的？"
        // 烧钱图（#2216）是进表后加的：不收门票，规矩那行多一句扣钱
        case MerchantService.Manor if ManorRules.venueOf(d.name).exists(_.toll.isDefined) =>
          val v = ManorRules.venueOf(d.name).get
          s"${d.title}：\\${v.intro}\\${v.minLevel} 级以上才能进，不收门票，进去不限时，\\出来靠回城（记得带上回城的卷轴）。\\里面每秒扣 1 万金币（不够就送回城）。"
        case MerchantService.Manor =>
          val v     = ManorRules.venueOf(d.name).get
          val rules = List(Option.when(v.randomMoveBarred)("不能随机传送"), Option.when(v.drugs != DrugRule.Any)(v.drugs.label)).flatten
          s"${d.title}：\\${v.intro}\\门票 ${v.fee.value} 金币，${v.minLevel} 级以上才能进，进去不限时，\\出来靠回城（记得带上回城的卷轴）。${if rules.isEmpty then "" else rules.mkString("\\里面", "、", "。")}"
        case MerchantService.Guild =>
          s"${d.title}：\\建立行会要交一个${GuildRules.foundItem}和 ${GuildRules.foundGold} 金币，\\你当掌门人。行会名要慎重，建好不能改。\\掌门人可以在我这里申请和别的行会打行会战：\\${GuildRules.warGold} 金币，打 ${GuildRules.warMs / 60_000} 分钟，期间两会的人互杀不算 PK。"
        case MerchantService.Hire =>
          val span = HireRules.offered.map(_._1.label).distinct match
            case Nil       => ""
            case List(one) => one
            case all       => s"${all.head}到${all.last}"
          val terms = HireRules.terms.map(HireRules.termText).mkString("、")
          s"${d.title}：\\我手下有${span}各档的好手，战法道都有，不看你的等级，\\按档按小时收钱，药符我包了。雇来跟着你打怪、护着你，\\可以雇$terms，只算你在线的时间，最多同时雇 ${HireRules.max} 个。\\挑一档看看（一小时的价钱）："
        case MerchantService.Bounty =>
          s"${d.title}：\\出钱雇赏金猎人追杀一个人：只算他在线的时间，\\杀死他一次就收工；猎人进不了城，在城外等。\\谁悬赏了谁、结果如何，「最近悬赏动态」里谁都看得到。\\挑一档（一个猎人的价钱）："
        case MerchantService.Poker =>
          s"${d.title}：德州扑克，凑够 ${PokerInfo.minPlayers} 人开局，入座、补筹码另付抽水。\\无限注：每手最多押上自己桌上的筹码；牌局中入座的等下一手，两手之间才能补筹码；\\离座、走远、下线都把桌上的筹码换回金币（已全押时掉线留在这一手里，分到的下次上线到账）。\\金币仅限游戏内使用，禁止现实交易。"
        case MerchantService.Barber =>
          s"${d.title}：\\想换个样子？发型、帽子头盔都有，价钱写在每款下面，\\挑中了当场换上，周围的人马上就能看到。"
        case MerchantService.Exchange =>
          s"${d.title}：\\在这里把东西挂出去卖给全服的人，你不在线也能成交。\\${ExchangeInfo.rulesText}\\「我的挂单」里可以随时撤回。"
        case MerchantService.Trial =>
          val pieces = TrialRules.offered.map(_._2.pieces).distinct match
            case List(n) => s" $n 件"
            case _       => "几件"
          s"${d.title}：\\交${pieces}同档的装备（哪个部位都行）再加金币，就能进试炼房，\\和同档的人机单挑。打赢必得${TrialInfo.prizeText}，\\${TrialInfo.upgradeHint}${TrialInfo.drugsText(long = false)}。\\挑一档看门票和奖励："
      val all     = catalog.merchants
      val differ  = all.filterNot(d => MerchantPanel.head(d) == before(d)).map(d => s"${d.map.value} ${d.name}")
      val storage = all.find(_.service == MerchantService.Storage).get
      val fs      = Builtin.files.updated("npcs.tsv", Builtin.files("npcs.tsv").split("\n", -1).map { l =>
        val c = l.split("\t", -1)
        if c.length > 4 && c(0) == storage.map.value && c(4) == storage.name then c.updated(9, "东西放我这儿，丢不了。").mkString("\t") else l
      }.mkString("\n"))
      val changed = Tuning.withTables(Tables.decode(fs).toOption.get)(catalog.merchant(storage.ref).map(MerchantPanel.head))
      assertTrue(
        all.size == 92, all.map(_.service).distinct.size == MerchantService.values.size,
        differ.isEmpty,
        changed.contains(s"${storage.name}：东西放我这儿，丢不了。")
      )
    },
    test("NPC 对话框放得下（#1832）：每个 NPC 说话页不超过 9 行；开场白占的行不超过表里算的；各功能按钮占的行给开场白留够 greetingLines") {
      import mir.client.ui.MerchantPanel
      import mir.protocol.ExchangeView
      def lines(t: String) = t.split("\\\\", -1).length
      // 交易所有待领金币时多一行，按多的算
      val owed  = Some(ExchangeView(Nil, 1))
      val rows  = catalog.merchants.map { d =>
        val head = lines(MerchantPanel.head(d))
        val all  = lines(MerchantPanel.talk(d, owed))
        (d, head, all - head)
      }
      val over     = rows.filter((_, h, b) => h + b > MerchantPanel.MaxLines).map(r => s"${r._1.map.value} ${r._1.name}")
      val headOver = rows.filter((d, h, _) => h > mir.tuning.NpcTable.talkLines(mir.tuning.Tuning.current, d)).map(r => s"${r._1.map.value} ${r._1.name}")
      val budget   = rows.filter((d, _, b) => d.service.greetingLines + b > MerchantPanel.MaxLines).map(r => s"${r._1.service.label} ${r._1.name}")
      assertTrue(over.isEmpty, headOver.isEmpty, budget.isEmpty, rows.map(_._1.service).distinct.size == MerchantService.values.size)
    },
    test("锁定人物的信息卡标题写职业和等级（#1623）：「名字  职业  N 级」，人机也不加前缀（#1720）") {
      import mir.client.ui.Board
      val person = Look.Human("张三", Job.Warrior, Sex.Male, 0, None, None, level = 35)
      val bot    = person.copy(name = "李四", camp = Camp.Bots("人机"), job = Job.Taoist, level = 40)
      assertTrue(
        Board.humanTitle(person) == "张三  战士  35 级",
        Board.humanTitle(bot) == "李四  道士  40 级"
      )
    },
    test("人机名字（#1445、#1720）：不加前缀，用不同于任何 PK 身份和宝宝的颜色；它的宝宝跟主人；真人不变") {
      import mir.client.render.Renderer
      import mir.rules.PkStanding
      val person: Look.Human = Look.Human("张三", Job.Warrior, Sex.Male, 0, None, None, PkStanding.Red)
      val bot    = person.copy(name = "李四", pk = PkStanding.Clean, camp = Camp.Bots("人机"))
      val pet    = PetView(ActorId(1), "李四", Camp.Bots("人机"))
      val pkColors = PkStanding.values.map(Renderer.pkColor).toSet
      assertTrue(
        Renderer.humanName(person) == ("张三" -> Renderer.pkColor(PkStanding.Red)),
        Renderer.humanName(bot) == ("李四" -> Renderer.BotNameColor),
        Renderer.petName(pet, "骷髅") == ("骷髅(李四)" -> Renderer.BotNameColor),
        Renderer.petName(pet.copy(camp = Camp.People), "骷髅") == ("骷髅(李四)" -> Renderer.PetNameColor),
        !pkColors.contains(Renderer.BotNameColor) && Renderer.BotNameColor != Renderer.PetNameColor
      )
    },
    test("挨打 0 点（护身全挡成扣蓝，#1737）不飘字，挨了几点照飘") {
      val c = GameClient(catalog, ClientEnv(() => 0.0, _ => Future.never, (_, _, _) => ()))
      c.receive(LinkEvent.Received(ServerMsg.Damage(ActorId(7), 0, None)))
      val zero = c.fx.floaters.size
      c.receive(LinkEvent.Received(ServerMsg.Damage(ActorId(7), 5, None)))
      assertTrue(zero == 0, c.fx.floaters.map(_.text) == Vector("-5"))
    },
    test("麻痹戒指这类「特殊」名单里的东西只看「特殊」勾提示，不按星王档（#1737）；别的装备照档位") {
      val ring  = catalog.item(ItemName("麻痹戒指")).get
      val sword = catalog.item(ItemName("星王圣剑")).get
      val all   = CharSettings(pickupTiers = PickupTiers.uniform(PickupFloor.All))
      assertTrue(
        GameClient.alertOf(ring, all.copy(pickupSpecial = false), Some(Job.Warrior)) == (None, false),
        GameClient.alertOf(ring, all, Some(Job.Warrior)) == (None, true),
        GameClient.alertOf(sword, all.copy(pickupSpecial = false), Some(Job.Warrior))._1.isDefined
      )
    },
    test("雇佣兵（有主人的人机，#1737）：头顶照宝宝「名字(主人名)」、按主人那一边上色，不是真人；没主人的人机、真人照旧") {
      import mir.client.render.Renderer
      import mir.rules.PkStanding
      val person: Look.Human = Look.Human("张三", Job.Warrior, Sex.Male, 0, None, None, PkStanding.Clean)
      val bot  = person.copy(name = "李四", camp = Camp.Bots("人机"))
      val merc = bot.copy(liege = Some(mir.model.Liege(ActorId(1), "张三", Camp.People)))
      val botMerc = bot.copy(liege = Some(mir.model.Liege(ActorId(2), "王五", Camp.Bots("人机"))))
      assertTrue(
        Renderer.humanName(merc) == ("李四(张三)" -> Renderer.PetNameColor),
        Renderer.humanName(botMerc) == ("李四(王五)" -> Renderer.BotNameColor),
        person.isPerson, !bot.isPerson, !merc.isPerson,
        bot.botSide, !merc.botSide, botMerc.botSide, !person.botSide,
        Renderer.guildLine(merc).isEmpty
      )
    }
  )
