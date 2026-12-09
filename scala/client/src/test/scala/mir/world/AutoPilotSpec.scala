package mir.world

import mir.auto.Chore
import mir.client.assets.MapData
import mir.client.game.*
import mir.client.net.{LinkEvent, Transport}
import mir.core.*
import mir.data.*
import mir.model.*
import mir.protocol.*
import mir.rules.{AutoRules, Claim, Durability, Pace, Pk, Rng, SpellRules, SwordRules}
import mir.model.Skill
import zio.json.*
import zio.test.*

import scala.concurrent.Future
import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport
import scala.scalajs.js.typedarray.{ArrayBuffer, DataView}

@js.native
@JSImport("node:fs", JSImport.Namespace)
private object AutoNodeFs extends js.Object:
  def readFileSync(path: String, encoding: String): String = js.native

@js.native
@JSImport("node:process", JSImport.Namespace)
private object AutoNodeProcess extends js.Object:
  val env: js.Dictionary[String] = js.native

/**
 * 挂机（#1483：客户端算、服务端只执行指令）：客户端核心 + 操作层（GameClient、Controller）接在真世界上同步跑，
 * 设置照常改在服务端角色上（经 Settings 消息到客户端），看服务端世界里的结果。
 * 照 #1483 之前服务端 AutoPlay 的测试（SpellSpec、WorldSpec、PkSpec 里的自动喝药、打怪、捡物、随机、还手、自动技能、持续施法）移过来。
 * 放在 mir.world 包里是为了直接摆弄世界里的对象（血量、包裹、怪），和服务端的测试一样。
 */
object AutoPilotSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    val p = AutoNodeProcess.env.get("MIR_GAME_JSON").getOrElse(sys.error("缺环境变量 MIR_GAME_JSON（用 sbt test 跑）"))
    Catalog.decode(AutoNodeFs.readFileSync(p, "utf8")).fold(e => throw new AssertionError(e), identity)

  private val Size = 60

  /** 全可走的 Size×Size 地图文件（M176 格式） */
  private def mapBin: ArrayBuffer =
    val buf = new ArrayBuffer(8 + Size * Size * 9)
    val dv  = new DataView(buf)
    "M176".zipWithIndex.foreach((c, i) => dv.setUint8(i, c.toByte))
    dv.setUint16(4, Size, true)
    dv.setUint16(6, Size, true)
    buf

  private val testMap = MapDef(MapId("T"), "T", "测试", Set.empty, Size, Size)

  /**
   * 世界 + 客户端，同步推进：每 50 毫秒客户端走一帧、世界 tick 一次，消息立刻（走一遍 JSON）交给客户端。
   * routes 是测试图上的门：只给客户端看，世界里踩上去不换图，好看挂机有没有踩。
   */
  private final class Rig(seed: Long = 1, company: Company = Company.Alone, routes: List[RouteDef] = Nil):
    val md = MapData.parse(testMap.id, "T", mapBin).fold(e => throw new AssertionError(e), identity)
    var now = 0.0
    val w   = World(catalog, testMap, md.terrain, Rng.seeded(seed), UidSource.counter(1_000_000), Millis(0), company)
    val client = GameClient(Catalog(catalog.data.copy(maps = testMap :: catalog.data.maps, routes = routes ++ catalog.data.routes)), ClientEnv(() => now, _ => Future.successful(md), (_, _, _) => ()))
    val ctl    = Controller(client)
    var me     = ActorId(0)
    /** 聊天栏里的提示（服务端的 Notice/Refused 和挂机自己的提示） */
    val notices = scala.collection.mutable.ArrayBuffer.empty[String]
    val sent    = scala.collection.mutable.ArrayBuffer.empty[ClientCmd]
    client.map = Some(md)
    client.ui = new UiEvents:
      export UiEvents.Ignore.{link, loggedIn, charList, entered, chat, whisper, announce, npcOpened, dealOpened, pokerOpened, inspected, bountyBoard, exchange, guildOffered, levelUp, died, kicked}
      def notice(text: String, tone: Tone): Unit = notices += text
    client.connect(new Transport:
      def send(cmd: ClientCmd): Unit =
        sent += cmd
        cmd match
          case g: GameCmd => w.handle(me, g)
          case _          => ()
      def close(): Unit = ()
    )

    def deliver(): Unit =
      w.flush().messages.getOrElse(me, Vector.empty).foreach { m =>
        client.receive(LinkEvent.Received(m.toJson.fromJson[ServerMsg].fold(e => throw new AssertionError(e), identity)))
      }

    def run(ms: Int): Unit = (0 until ms by 50).foreach { _ =>
      now += 50
      ctl.update()
      w.tick(Millis(now.toLong))
      deliver()
    }

    /** 跑到 done 成立（最多 ms 毫秒），返回用了多久 */
    def until(ms: Int)(done: => Boolean): Int =
      var t = 0
      while t < ms && !done do
        run(50)
        t += 50
      t

    def player: Player = w.player(me).get

    /** 放一个角色（客户端操作的就是他）：高等级、血蓝很多（tough）、学会了这些技能（3 级） */
    def join(job: Job = Job.Warrior, skills: List[Int] = Nil, at: Cell = Cell(30, 30), level: Int = 40, charm: Boolean = false, tough: Boolean = true): Player =
      val d = CharacterData.newbie(catalog, "甲", job, Sex.Male, UidSource.counter(5000))
      me = w.join(d.copy(place = Place(w.mapId, at), level = level))
      val p = player
      p.skills ++= skills.map(k => LearnedSkill(SkillId(k), 3, 0, None))
      if charm then p.worn(EquipSlot.BraceletL) = charges(77L, "护身符", 1000)
      w.vitals.recalc(p)
      if tough then
        p.stats = p.stats.copy(maxHp = 100_000, maxMp = 100_000)
        p.hp = 100_000
        p.mp = 100_000
      deliver()
      p

    /** 另一个玩家（不是客户端操作的） */
    def other(name: String, at: Cell): Player =
      val d = CharacterData.newbie(catalog, name, Job.Warrior, Sex.Male, UidSource.counter(9000))
      w.player(w.join(d.copy(place = Place(w.mapId, at)))).get

    def settings(f: CharSettings => CharSettings): Unit = player.settings = f(player.settings)

    def put(name: String, at: Cell): Monster =
      w.spawner.spawnMonster(catalog.monster(MonsterName(name)).getOrElse(throw new AssertionError(name)), None, at, 0).get

    /** 钉住的、10 万血打不死的半兽人 */
    def sturdy(at: Cell): Monster =
      val m = put("半兽人", at)
      pin(m)
      w.vitals.setMaxHp(m, 100_000)
      m.hp = 100_000
      m

    def drop(name: String, at: Cell): Unit = w.dropAt(at, Loot.Item(w.newItem(ItemName(name)).get))

    /** 锁定 t、按技能键放 skill（和玩家点怪再点技能一样） */
    def castAt(skill: Int, t: Actor): Unit =
      client.locked = Some(t.id)
      ctl.castSkill(SkillId(skill))

    def chore: Chore = client.pilot.chore

  /** 按次叠的护身符/药粉（#1213）：数量就是剩余次数 */
  private def charges(uid: Long, name: String, n: Int): ItemInstance =
    ItemInstance(ItemUid(uid), ItemName(name), Durability.PerUse, Durability.PerUse, count = n)

  /** 把怪钉住不动 */
  private def pin(m: Monster): Unit = m.statuses.put(Status.Seized, Millis(Long.MaxValue / 2))

  /** 关掉自然回血、拿走药（血上限 10 万时自然回血一跳上千，血少了还会自动喝药） */
  private def noRegen(p: Player): Unit =
    p.lastRegen = Millis(Long.MaxValue / 2)
    p.bag.indices.foreach(p.bag(_) = None)
    p.belt.indices.foreach(p.belt(_) = None)

  /** 接下来 ms 毫秒里放出去几个魔法（按蓝往下掉的帧数算，自然回蓝只会往上） */
  private def castsWithin(r: Rig, p: Player, ms: Int): Int =
    (0 until ms by 50).count { _ =>
      val before = p.mp
      r.run(50)
      p.mp < before
    }

  private def charmsLeft(p: Player): Int = p.worn.get(EquipSlot.BraceletL).fold(0)(_.count)

  private def has(p: Player, n: String): Boolean = (p.bag.iterator ++ p.belt.iterator).flatten.exists(_.name == ItemName(n))

  /** 怪相对出发点的位置：正前、斜、两种折线、反方向折线 */
  private val approachCases = List((7, 0), (0, -6), (6, 6), (7, 3), (-3, 7), (-7, -2))

  /** 跑到第一刀砍出去（最多 8 秒）：没砍到、走了两下以上、一下没跑、被服务端拉回的写一句 */
  private def approachVerdict(r: Rig, m: Monster, off: (Int, Int)): Option[String] =
    def struck = r.sent.exists { case GameCmd.Attack(_, t) => t.contains(m.id); case _ => false }
    val ms    = r.until(8000)(struck)
    val walks = r.sent.count(_.isInstanceOf[GameCmd.Walk])
    val runs  = r.sent.count(_.isInstanceOf[GameCmd.Run])
    val ok    = struck && walks <= 2 && runs >= 2 && r.client.motion.blockedUntil == Millis.zero
    Option.when(!ok)(s"怪在 $off：砍到=$struck 用时=$ms 跑=$runs 走=$walks 拉回=${r.client.motion.blockedUntil}")

  def spec = suite("挂机在客户端算（#1483）")(
    suite("自动技能")(
      test("道士自动召唤：勾了骷髅和神兽就各补到 2 只；不勾不召") {
        val r = Rig()
        val p = r.join(Job.Taoist, List(17, 30), charm = true)
        def count(n: MonsterName) = p.followers.flatMap(r.w.actor).count {
          case m: Monster => SpellRules.summonedAs(m.defn.name).contains(n)
          case _          => false
        }
        r.run(10_000)
        val before = p.followers.size
        r.settings(_.copy(autoSummonSkeleton = true, autoSummonShinsu = true))
        r.run(30_000)
        assertTrue(before == 0, count(SpellRules.SkeletonPet) == SpellRules.SummonsEach, count(SpellRules.ShinsuPet) == SpellRules.SummonsEach)
      },
      test("法师自动魔法盾：勾了、身上没盾就开；不勾不开") {
        val r = Rig()
        val p = r.join(Job.Wizard, List(31))
        r.run(5_000)
        val before = p.statuses.has(StatusKind.Shield)
        r.settings(_.copy(autoMagicShield = true))
        r.run(5_000)
        assertTrue(!before, p.statuses.has(StatusKind.Shield))
      },
      test("自动治愈术：勾了、血低于 70% 就给自己治；没回完的治疗量算进血里不重复治；血够或不勾不治") {
        val r = Rig()
        val p = r.join(Job.Taoist, List(2))
        noRegen(p)
        p.hp = 50_000
        r.run(3000)
        val before = (p.mendingLeft > 0) || p.hp > 50_000
        r.settings(_.copy(autoHeal = true))
        r.run(1500)
        val healing = (p.mendingLeft > 0) || p.hp > 50_000
        p.hp = 90_000
        r.run(1000) // 已放出去、还没落到身上的那一发
        p.refill = None
        val mp = p.mp
        r.run(3000)
        assertTrue(!before, healing, p.mp == mp, (p.mendingLeft == 0))
      },
      test("自动治愈术开了「治疗宝宝」就治身边缺血的宝宝（#1370）") {
        val r = Rig()
        val p = r.join(Job.Taoist, List(2, 17), charm = true)
        r.castAt(17, p); r.run(3000)
        val pet = p.followers.flatMap(r.w.actor).collectFirst { case m: Monster => m }.get
        pet.hp = 1
        r.settings(_.copy(autoHeal = true, autoHealPets = true))
        r.run(1500)
        assertTrue((pet.mendingLeft > 0) || pet.hp > 1)
      },
      test("「治疗宝宝」没开（默认）：宝宝缺血不治，队友缺血照治（#1370）") {
        val r = Rig(company = n => if n == "甲" || n == "乙" then Vector("甲", "乙") else Vector.empty)
        val p = r.join(Job.Taoist, List(2, 17), charm = true)
        noRegen(p)
        r.castAt(17, p); r.run(3000)
        val pet = p.followers.flatMap(r.w.actor).collectFirst { case m: Monster => m }.get
        pet.hp = 1
        r.settings(_.copy(autoHeal = true))
        r.run(3000)
        val petSkipped = (pet.mendingLeft == 0) && (p.mendingLeft == 0)
        val mate = r.other("乙", Cell(31, 31))
        // 组队名单由社交层发给客户端（世界里的 company 只管服务端判定）
        r.client.receive(LinkEvent.Received(ServerMsg.Group(GroupView(allowGroup = true, members = List("甲", "乙")))))
        noRegen(mate)
        mate.stats = mate.stats.copy(maxHp = 100_000)
        mate.hp = 1000
        r.run(1500)
        assertTrue(!CharSettings().autoHealPets, petSkipped, (mate.mendingLeft > 0) || mate.hp > 1000, (pet.mendingLeft == 0))
      },
      test("自动神圣战甲术、自动幽灵盾：勾了就补上，不勾不放") {
        val r = Rig()
        val p = r.join(Job.Taoist, List(14, 15), charm = true)
        r.run(3000)
        val before = p.statuses.has(StatusKind.ArmorUp) || p.statuses.has(StatusKind.MagicArmorUp)
        r.settings(_.copy(autoHolyArmor = true, autoSoulShield = true))
        r.run(4000)
        assertTrue(!before, p.statuses.has(StatusKind.ArmorUp), p.statuses.has(StatusKind.MagicArmorUp))
      },
      test("自动无极真气（#1766）：勾了就放，不要护身符；到期后等冷却好了再补，不勾不放") {
        val r = Rig()
        val p = r.join(Job.Taoist, List(50))
        r.run(3000)
        val before = p.statuses.has(StatusKind.ScUp)
        r.settings(_.copy(autoUltEnhancer = true))
        r.run(2000)
        val first = p.statuses.until(StatusKind.ScUp)
        // 3 级持续 9 秒、冷却 20 秒：到期后要等到冷却好了才补上第二次
        r.run(SpellRules.ultEnhancerMs(3) + 1000)
        val lapsed = !p.statuses.has(StatusKind.ScUp)
        // 第一次放后 20 秒冷却好了马上补（这时已过了约 11 秒，再走 10 秒落在第二次的 9 秒里）
        r.run(10_000)
        val again = p.statuses.until(StatusKind.ScUp)
        assertTrue(!before, first.isDefined, lapsed, again.exists(a => first.exists(a > _)))
      },
      test("自动隐身：勾了就隐身；出手现身后停手 5 秒内不补，过了再补") {
        val r = Rig()
        val p = r.join(Job.Taoist, List(18), charm = true)
        r.settings(_.copy(autoInvisible = true))
        r.run(2000)
        val hidden = p.statuses.has(StatusKind.Invisible)
        r.client.attack(Dir.Up, None)
        r.run(3000)
        val waiting = !p.statuses.has(StatusKind.Invisible)
        r.run(3000)
        assertTrue(hidden, waiting, p.statuses.has(StatusKind.Invisible))
      },
      test("烈火冷却好了自动开：挂机打怪、亲手打怪的刀前都先开烈火") {
        val r = Rig()
        val p = r.join(Job.Warrior, List(26))
        r.settings(_.copy(autoHunt = true, autoPickup = false))
        val m = r.sturdy(Cell(32, 30))
        r.run(4000)
        val fired = r.sent.exists { case GameCmd.Cast(id, _, _, true) => id == SkillId(26); case _ => false }
        assertTrue(fired, m.hp < 100_000, p.settings.autoFireSword)
      },
      test("烈火冷却好了自动开：闲着也开，冷却好了再用掉还能马上再开（攒双烈火，#1514）") {
        val r = Rig()
        val p = r.join(Job.Warrior, List(26))
        r.run(1000)
        val idleReady = p.fireReady
        val m = r.sturdy(Cell(31, 30))
        r.run(SwordRules.FireCooldownMs + 500)
        r.client.attack(Dir.Right, Some(m.id))
        r.run(300)
        val hurt = m.hp < 100_000
        r.run(1000)
        val casts = r.sent.count { case GameCmd.Cast(id, _, _, true) => id == SkillId(26); case _ => false }
        assertTrue(p.settings.autoFireSword, idleReady, hurt, p.fireReady, casts == 2)
      },
      test("逐日冷却好了自动蓄上（#1764）：挂机打怪时目标在面前一条线上几格外就出逐日，不用走到身边；关了开关不蓄") {
        val r = Rig()
        val p = r.join(Job.Warrior, List(56), level = 50)
        r.settings(_.copy(autoHunt = true, autoPickup = false))
        val m = r.sturdy(Cell(34, 30))
        r.until(4000)(m.hp < 100_000)
        val gap = p.cell.chebyshev(m.cell)
        val r2 = Rig()
        val q  = r2.join(Job.Warrior, List(56), level = 50)
        r2.settings(_.copy(autoSunSword = false))
        // 开关传到页面前那一帧可能已经蓄上了：等页面收到再清掉重来
        r2.run(200)
        q.sunReady = false
        q.cooldown.clear()
        r2.run(2000)
        assertTrue(m.hp < 100_000, gap >= 2, !p.sunReady, p.settings.autoSunSword, !q.sunReady)
      },
      test("自动技能让着亲手操作（#1609）：按住攻击打怪、推摇杆走时宝宝不满也不补召唤，刀和步不停；松手后这一步走完马上补，不等 1 秒（#1610）") {
        val r = Rig()
        val p = r.join(Job.Taoist, List(17), charm = true)
        val m = r.sturdy(Cell(31, 30))
        r.run(100)
        r.client.locked = Some(m.id)
        r.ctl.attack()
        r.settings(_.copy(autoSummonSkeleton = true, autoHunt = false))
        def strikes = r.sent.count { case GameCmd.Attack(_, t) => t.contains(m.id); case _ => false }
        def summons = r.sent.count { case GameCmd.Cast(id, _, _, _) => id == SkillId(17); case _ => false }
        r.run(5000)
        val fighting   = r.ctl.intent == Intent.Fight(m.id)
        val noneInHand = p.followers.isEmpty && strikes >= 3
        r.ctl.stick(Dir.Left, run = false)
        r.run(4000)
        val noneWalking = p.followers.isEmpty && summons == 0 && p.cell.x <= 30 - 4000 / Pace.WalkMs + 1
        r.ctl.stickReleased()
        val took = r.until(3000)(summons > 0)
        r.until(10_000)(p.followers.flatMap(r.w.actor).count(!_.dead) == SpellRules.SummonsEach)
        val alive = p.followers.flatMap(r.w.actor).count(!_.dead)
        assertTrue(fighting, noneInHand, noneWalking, took <= Pace.WalkMs, took < AutoRules.ManualQuietMs, alive == SpellRules.SummonsEach)
      },
      test("自动治愈让着走路（#1609，以前道士边挨打边拉怪一半时间站着放治愈）：一直走着不放、步子不停，松开摇杆这一步走完马上治（#1610）") {
        val r = Rig()
        val p = r.join(Job.Taoist, List(2), at = Cell(55, 30))
        noRegen(p)
        p.hp = 50_000
        r.ctl.stick(Dir.Left, run = false)
        r.settings(_.copy(autoHeal = true))
        def heals = r.sent.count { case GameCmd.Cast(id, _, _, _) => id == SkillId(2); case _ => false }
        r.run(4000)
        val walked = 55 - p.cell.x >= 4000 / Pace.WalkMs - 1
        val noHeal = heals == 0 && (p.mendingLeft == 0) && p.hp == 50_000
        r.ctl.stickReleased()
        val took   = r.until(3000)(heals > 0)
        val healed = r.until(3000)((p.mendingLeft > 0) || p.hp > 50_000) < 3000
        assertTrue(walked, noHeal, took <= Pace.WalkMs, took < AutoRules.ManualQuietMs, healed)
      },
      test("一下一下点着砍（关了按住攻击）时，两刀之间没操作的那一下自动治愈马上插进来（#1610 用户接受的代价）") {
        val r = Rig()
        val p = r.join(Job.Taoist, List(2))
        noRegen(p)
        val m = r.sturdy(Cell(31, 30))
        r.settings(_.copy(stickyAttack = false))
        r.run(100)
        r.client.locked = Some(m.id)
        r.ctl.attack()
        r.run(50)
        val struck = r.sent.exists { case GameCmd.Attack(_, t) => t.contains(m.id); case _ => false }
        val idle   = r.ctl.intent == Intent.Idle
        p.hp = 50_000
        r.settings(_.copy(autoHeal = true))
        val took = r.until(3000)(r.sent.exists { case GameCmd.Cast(id, _, _, _) => id == SkillId(2); case _ => false })
        assertTrue(struck, idle, took < AutoRules.ManualQuietMs)
      },
      test("按了还没放的技能也算要用动作（#1609、#1610）：一直亲手放火球时自动魔法盾不插进来，停手后马上开") {
        val r = Rig()
        val p = r.join(Job.Wizard, List(1, 31))
        val m = r.sturdy(Cell(34, 30))
        r.run(100)
        r.settings(_.copy(autoMagicShield = true))
        def shields = r.sent.count { case GameCmd.Cast(id, _, _, _) => id == SkillId(31); case _ => false }
        def balls   = r.sent.count { case GameCmd.Cast(id, _, _, _) => id == SkillId(1); case _ => false }
        // 每帧记最后一个火球发出的时刻，量停手后魔法盾隔多久跟上
        var clock    = 0
        var lastBall = 0
        def frame(): Unit =
          val b = balls
          r.run(50)
          clock += 50
          if balls > b then lastBall = clock
        val stop = (0 until 60).map { _ =>
          r.castAt(1, m)
          frame()
          shields > 0 || p.statuses.has(StatusKind.Shield)
        }
        while clock < 8000 && shields == 0 do frame()
        val gap = clock - lastBall
        val on  = r.until(3000)(p.statuses.has(StatusKind.Shield)) < 3000
        assertTrue(!stop.exists(identity), balls >= 3, shields == 1, gap < AutoRules.ManualQuietMs, on)
      },
      test("道士没护身符：自动加防、召唤、隐身不发，按住跑照样一直跑（#1511，以前反复发被拒的技能卡住走路）") {
        val r = Rig()
        val p = r.join(Job.Taoist, List(14, 15, 17, 18, 30), at = Cell(55, 30))
        r.settings(_.copy(autoSummonSkeleton = true, autoSummonShinsu = true, autoHolyArmor = true, autoSoulShield = true, autoInvisible = true, autoHunt = false))
        r.run(1000)
        val x0 = p.cell.x
        r.ctl.stick(Dir.Left, run = true)
        r.run(6000)
        val casts = r.sent.count { case GameCmd.Cast(_, _, _, _) => true; case _ => false }
        // 不开挂机时 6 秒跑 20 格（每步 600 毫秒跑 2 格）；修之前一格都跑不动
        assertTrue(casts == 0, x0 - p.cell.x >= 18)
      },
      test("宝宝落在身后视野外（20 格内不飞回）：自动召唤照服务端的数不补，按住跑照样一直跑（#1511）") {
        val r = Rig()
        val p = r.join(Job.Taoist, List(17, 30), charm = true)
        r.settings(_.copy(autoSummonSkeleton = true, autoSummonShinsu = true, autoHunt = false))
        r.run(6000)
        val full = p.followers.size
        // 宝宝被别的怪缠住、原地不动，人往下跑：很快就出了 14 格视野，但还在 20 格的飞回距离内
        p.followers.flatMap(r.w.actor).zipWithIndex.foreach { (a, i) =>
          r.w.grid.teleportActor(a, Cell(30 + 16, 28 + i))
          a.busyUntil = Millis(Long.MaxValue / 2)
        }
        r.run(300)
        val n0 = r.sent.size
        r.ctl.stick(Dir.Down, run = true)
        r.run(6000)
        val casts = r.sent.drop(n0).count { case GameCmd.Cast(_, _, _, _) => true; case _ => false }
        // 修之前：反复发被拒的召唤，6 秒只跑 8 格
        assertTrue(full == 2 * SpellRules.SummonsEach, casts == 0, p.cell.y - 30 >= 18)
      },
      test("自动技能被服务端忙丢掉（没回音）马上重试，不白等 3 秒（#1489）") {
        val r = Rig()
        val p = r.join(Job.Wizard, List(31))
        // 服务端还忙着一秒：客户端以为空了发出魔法盾，服务端静默丢掉
        p.busyFor(r.w.now, 1000)
        r.settings(_.copy(autoMagicShield = true))
        r.run(1000)
        val dropped = !p.statuses.has(StatusKind.Shield) &&
          r.sent.exists { case GameCmd.Cast(id, _, _, true) => id == SkillId(31); case _ => false }
        // 以前要等 CastRetryMs（3 秒）才再试，现在等不到回音（EchoMs 1.5 秒）就重试
        val took = r.until(4000)(p.statuses.has(StatusKind.Shield))
        assertTrue(dropped, p.statuses.has(StatusKind.Shield), took < 1500)
      }
    ),
    suite("自动打怪、捡物、随机")(
      test("自动打怪：勾了就走过去把附近的怪打死；不勾不动；别人正在打的怪不抢") {
        val r = Rig()
        val p = r.join()
        val m = r.put("鸡", Cell(34, 30))
        pin(m)
        r.run(3000)
        val idle = !m.dead && p.cell == Cell(30, 30)
        r.settings(_.copy(autoHunt = true))
        r.run(10_000)
        val killed = m.dead
        // 别人的怪：归属给另一个在场的玩家（看得见他）
        val other = r.other("乙", Cell(36, 36))
        val m2    = r.put("鸡", Cell(p.cell.x + 3, p.cell.y + 3))
        pin(m2)
        r.w.vitals.setMaxHp(m2, 100_000)
        m2.hp = 100_000
        m2.claim = Some(Claim(other.id, r.w.now + 600_000))
        r.run(5000)
        assertTrue(idle, killed, m2.hp == 100_000, !m2.dead)
      },
      test("自动打怪、自动捡物走路绕开门，不踩上去被传到别的图；门上的东西不捡（#1510）") {
        val door  = Cell(31, 30)
        val door2 = Cell(30, 27)
        val r = Rig(routes = List(door, door2).map(c => RouteDef(MapId("T"), c.x, c.y, MapId("0"), 333, 272)))
        val p = r.join()
        r.settings(_.copy(autoHunt = true, autoPickup = true, pickupKinds = Set(PickupKind.Book)))
        val m = r.put("鸡", Cell(33, 30))
        pin(m)
        r.drop("治愈术", door2)
        var trod = false
        def watch(ms: Int)(done: => Boolean): Unit = r.until(ms) {
          if p.cell == door || p.cell == door2 then trod = true
          done
        }: Unit
        watch(10_000)(m.dead)
        watch(3000)(false)
        assertTrue(m.dead, !trod, r.w.groundItems.exists(_.cell == door2))
      },
      test("自动打怪优先于捡东西：附近的怪都打死了才去捡，哪怕东西就在脚边（#1337）") {
        val r = Rig()
        val p = r.join()
        r.settings(_.copy(autoHunt = true, autoPickup = true, pickupKinds = Set(PickupKind.Book)))
        r.drop("治愈术", Cell(29, 30))
        val chicks = List(r.put("鸡", Cell(33, 30)), r.put("鸡", Cell(30, 34)))
        chicks.foreach(pin)
        var pickedEarly = false
        r.until(20_000) {
          if has(p, "治愈术") then pickedEarly = true
          chicks.forall(_.dead)
        }: Unit
        val allDead = chicks.forall(_.dead)
        r.run(5000)
        assertTrue(allDead, !pickedEarly, has(p, "治愈术"))
      },
      test("开着「自动打怪时先捡东西」：脚边有东西、旁边有怪，先捡完再去打（#1354）") {
        val r = Rig()
        val p = r.join()
        r.settings(_.copy(autoHunt = true, autoPickup = true, pickupKinds = Set(PickupKind.Book), pickupFirst = true))
        r.drop("治愈术", Cell(29, 30))
        val chick = r.put("鸡", Cell(33, 30))
        pin(chick)
        var hitEarly = false
        r.until(20_000) {
          if chick.hp < chick.maxHp || chick.dead then hitEarly = true
          has(p, "治愈术")
        }: Unit
        val picked = has(p, "治愈术")
        r.run(10_000)
        assertTrue(picked, !hitEarly, chick.dead)
      },
      test("刺杀站位（#1264）：开着刺杀走到隔一格就停下出刀，关着走到贴身") {
        def hunt(longHit: Boolean): (Cell, Int) =
          val r = Rig()
          val p = r.join(Job.Warrior, List(12))
          p.longHitOn = longHit
          r.settings(_.copy(autoHunt = true, autoPickup = false))
          val m = r.put("半兽人", Cell(35, 30))
          pin(m)
          m.maxHpNow = 1_000_000
          m.hp = 1_000_000
          r.run(3000)
          (p.cell, 1_000_000 - m.hp)
        val (on, dmgOn)   = hunt(longHit = true)
        val (off, dmgOff) = hunt(longHit = false)
        assertTrue(on.chebyshev(Cell(35, 30)) == 2, on.x == 33, dmgOn > 0, off.chebyshev(Cell(35, 30)) == 1, dmgOff > 0)
      },
      test("开着自动打怪被怪打就还手、关着不还手（#1834 去掉单独的还手开关）；被别的玩家打不还手（自动还手只打怪）") {
        def struck(hunt: Boolean): Boolean =
          val r = Rig()
          val p = r.join()
          r.settings(_.copy(autoPickup = false, autoHunt = hunt))
          val m = r.sturdy(Cell(31, 30))
          r.w.vitals.strike(Some(m), p, Blow(Defence.Pierce, 10)): Unit
          r.run(2000)
          m.hp < 100_000
        val r2 = Rig()
        val a  = r2.join()
        r2.settings(_.copy(autoHunt = true))
        val b  = r2.other("乙", Cell(31, 30))
        b.stats = b.stats.copy(maxHp = 100_000)
        b.hp = 100_000
        r2.w.vitals.strike(Some(b), a, Blow(Defence.Pierce, 10)): Unit
        r2.run(1000)
        assertTrue(struck(hunt = true), !struck(hunt = false), r2.chore == Chore.Idle, b.hp == 100_000)
      },
      test("被人机的宝宝打，还手打它主人；主人在还手距离外先打宝宝，主人走近了改打主人；玩家的宝宝打我不还手；主人走不到身边照旧打宝宝（#1751）") {
        // 钉住不动、打不死的人机道士（强盗那样没主人的人机）和认它做主人的骷髅
        def bandit(r: Rig, at: Cell): (Bot, Monster) =
          val d = CharacterData.newbie(catalog, "强盗", Job.Taoist, Sex.Male, UidSource.counter(616161)).copy(place = Place(r.w.mapId, at), level = 40)
          val b = r.w.roster.place(d, Carried()) { (id, cell) =>
            val b = Bot(id, d.name, d.job, d.sex, d.hair, cell, d.dir, r.w.now)
            b.rank = Some("试炼祖玛")
            b
          }
          b.stats = b.stats.copy(maxHp = 1_000_000)
          b.hp = 1_000_000
          b.statuses.put(Status.Seized, Millis(Long.MaxValue / 2))
          b.arrivedAt = Millis(-Pk.ArrivalGraceMs)
          b.lastRegen = Millis(Long.MaxValue / 2)
          val skel = r.sturdy(Cell(31, 30))
          r.w.retinue.bind(skel, b)
          r.deliver()
          (b, skel)
        def bitten(r: Rig, by: Actor): Unit =
          r.w.vitals.strike(Some(by), r.player, Blow(Defence.Pierce, 10)): Unit
        // 主人 4 格外：直接打主人，骷髅不动
        val r1        = Rig()
        r1.join()
        r1.settings(_.copy(autoPickup = false, autoHunt = true))
        val (b1, s1)  = bandit(r1, Cell(34, 30))
        bitten(r1, s1)
        r1.run(3000)
        val hitMaster = (r1.chore.foe.contains(b1.id), b1.hp < 1_000_000, s1.hp == 100_000)
        // 主人 15 格外（够不着）：先打骷髅；主人走到 4 格内就改打主人
        val r2        = Rig()
        r2.join()
        r2.settings(_.copy(autoPickup = false, autoHunt = true))
        val (b2, s2)  = bandit(r2, Cell(45, 30))
        bitten(r2, s2)
        r2.run(1500)
        val first     = (r2.chore.foe.contains(s2.id), s2.hp < 100_000)
        r2.w.grid.teleportActor(b2, Cell(34, 30))
        r2.run(3000)
        val switched  = (r2.chore.foe.contains(b2.id), b2.hp < 1_000_000)
        // 别的玩家的宝宝打我：主人不是敌人，宝宝也不是，不还手
        val r3        = Rig()
        r3.join()
        r3.settings(_.copy(autoPickup = false, autoHunt = true))
        val other     = r3.other("乙", Cell(34, 30))
        val pet       = r3.sturdy(Cell(31, 30))
        r3.w.retinue.bind(pet, other)
        r3.deliver()
        bitten(r3, pet)
        r3.run(2000)
        // 主人在 6 格内但被人围住、走不到身边：不换，打贴身的骷髅
        val r4        = Rig()
        r4.join()
        r4.settings(_.copy(autoPickup = false, autoHunt = true))
        val (b4, s4)  = bandit(r4, Cell(36, 30))
        // 怪不挡人，用别的玩家围一圈
        Dir.values.zipWithIndex.foreach((d, i) => r4.other(s"围$i", b4.cell.step(d)))
        r4.deliver()
        bitten(r4, s4)
        r4.run(1500)
        val walled    = (r4.chore.foe.contains(s4.id), s4.hp < 100_000, b4.hp == 1_000_000)
        assertTrue(
          hitMaster == (true, true, true), first == (true, true), switched == (true, true), r3.chore == Chore.Idle, pet.hp == 100_000,
          walled == (true, true, true)
        )
      },
      test("自动随机：附近没怪就用随机传送卷飞走，飞到有怪就停下打；不开自动打怪不飞（#1350）") {
        val r = Rig()
        val p = r.join()
        noRegen(p)
        (0 until 3).foreach(i => p.bag(i) = Some(ItemInstance(ItemUid(800L + i), ItemName("随机传送卷"), 1, 1)))
        def scrolls = p.bag.flatten.count(_.name == ItemName("随机传送卷"))
        r.settings(_.copy(autoRandom = true))
        r.run(5000)
        val stayed = p.cell == Cell(30, 30) && scrolls == 3
        r.settings(_.copy(autoHunt = true))
        r.run(2000) // 早已静够 3 秒，开了马上飞；落地后 3 秒内不会再飞
        val flew = p.cell != Cell(30, 30) && scrolls == 2
        // 落地处身边放一只打不死的怪：一直打它，不再飞
        val here = p.cell
        val m    = r.sturdy(Cell(if here.x > 30 then here.x - 2 else here.x + 2, here.y))
        val hits = r.sent.size
        r.run(8000)
        val attacks = r.sent.drop(hits).count { case GameCmd.Attack(_, t) => t.contains(m.id); case _ => false }
        assertTrue(stayed, flew, scrolls == 2, r.chore.foe.contains(m.id), p.cell.chebyshev(m.cell) <= 1, attacks >= 5)
      },
      test("血少自动随机：血低于设定就飞，不用开自动打怪；隔 3 秒还低再飞；血回上来不飞（#1482）") {
        val r = Rig()
        val p = r.join()
        noRegen(p)
        (0 until 3).foreach(i => p.bag(i) = Some(ItemInstance(ItemUid(800L + i), ItemName("随机传送卷"), 1, 1)))
        def scrolls = p.bag.flatten.count(_.name == ItemName("随机传送卷"))
        p.hp = p.stats.maxHp / 5
        r.settings(_.copy(fleeHpPercent = 30))
        r.run(2000)
        val once = scrolls == 2 && p.cell != Cell(30, 30)
        r.run(2000)
        val twice = scrolls == 1
        p.hp = p.stats.maxHp
        r.run(5000)
        assertTrue(once, twice, scrolls == 1)
      },
      test("血少自动随机和喝药各管各的：一直挨打、每秒喝一口太阳水，血一低于随机线就飞（#1600）") {
        def setup(hp: Int): (Rig, Player) =
          val r = Rig()
          val p = r.join(tough = false)
          noRegen(p)
          p.stats = p.stats.copy(maxHp = 1000)
          p.hp = hp
          (0 until 3).foreach(i => p.bag(i) = Some(ItemInstance(ItemUid(800L + i), ItemName("随机传送卷"), 1, 1)))
          (3 until 20).foreach(i => p.bag(i) = r.w.newItem(ItemName("太阳水")))
          // 救急线高于随机线（线上多数人这样设）：以前刚喝过救急药 1.5 秒内不飞，每秒一口就永远不飞
          r.settings(_.copy(autoHpPercent = 0, rescueHpPercent = 60, fleeHpPercent = 40, autoMpPercent = 0))
          (r, p)
        def scrolls(p: Player) = p.bag.flatten.count(_.name == ItemName("随机传送卷"))
        def suns(p: Player)    = p.bag.flatten.count(_.name == ItemName("太阳水"))
        // 每 50 毫秒掉 10 血（每秒 200），太阳水一口 30：血一路往下掉
        val (r1, p1) = setup(500)
        val took = r1.until(6000) {
          p1.hp = (p1.hp - 10) max 1
          scrolls(p1) < 3
        }
        val fled = scrolls(p1) == 2 && p1.cell != Cell(30, 30) && suns(p1) < 17
        // 血 50%：在救急线下、随机线上，只喝药不飞
        val (r2, p2) = setup(500)
        r2.run(3000)
        assertTrue(fled, took < 3000, scrolls(p2) == 3, p2.cell == Cell(30, 30), suns(p2) < 17)
      },
      test("血少自动随机：身上只有卷包时拆开后不等 3 秒，2 秒内飞走（#1600）") {
        val r = Rig()
        val p = r.join()
        noRegen(p)
        p.bag(0) = Some(ItemInstance(ItemUid(900L), ItemName("随机传送卷包"), 1, 1))
        p.hp = p.stats.maxHp / 5
        r.settings(_.copy(fleeHpPercent = 30))
        val took = r.until(5000)(p.cell != Cell(30, 30))
        val left = (p.belt.iterator ++ p.bag.iterator).flatten.find(_.name == ItemName("随机传送卷")).map(_.count)
        assertTrue(took <= 2000, left.contains(5))
      },
      test("自动随机：只剩卷包就先拆开再飞；什么都没有就提示一次、过一会儿再试（#1350）") {
        val r = Rig()
        val p = r.join()
        noRegen(p)
        r.settings(_.copy(autoHunt = true, autoRandom = true))
        r.run(5000)
        val told = r.notices.count(_.contains("包里没有随机传送卷"))
        r.run(5000)
        val toldOnce = r.notices.count(_.contains("包里没有随机传送卷")) == told
        p.bag(0) = Some(ItemInstance(ItemUid(900L), ItemName("随机传送卷包"), 1, 1))
        r.run(100) // 包裹传到客户端
        r.client.pilot = r.client.pilot.copy(flyPausedUntil = Millis.zero)
        r.run(2500)
        val left = (p.belt.iterator ++ p.bag.iterator).flatten.find(_.name == ItemName("随机传送卷")).map(_.count)
        assertTrue(told == 1, toldOnce, p.cell != Cell(30, 30), left.contains(5))
      },
      test("动摇杆：挂机放下手上的事，松手 1 秒后才接着自动打怪") {
        val r = Rig()
        val p = r.join()
        r.settings(_.copy(autoHunt = true, autoPickup = false))
        val m = r.sturdy(Cell(36, 30))
        r.run(500)
        val hunting = r.chore.foe.contains(m.id)
        // 挂机接近时会跑（#1622），推摇杆时不一定还在出发点，只看是不是往左走了
        val pushedAt = p.cell.x
        r.ctl.stick(Dir.Left, run = false)
        r.run(1000)
        val dropped = r.chore == Chore.Idle && p.cell.x < pushedAt
        r.ctl.stickReleased()
        r.run(500)
        val waiting = r.chore == Chore.Idle
        r.run(1500)
        assertTrue(hunting, dropped, waiting, r.chore.foe.contains(m.id))
      }
    ),
    suite("自动捡物")(
      test("只捡设置里勾了的种类（#1178），总开关关了什么都不捡；金币、药品勾着（旧存档）也不捡（#1762）") {
        val r = Rig()
        val p = r.join()
        r.settings(_.copy(autoPickup = true, pickupKinds = Set(PickupKind.Equip), pickupTiers = PickupTiers.uniform(PickupFloor.All)))
        r.drop("铁剑", Cell(32, 30))
        r.drop("治愈术", Cell(30, 27))
        r.drop("金创药(小量)", Cell(28, 30))
        r.w.dropAt(Cell(30, 33), Loot.Coins(Gold(77)))
        def count(n: String) = (p.bag.iterator ++ p.belt.iterator).flatten.count(_.name == ItemName(n))
        val pots0 = count("金创药(小量)")
        r.run(5000)
        val swords = count("铁剑")
        val onlySword = r.w.groundItems.size == 3
        r.settings(_.copy(autoPickup = false, pickupKinds = PickupKind.values.toSet))
        r.run(5000)
        val masterOff = r.w.groundItems.size == 3
        val g0 = p.gold
        r.settings(_.copy(autoPickup = true))
        r.run(8000)
        val gotBook = count("治愈术") == 1 && r.w.groundItems.size == 2
        val leftGoldPotion = p.gold == g0 && count("金创药(小量)") == pots0
        assertTrue(swords >= 1, onlySword, masterOff, gotBook, leftGoldPotion)
      },
      test("装备按档位：只捡该档及以上，别的职业那行设「不捡」就跳过，书不受影响；「全部」都捡（#1301、#1355、#1485）") {
        val r = Rig()
        // 法师：铁剑、炼狱没有魔法，不算比身上强，只看档位
        val p = r.join(Job.Wizard)
        r.settings(_.copy(autoPickup = true, pickupKinds = PickupKind.values.toSet,
          pickupTiers = PickupTiers(warrior = PickupFloor.Off, wizard = PickupFloor.Zuma)))
        r.drop("铁剑", Cell(32, 30))
        r.drop("炼狱", Cell(28, 30))
        r.drop("阎罗手套", Cell(30, 32)) // 祖玛档、谁都能用
        r.drop("屠龙", Cell(30, 28)) // 赤月档、战士的
        r.drop("治愈术", Cell(31, 31))
        r.run(8000)
        val zuma = List(has(p, "阎罗手套"), !has(p, "屠龙"), has(p, "治愈术"), !has(p, "炼狱"))
        r.settings(_.copy(pickupTiers = PickupTiers.uniform(PickupFloor.All)))
        r.run(8000)
        val all = List(has(p, "炼狱"), has(p, "屠龙"), r.w.groundItems.isEmpty)
        assertTrue(zuma == List.fill(4)(true), all == List.fill(3)(true))
      },
      test("别的职业那行设「不捡」：道士不捡战神盔甲/恶魔长袍/生命项链，照捡本职业和通用的（#1355、#1485）") {
        val r = Rig()
        val p = r.join(Job.Taoist)
        r.settings(_.copy(autoPickup = true, pickupKinds = PickupKind.values.toSet,
          pickupTiers = PickupTiers(PickupFloor.Off, PickupFloor.Off, PickupFloor.Woma)))
        val others = List("战神盔甲(男)", "恶魔长袍(男)", "生命项链")
        val mine   = List("幽灵战衣(男)", "天珠项链", "银蛇", "幽灵手套", "凤天魔甲")
        (others ++ mine).zipWithIndex.foreach((n, i) => r.drop(n, Cell(27 + i % 4 * 2, 28 + i / 4 * 2)))
        r.run(15000)
        val names = p.bag.flatten.map(_.name.value).toSet
        assertTrue(mine.forall(names), !others.exists(names), r.w.groundItems.size == others.size)
      },
      test("按职业分行（#1485）：道士本职业设沃玛、别的职业默认赤月：各按所属职业那行捡，通用的按本职业那行") {
        val r = Rig()
        val p = r.join(Job.Taoist)
        r.settings(_.copy(autoPickup = true, pickupKinds = PickupKind.values.toSet, pickupTiers = PickupTiers().updated(Job.Taoist, PickupFloor.Woma)))
        val picked = List("屠龙", "嗜魂法杖", "银蛇", "幽灵手套") // 战士赤月、法师赤月、道士沃玛、通用沃玛
        val left   = List("炼狱", "骨玉权杖", "战神盔甲(男)")     // 战士沃玛、法师祖玛、战士祖玛：没到赤月
        (picked ++ left).zipWithIndex.foreach((n, i) => r.drop(n, Cell(27 + i % 4 * 2, 28 + i / 4 * 2)))
        r.run(15000)
        val names = p.bag.flatten.map(_.name.value).toSet
        assertTrue(picked.forall(names), !left.exists(names), r.w.groundItems.size == left.size)
      },
      test("比身上强的不再不管档位捡；小极品不管档位、不管勾没勾装备都捡（#1628），门槛按拖动条的点数，拖到不捡就不捡（#1662）") {
        val r = Rig()
        val p = r.join() // 战士，换上木剑（新人自带铁剑，#1310）
        r.w.newItem(ItemName("木剑")).foreach(p.worn(EquipSlot.Weapon) = _)
        r.settings(_.copy(autoPickup = true, pickupKinds = PickupKind.values.toSet - PickupKind.Equip,
          pickupTiers = PickupTiers.uniform(PickupFloor.Redmoon), smallSpecialAt = SpecialFloor.Off))
        def special(n: String, b: ItemBonus, at: Cell): Unit =
          r.w.dropAt(at, Loot.Item(r.w.newItem(ItemName(n)).get.copy(bonus = Some(b))))
        r.drop("铁剑", Cell(32, 30))                                       // 比木剑强，但没到档
        special("青铜剑", ItemBonus(dc = 1, hit = 1), Cell(28, 30))  // 合计 3（准确 1 点算 2，#1656）
        special("青铜头盔", ItemBonus(ac = 2), Cell(30, 32))          // 合计 2：小极品
        special("短剑", ItemBonus(dc = 2, attackSpeed = -1), Cell(30, 28)) // 减速扣分，合计 1
        special("古铜戒指", ItemBonus(ac = 1), Cell(31, 31))           // 合计 1
        special("龙纹剑", ItemBonus(dc = 4), Cell(26, 30))           // 合计 4
        r.run(8000)
        val off = r.w.groundItems.size == 6
        r.settings(_.copy(smallSpecialAt = SpecialFloor.AtLeast(4)))     // 拖到 4：只捡 4 点以上
        r.run(10000)
        val at4 = p.bag.flatten.map(_.name.value).toSet
        r.settings(_.copy(smallSpecialAt = SpecialFloor.AtLeast(2)))     // 拖到 2：2 点的也捡
        r.run(10000)
        val names = p.bag.flatten.map(_.name.value).toSet
        assertTrue(off, at4("龙纹剑"), !at4("青铜剑"), !at4("青铜头盔"),
          names("青铜剑"), names("青铜头盔"), !names("铁剑"), !names("短剑"), !names("古铜戒指"), r.w.groundItems.size == 3)
      },
      test("「特殊」一类（#1715）：勾了就捡，不看原来的类别和档位；没勾就不捡，哪怕勾了原来的类别") {
        val r = Rig()
        val p = r.join()
        val specials = List("麻痹戒指", "超级祝福油", "火龙珠", "沃玛号角", "祖玛头像")
        // 先勾上原来的全部类别、关掉「特殊」：一件不捡；再类别一个不勾、装备档位全不捡、勾上「特殊」：全捡
        r.settings(_.copy(autoPickup = true, pickupKinds = PickupKind.values.toSet, pickupSpecial = false,
          pickupTiers = PickupTiers.uniform(PickupFloor.Off), smallSpecialAt = SpecialFloor.Off))
        specials.zipWithIndex.foreach((n, i) => r.drop(n, Cell(27 + i % 4 * 2, 28 + i / 4 * 2)))
        r.run(8000)
        val none = r.w.groundItems.size == specials.size
        r.settings(_.copy(pickupKinds = Set.empty, pickupSpecial = true))
        r.run(15000)
        // 超级祝福油是卷轴，捡起来先放快捷栏
        val names = (p.bag.flatten ++ p.belt.flatten).map(_.name.value).toSet
        assertTrue(none, specials.forall(names), r.w.groundItems.isEmpty)
      },
      test("走到格子上只捡勾了的种类，同一格叠着的装备、金币留在地上（#1235、#1762）；别人保护期内的不去捡（#1158）") {
        val r = Rig()
        val p = r.join(at = Cell(25, 30))
        r.settings(_.copy(autoPickup = false))
        // 周围 7×7 都铺满金币后，再掉的东西就叠在中心格上
        (1 to 49).foreach(_ => r.w.dropAt(Cell(30, 30), Loot.Coins(Gold(1))))
        r.drop("铁剑", Cell(30, 30))
        r.drop("治愈术", Cell(30, 30))
        def find(n: String) = r.w.groundItems.find(_.loot match
          case Loot.Item(it) => it.name == ItemName(n)
          case _             => false).get
        val sword   = find("铁剑")
        val book    = find("治愈术")
        val stacked = book.cell == sword.cell && r.w.groundItems.count(_.cell == sword.cell) >= 3
        val g0 = p.gold
        r.settings(_.copy(autoPickup = true, pickupKinds = PickupKind.values.toSet - PickupKind.Equip))
        r.run(20000)
        val bookTaken = has(p, "治愈术") && r.w.groundItems.size == 50 && p.gold == g0
        val swordLeft = !has(p, "铁剑")
        // 别人打下来的、还在保护期：看得见但不去捡
        r.w.dropAt(Cell(27, 27), Loot.Item(r.w.newItem(ItemName("治愈术")).get), Some("乙"))
        r.run(5000)
        val books = p.bag.flatten.count(_.name == ItemName("治愈术"))
        assertTrue(stacked, bookTaken, swordLeft, books == 1, r.w.groundItems.size == 51)
      }
    ),
    suite("自动喝药")(
      test("分两档（#1482）：红药线下只喝普通红药、不碰太阳水疗伤药；救急线下先喝回得最多的救急药，喝完还低再喝红药") {
        def setup(hp: Int, rescue: Int = 20): (Rig, Player) =
          val r = Rig()
          val p = r.join(tough = false)
          p.stats = p.stats.copy(maxHp = 1000)
          p.hp = hp
          p.lastRegen = Millis(Long.MaxValue / 2)
          p.belt.indices.foreach(p.belt(_) = None)
          p.bag.indices.foreach(p.bag(_) = None)
          List("金创药(中量)", "强效金创药", "太阳水", "疗伤药", "强效魔法药").zipWithIndex.foreach((n, i) => p.bag(i) = r.w.newItem(ItemName(n)))
          r.settings(_.copy(autoHpPercent = 50, rescueHpPercent = rescue, autoMpPercent = 0))
          r.run(1600)
          (r, p)
        def left(p: Player) = p.bag.flatten.map(_.name.value).toSet
        // 血 40%：只到红药线，喝强效金创药（回得最多的普通药），疗伤药、太阳水留着
        val (_, p1) = setup(400)
        // 血 10%：先喝疗伤药（救急药里回得最多），喝完 21% 已过救急线，还低于红药线就再喝红药
        val (_, p2) = setup(100)
        // 救急关掉（0）：血再少也不喝救急药
        val (_, p3) = setup(100, rescue = 0)
        assertTrue(
          left(p1) == Set("金创药(中量)", "太阳水", "疗伤药", "强效魔法药"),
          left(p2) == Set("金创药(中量)", "太阳水", "强效魔法药"),
          p2.hp >= 300,
          left(p3) == Set("金创药(中量)", "太阳水", "疗伤药", "强效魔法药")
        )
      }
    ),
    suite("持续施法、自动施毒（#1308）")(
      test("持续施法：开着时手放一次灵魂火符就一直放（一直扣符、怪一直掉血）；关着只放一次") {
        def used(on: Boolean): (Int, Boolean) =
          val r = Rig()
          val p = r.join(Job.Taoist, List(13), charm = true)
          r.settings(_.copy(sustainCast = on))
          val m = r.sturdy(Cell(34, 30))
          r.run(100)
          r.castAt(13, m)
          r.run(5000)
          (1000 - charmsLeft(p), m.hp < 100_000)
        val (on, hurtOn)   = used(true)
        val (off, hurtOff) = used(false)
        assertTrue(on >= 4, off == 1, hurtOn, hurtOff)
      },
      test("持续施法：打死就停；走一步就停") {
        val r = Rig()
        val p = r.join(Job.Taoist, List(13), charm = true)
        r.settings(_.copy(sustainCast = true, autoPickup = false))
        p.stats = p.stats.copy(sc = Span(30, 40))
        val chick = r.put("鸡", Cell(34, 30))
        pin(chick)
        r.run(100)
        r.castAt(13, chick)
        r.run(5000)
        val killedThenIdle = chick.dead && r.chore == Chore.Idle
        val m = r.sturdy(Cell(34, 32))
        r.run(100)
        r.castAt(13, m)
        r.run(2000)
        val barraging = r.chore.foe.contains(m.id)
        r.ctl.stick(Dir.Left, run = false)
        r.run(1000)
        r.ctl.stickReleased()
        val left = charmsLeft(p)
        r.run(3000)
        assertTrue(killedThenIdle, barraging, r.chore == Chore.Idle, charmsLeft(p) == left)
      },
      test("持续施法：护身符用完就停，提示原因") {
        val r = Rig()
        val p = r.join(Job.Taoist, List(13))
        p.worn(EquipSlot.BraceletL) = charges(77L, "护身符", 2)
        r.settings(_.copy(sustainCast = true))
        val m = r.sturdy(Cell(34, 30))
        r.run(100)
        r.castAt(13, m)
        r.run(4000)
        assertTrue(p.worn.get(EquipSlot.BraceletL).isEmpty, r.chore == Chore.Idle, r.notices.exists(_.startsWith("持续施法停了")))
      },
      test("自动打怪 + 持续施法：道士站着用灵魂火符把附近的怪打死，不走过去") {
        val r = Rig()
        val p = r.join(Job.Taoist, List(13), charm = true)
        p.stats = p.stats.copy(sc = Span(30, 40))
        r.settings(_.copy(autoHunt = true, sustainCast = true, autoPickup = false))
        val m = r.put("鸡", Cell(35, 30))
        pin(m)
        r.run(6000)
        assertTrue(m.dead, p.cell == Cell(30, 30), charmsLeft(p) < 1000)
      },
      test("自动打怪（智能挂机）：目标在服务端已死、客户端还没看到时放的火符被拒，只放下这只，下一只照样站着放（#1492、#1834）") {
        val r = Rig()
        val p = r.join(Job.Taoist, List(13), charm = true)
        r.settings(_.copy(autoHunt = true, sustainCast = true, autoPickup = false))
        val m1 = r.sturdy(Cell(34, 30))
        val m2 = r.sturdy(Cell(30, 35))
        r.until(3000)(r.chore == Chore.Tactic(m1.id))
        def castsAt(id: ActorId) = r.sent.count { case GameCmd.Cast(_, t, _, _) => t.contains(id); case _ => false }
        val before = castsAt(m1.id)
        // 服务端先打死 m1，消息先不送到客户端：客户端照旧对它放火符
        r.w.vitals.killWithoutReward(m1)
        var t = 0
        while castsAt(m1.id) == before && t < 3000 do
          r.now += 50
          r.ctl.update()
          r.w.tick(Millis(r.now.toLong))
          t += 50
        val castOnDead = castsAt(m1.id) > before
        r.deliver()
        val refused = r.notices.contains("需要选中一个目标")
        r.run(3000)
        assertTrue(
          castOnDead, refused, r.chore == Chore.Tactic(m2.id), p.cell == Cell(30, 30),
          !r.notices.exists(_.startsWith("持续施法停了")), m2.hp < 100_000
        )
      },
      test("自动打怪（智能挂机）：护身符用完（缺东西）才转成走过去普通攻击，不提示（#1492、#1834）") {
        val r = Rig()
        val p = r.join(Job.Taoist, List(13))
        p.worn(EquipSlot.BraceletL) = charges(77L, "护身符", 2)
        r.settings(_.copy(autoHunt = true, autoPickup = false))
        val m = r.sturdy(Cell(34, 30))
        r.run(5000)
        def strikes = r.sent.count { case GameCmd.Attack(_, t) => t.contains(m.id); case _ => false }
        assertTrue(charmsLeft(p) == 0, r.chore == Chore.Tactic(m.id), p.cell != Cell(30, 30), strikes > 0, !r.notices.exists(_.startsWith("持续施法停了")))
      },
      test("持续施法流星火雨：冷却的 10 秒里用火球术补上，不站着干等；冷却好了放回流星火雨（#1770）") {
        val r = Rig()
        val p = r.join(Job.Wizard, List(Skill.MeteorRain.code, Skill.FireBall.code), level = 53)
        r.settings(_.copy(sustainCast = true, autoPickup = false))
        val m = r.sturdy(Cell(34, 30))
        r.run(100)
        def casts(k: Skill) = r.sent.count { case GameCmd.Cast(id, t, _, _) => id == k.id && t.contains(m.id); case _ => false }
        r.castAt(Skill.MeteorRain.code, m)
        r.run(8000)
        val (meteorsEarly, fireballs) = (casts(Skill.MeteorRain), casts(Skill.FireBall))
        r.run(4000)
        assertTrue(
          meteorsEarly == 1, fireballs >= 5, casts(Skill.MeteorRain) == 2, r.chore == Chore.Barrage(m.id, Skill.MeteorRain),
          p.cell == Cell(30, 30), !r.notices.exists(_.startsWith("持续施法停了"))
        )
      },
      test("持续施法流星火雨、没学别的攻击技能：冷却时站着等、不上去砍，冷却好了再放流星火雨（#1770，用户 12-08 14:26）") {
        val r = Rig()
        val p = r.join(Job.Wizard, List(Skill.MeteorRain.code), level = 53)
        r.settings(_.copy(sustainCast = true, autoPickup = false))
        val m = r.sturdy(Cell(34, 30))
        r.run(100)
        def meteors = r.sent.count { case GameCmd.Cast(id, t, _, _) => id == Skill.MeteorRain.id && t.contains(m.id); case _ => false }
        def strikes = r.sent.count { case GameCmd.Attack(_, t) => t.contains(m.id); case _ => false }
        r.castAt(Skill.MeteorRain.code, m)
        r.run(8000)
        val meteorsEarly = meteors
        r.run(4000)
        assertTrue(meteorsEarly == 1, strikes == 0, meteors == 2, p.cell == Cell(30, 30), r.chore == Chore.Barrage(m.id, Skill.MeteorRain))
      },
      test("自动施毒：打怪时目标缺哪种毒补哪种，两种都中了不再下；不勾不下") {
        def poisoned(on: Boolean): (List[StatusKind], Int, Int) =
          val r = Rig()
          val p = r.join(Job.Taoist, List(6, 13), charm = true)
          r.settings(_.copy(autoPoison = on, sustainCast = true))
          val slots = p.bag.indices.filter(p.bag(_).isEmpty).take(2)
          p.bag(slots(0)) = Some(charges(81L, "灰色药粉(少量)", 10))
          p.bag(slots(1)) = Some(charges(82L, "黄色药粉(少量)", 10))
          val m = r.sturdy(Cell(34, 30))
          r.run(100)
          r.castAt(13, m)
          r.run(8000)
          (StatusKind.poisons.filter(m.statuses.has), 10 - p.bag(slots(0)).fold(0)(_.count), 10 - p.bag(slots(1)).fold(0)(_.count))
        val (kinds, green, red) = poisoned(true)
        val (none, g0, r0)      = poisoned(false)
        assertTrue(kinds == StatusKind.poisons, green == 1, red == 1, none.isEmpty, g0 == 0, r0 == 0)
      }
    ),
    suite("智能挂机（#1834：法师道士按 bot-tactics.tsv「挂机」列挑技能）")(
      test("法师：灭天火好了就放，冷却时放雷电，不看持续施法开关、不走过去") {
        val r = Rig()
        val p = r.join(Job.Wizard, List(Skill.Thunder.code, Skill.HeavenFire.code), level = 53)
        r.settings(_.copy(autoHunt = true, autoPickup = false, sustainCast = false))
        val m = r.sturdy(Cell(34, 30))
        r.run(7000)
        val casts = r.sent.collect { case GameCmd.Cast(k, t, _, _) if t.contains(m.id) => k }.toList
        assertTrue(
          casts.headOption.contains(Skill.HeavenFire.id), casts.count(_ == Skill.HeavenFire.id) >= 2, casts.count(_ == Skill.Thunder.id) >= 3,
          p.cell == Cell(30, 30), r.chore == Chore.Tactic(m.id)
        )
      },
      test("法师（#1851 按分挑）：身边 2 格内 3 个不死系放地狱雷光；同样 3 个不是不死系主要打雷电（雷电冷却的空档才补一下地狱雷光）") {
        def storms(name: String): (Int, Int) =
          val r = Rig()
          r.join(Job.Wizard, List(Skill.Thunder.code, Skill.ThunderStorm.code), level = 53)
          r.settings(_.copy(autoHunt = true, autoPickup = false))
          List(Cell(32, 30), Cell(30, 32), Cell(28, 29)).foreach { c =>
            val m = r.put(name, c)
            pin(m)
            r.w.vitals.setMaxHp(m, 100_000)
            m.hp = 100_000
          }
          r.run(4000)
          def n(k: Skill) = r.sent.count { case GameCmd.Cast(id, _, _, _) => id == k.id; case _ => false }
          (n(Skill.ThunderStorm), n(Skill.Thunder))
        val (undeadStorm, _)          = storms("骷髅")
        val (beastStorm, beastThunder) = storms("半兽人")
        assertTrue(undeadStorm >= 3, beastThunder >= 3, beastStorm < beastThunder)
      },
      test("法师：身边 3 个怪就多铺火墙，每次铺在脚下还没火的那只") {
        val r = Rig()
        r.join(Job.Wizard, List(Skill.Thunder.code, Skill.FireWall.code), level = 53)
        r.settings(_.copy(autoHunt = true, autoPickup = false))
        List(Cell(32, 30), Cell(30, 32), Cell(28, 30)).foreach(r.sturdy)
        r.run(5000)
        val walls = r.sent.collect { case GameCmd.Cast(id, _, c, _) if id == Skill.FireWall.id => c }.toList
        assertTrue(walls.distinct.size == 3, walls.size == 3)
      },
      test("法师（#1851 按分挑）：怪挤在一起（3 只）放冰咆哮，单只主要放雷电（雷电冷却的空档补冰咆哮，不干等）") {
        def ices(cells: List[Cell]): (Int, Int) =
          val r = Rig()
          r.join(Job.Wizard, List(Skill.Thunder.code, Skill.IceStorm.code), level = 53)
          r.settings(_.copy(autoHunt = true, autoPickup = false))
          cells.foreach(r.sturdy)
          r.run(4000)
          def n(k: Skill) = r.sent.count { case GameCmd.Cast(id, _, _, _) => id == k.id; case _ => false }
          (n(Skill.IceStorm), n(Skill.Thunder))
        val (packIce, packThunder) = ices(List(Cell(35, 30), Cell(36, 30), Cell(35, 31)))
        val (oneIce, oneThunder)   = ices(List(Cell(35, 30)))
        assertTrue(packIce >= 3, packThunder == 0, oneThunder >= 3, oneIce < oneThunder)
      },
      test("施法距离外的怪（#1854）：12 格内的走到 8 格内就停下放雷电，不贴身；12 格外的不管") {
        def chase(at: Cell): (Player, Monster, Rig) =
          val r = Rig()
          val p = r.join(Job.Wizard, List(Skill.Thunder.code), level = 53)
          r.settings(_.copy(autoHunt = true, autoPickup = false))
          val m = r.sturdy(at)
          r.run(6000)
          (p, m, r)
        def thunders(r: Rig, m: Monster) = r.sent.count { case GameCmd.Cast(id, t, _, _) => id == Skill.Thunder.id && t.contains(m.id); case _ => false }
        val (p, m, r)    = chase(Cell(41, 30))
        val gap          = p.cell.chebyshev(Cell(41, 30)) // 怪后来会自己挪近，按它原来的位置量人停在哪
        val (fp, fm, fr) = chase(Cell(43, 30))
        assertTrue(
          gap <= SpellRules.CastRange, gap >= SpellRules.CastRange - 2, thunders(r, m) >= 3, r.chore == Chore.Tactic(m.id),
          fp.cell == Cell(30, 30), thunders(fr, fm) == 0
        )
      },
      test("施法距离外走不到的怪不发呆（#1854）：要绕远才进得了施法距离的不挑，挑走得到的；走到半路被堵死不站着：没进施法距离就放下换别的，已进了就隔着放（魔法不挡）") {
        def thunders(r: Rig, m: Monster) = r.sent.count { case GameCmd.Cast(id, t, _, _) => id == Skill.Thunder.id && t.contains(m.id); case _ => false }
        def wizard(): (Rig, Player) =
          val r = Rig()
          val p = r.join(Job.Wizard, List(Skill.Thunder.code), level = 53)
          r.settings(_.copy(autoHunt = true, autoPickup = false))
          (r, p)
        // 一开始就要绕远（x=33 一堵 21 人的人墙挡在中间，绕过去远超 6 步）：不挑它，挑同样远、走得到的
        val (r, p) = wizard()
        (20 to 40).foreach(y => r.other(s"墙$y", Cell(33, y)))
        val walled = r.sturdy(Cell(41, 30))
        val open = r.sturdy(Cell(30, 41))
        r.deliver()
        r.run(6000)
        // 走到半路怪被围死：这一步已迈出、走进了 8 格，就隔着围的人放；总之一直在放雷电，不发呆
        val (q, qp) = wizard()
        val first = q.sturdy(Cell(41, 30))
        val other = q.sturdy(Cell(30, 18))
        q.run(400)
        val chasing = q.chore == Chore.Tactic(first.id)
        Dir.values.zipWithIndex.foreach((d, i) => q.other(s"堵$i", first.cell.step(d)))
        q.deliver()
        q.run(6000)
        assertTrue(
          thunders(r, walled) == 0, thunders(r, open) >= 3, r.chore == Chore.Tactic(open.id),
          chasing, thunders(q, first) + thunders(q, other) >= 3
        )
      },
      test("绕路上限（#1854，三个职业一样）：战士隔一堵墙，绕过去比直走多 6 步以内就去砍，绕更远、被围死的不挑也不站墙边") {
        /** 在 x=33 竖一堵人墙（y 从 30-half 到 30+half），怪在墙后 (36,30) */
        def behind(half: Int, walledIn: Boolean = false): (Rig, Player, Monster) =
          val r = Rig()
          val p = r.join(Job.Warrior)
          r.settings(_.copy(autoHunt = true, autoPickup = false))
          (30 - half to 30 + half).foreach(y => r.other(s"墙$y", Cell(33, y)))
          val m = r.sturdy(Cell(36, 30))
          if walledIn then Dir.values.zipWithIndex.foreach((d, i) => r.other(s"围$i", m.cell.step(d)))
          r.deliver()
          r.run(5000)
          (r, p, m)
        def strikes(r: Rig, m: Monster) = r.sent.count { case GameCmd.Attack(_, t) => t.contains(m.id); case _ => false }
        val (near, _, nm)     = behind(half = 2)
        val (far, fp, fm)     = behind(half = 8)
        val (closed, cp, cm)  = behind(half = 0, walledIn = true)
        assertTrue(
          strikes(near, nm) > 0,
          strikes(far, fm) == 0, fp.cell == Cell(30, 30), far.chore == Chore.Idle,
          strikes(closed, cm) == 0, cp.cell == Cell(30, 30), closed.chore == Chore.Idle
        )
      },
      test("范围招不误伤（#1860）：开着全体攻击，怪堆边上站着别的玩家就不放冰咆哮（改放雷电）；和平模式照放") {
        def ices(mode: AttackMode): (Int, Int) =
          val r = Rig()
          val p = r.join(Job.Wizard, List(Skill.Thunder.code, Skill.IceStorm.code), level = 53)
          p.attackMode = mode
          r.settings(_.copy(autoHunt = false, autoPickup = false))
          // 原地不动的食人花（挨了打也不挣开走过来），打不死
          List(Cell(35, 30), Cell(36, 30), Cell(35, 31)).foreach { c =>
            val m = r.put("食人花", c)
            r.w.vitals.setMaxHp(m, 100_000)
            m.hp = 100_000
          }
          val by = r.other("路人", Cell(36, 31))
          by.stats = by.stats.copy(maxHp = 100_000)
          by.hp = 100_000
          // 路人、攻击模式都传到页面上了再开挂机
          r.run(300)
          r.settings(_.copy(autoHunt = true))
          r.run(4000)
          def n(k: Skill) = r.sent.count { case GameCmd.Cast(id, _, _, _) => id == k.id; case _ => false }
          (n(Skill.IceStorm), n(Skill.Thunder))
        val (allIce, allThunder) = ices(AttackMode.All)
        val (peaceIce, _)        = ices(AttackMode.Peace)
        assertTrue(allIce == 0, allThunder >= 3, peaceIce >= 3)
      },
      test("咬住正在打的那只（#1860）：两只一样的怪都在施法距离内，雷电只打正在打的那只，不来回切") {
        val r  = Rig()
        r.join(Job.Wizard, List(Skill.Thunder.code), level = 53)
        r.settings(_.copy(autoHunt = true, autoPickup = false))
        val one = r.sturdy(Cell(36, 30))
        val two = r.sturdy(Cell(30, 36))
        r.run(5000)
        def thunders(m: Monster) = r.sent.count { case GameCmd.Cast(id, t, _, _) => id == Skill.Thunder.id && t.contains(m.id); case _ => false }
        val (held, other) = if r.chore == Chore.Tactic(one.id) then (one, two) else (two, one)
        assertTrue(r.chore == Chore.Tactic(held.id), thunders(held) >= 3, thunders(other) == 0)
      },
      test("还手只瞄打我的那个（#1860）：被人机强盗打，身边有更近的小怪也照样打强盗") {
        val r = Rig()
        r.join(Job.Wizard, List(Skill.Thunder.code), level = 53)
        r.settings(_.copy(autoHunt = true, autoPickup = false))
        val d = CharacterData.newbie(catalog, "强盗", Job.Warrior, Sex.Male, UidSource.counter(626262)).copy(place = Place(r.w.mapId, Cell(36, 30)), level = 40)
        val b = r.w.roster.place(d, Carried()) { (id, cell) =>
          val b = Bot(id, d.name, d.job, d.sex, d.hair, cell, d.dir, r.w.now)
          b.rank = Some("试炼祖玛")
          b
        }
        b.stats = b.stats.copy(maxHp = 1_000_000)
        b.hp = 1_000_000
        b.statuses.put(Status.Seized, Millis(Long.MaxValue / 2))
        b.arrivedAt = Millis(-Pk.ArrivalGraceMs)
        b.lastRegen = Millis(Long.MaxValue / 2)
        val small = r.sturdy(Cell(32, 30))
        r.deliver()
        def thunders(a: Actor) = r.sent.count { case GameCmd.Cast(id, t, _, _) => id == Skill.Thunder.id && t.contains(a.id); case _ => false }
        // 先打着小怪，挨了强盗一下就改打强盗（已发出去的那一下不算）
        r.run(1500)
        val before = (r.chore == Chore.Tactic(small.id), thunders(small))
        r.w.vitals.strike(Some(b), r.player, Blow(Defence.Pierce, 10)): Unit
        r.run(4000)
        assertTrue(before._1, r.chore == Chore.Tactic(b.id), thunders(b) >= 3, thunders(small) <= before._2 + 1)
      },
      test("走近途中挨了别的怪的打先回头打它；施法距离里有能打的就先就地打（#1860）") {
        val r = Rig()
        val p = r.join(Job.Wizard, List(Skill.Thunder.code), level = 53)
        r.settings(_.copy(autoHunt = true, autoPickup = false))
        val far = r.sturdy(Cell(41, 30))
        r.run(300)
        val chasing = r.chore == Chore.Tactic(far.id)
        val biter   = r.sturdy(Cell(29, 30))
        r.deliver()
        r.w.vitals.strike(Some(biter), p, Blow(Defence.Pierce, 10)): Unit
        r.run(3000)
        def thunders(m: Monster) = r.sent.count { case GameCmd.Cast(id, t, _, _) => id == Skill.Thunder.id && t.contains(m.id); case _ => false }
        assertTrue(chasing, r.chore == Chore.Tactic(biter.id), thunders(biter) >= 2)
      },
      test("低级法师只会火球术：站着放火球，不上去砍") {
        val r = Rig()
        val p = r.join(Job.Wizard, List(Skill.FireBall.code), level = 10)
        r.settings(_.copy(autoHunt = true, autoPickup = false))
        val m = r.sturdy(Cell(34, 30))
        r.run(4000)
        def balls = r.sent.count { case GameCmd.Cast(id, t, _, _) => id == Skill.FireBall.id && t.contains(m.id); case _ => false }
        def strikes = r.sent.count { case GameCmd.Attack(_, t) => t.contains(m.id); case _ => false }
        assertTrue(balls >= 3, strikes == 0, p.cell == Cell(30, 30))
      },
      test("法师没蓝：走过去普通攻击（照以前的挂机），有蓝了再放技能") {
        val r = Rig()
        val p = r.join(Job.Wizard, List(Skill.Thunder.code), level = 53)
        noRegen(p)
        p.mp = 0
        r.settings(_.copy(autoHunt = true, autoPickup = false))
        val m = r.sturdy(Cell(34, 30))
        r.run(4000)
        def strikes = r.sent.count { case GameCmd.Attack(_, t) => t.contains(m.id); case _ => false }
        def thunders = r.sent.count { case GameCmd.Cast(id, _, _, _) => id == Skill.Thunder.id; case _ => false }
        val (struck, moved, before) = (strikes, p.cell != Cell(30, 30), thunders)
        p.mp = 100_000
        r.run(2000)
        assertTrue(struck > 0, moved, before == 0, thunders > 0)
      },
      test("道士：目标没毒先下毒，毒上了放火符；战士照旧走过去砍") {
        val r = Rig()
        val p = r.join(Job.Taoist, List(Skill.Poisoning.code, Skill.SoulFireBall.code), charm = true)
        r.settings(_.copy(autoHunt = true, autoPickup = false, autoPoison = false))
        val slot = p.bag.indices.find(p.bag(_).isEmpty).get
        p.bag(slot) = Some(charges(81L, "灰色药粉(少量)", 10))
        val m = r.sturdy(Cell(34, 30))
        r.run(5000)
        val casts = r.sent.collect { case GameCmd.Cast(k, t, _, _) if t.contains(m.id) => k }.toList
        val w = Rig()
        w.join(Job.Warrior)
        w.settings(_.copy(autoHunt = true, autoPickup = false))
        val m2 = w.sturdy(Cell(34, 30))
        w.run(3000)
        assertTrue(
          casts.headOption.contains(Skill.Poisoning.id), casts.count(_ == Skill.Poisoning.id) == 1, casts.count(_ == Skill.SoulFireBall.id) >= 3,
          p.cell == Cell(30, 30), w.chore == Chore.Hunt(m2.id), m2.hp < 100_000
        )
      },
      test("走不到的怪不站桩（#1839）：道士只会下毒、法师蓝耗光，施法范围内那只被围住走不到，就换走得到的那只去砍") {
        /** 近处 4 格一只被别的玩家围住（走不到身边），远处 6 格一只走得到 */
        def field(r: Rig): (Monster, Monster) =
          val walled = r.sturdy(Cell(34, 30))
          Dir.values.zipWithIndex.foreach((d, i) => r.other(s"围$i", walled.cell.step(d)))
          val open = r.sturdy(Cell(30, 36))
          r.deliver()
          (walled, open)
        def strikes(r: Rig, m: Monster) = r.sent.count { case GameCmd.Attack(_, t) => t.contains(m.id); case _ => false }
        // 道士：下毒不算远程打法，挑怪按走不走得到算
        val t = Rig()
        val tp = t.join(Job.Taoist, List(Skill.Poisoning.code), charm = true)
        val slot = tp.bag.indices.find(tp.bag(_).isEmpty).get
        tp.bag(slot) = Some(charges(81L, "灰色药粉(少量)", 10))
        t.settings(_.copy(autoHunt = true, autoPickup = false, autoPoison = false))
        val (tw, to) = field(t)
        t.run(6000)
        // 法师：先站着对近处那只放雷电，蓝耗光后放下它、换走得到的那只
        val w = Rig()
        val wp = w.join(Job.Wizard, List(Skill.Thunder.code), level = 53)
        noRegen(wp)
        w.settings(_.copy(autoHunt = true, autoPickup = false))
        val (ww, wo) = field(w)
        w.run(1500)
        val zapped = ww.hp < 100_000
        wp.mp = 0
        w.run(6000)
        assertTrue(
          t.chore == Chore.Tactic(to.id), strikes(t, to) > 0, strikes(t, tw) == 0,
          zapped, w.chore == Chore.Tactic(wo.id), strikes(w, wo) > 0
        )
      }
    ),
    suite("接近目标能跑就跑（#1622）")(
      // 怪在各个方向（正前、斜、折线）6–7 格外：一路跑过去，最多最后一两下走，服务端不拉回
      test("玩家锁定怪按攻击：跑过去打，不一格一格走") {
        val bad = approachCases.flatMap { off =>
          val r = Rig()
          r.join()
          r.settings(_.copy(autoHunt = false, autoPickup = false))
          val m = r.sturdy(Cell(30 + off._1, 30 + off._2))
          r.run(100)
          r.client.locked = Some(m.id)
          r.ctl.attack()
          approachVerdict(r, m, off)
        }
        assertTrue(bad.isEmpty)
      },
      test("挂机自动打怪：跑过去打，不一格一格走") {
        val bad = approachCases.flatMap { off =>
          val r = Rig()
          r.join()
          r.settings(_.copy(autoHunt = true, autoPickup = false))
          val m = r.sturdy(Cell(30 + off._1, 30 + off._2))
          approachVerdict(r, m, off)
        }
        assertTrue(bad.isEmpty)
      }
    ),
    suite("服务端只执行")(
      test("服务端不再自己打怪：开着自动打怪但没有客户端在跑，人一动不动") {
        val r = Rig()
        val p = r.join()
        r.settings(_.copy(autoHunt = true))
        val m = r.put("鸡", Cell(32, 30))
        pin(m)
        (0 until 100).foreach(_ => r.w.tick(r.w.now + 50))
        assertTrue(p.cell == Cell(30, 30), m.hp == m.maxHp)
      }
    ),
    suite("施法和走位（#1525）")(
      test("一直走、在一步的任何时刻按技能：都等这一步走完就放出来（以前前半步按的被服务端丢掉、人还白站 0.8 秒），放完接着走") {
        val results = (0 until Pace.WalkMs by 50).map { off =>
          val r = Rig()
          val p = r.join(Job.Wizard, List(1))
          val m = r.sturdy(Cell(34, 28))
          r.run(500)
          r.ctl.stick(Dir.Up, run = false)
          r.until(3000)(p.action.kind == ActKind.Walk)
          r.run(Pace.WalkMs + off)
          val mp0  = p.mp
          val from = p.cell
          r.castAt(1, m)
          val cast  = r.until(2000)(p.mp < mp0)
          val moved = cast + r.until(2000)(p.cell != from)
          (cast, moved)
        }
        assertTrue(results.forall((cast, moved) => cast <= Pace.WalkMs && moved - cast <= Pace.SpellAnimMs + 50))
      },
      test("站着放火球、马上推摇杆：施法动作做完（0.6 秒）就迈步；连按火球仍是 0.8 秒一个") {
        val r = Rig()
        val p = r.join(Job.Wizard, List(1))
        val m = r.sturdy(Cell(34, 30))
        r.run(500)
        r.castAt(1, m)
        r.ctl.stick(Dir.Left, run = true)
        val step = r.until(3000)(p.cell != Cell(30, 30))
        r.ctl.stickReleased()
        r.run(2000)
        // 一直按着火球（每帧都按）：放出来的间隔不少于施法间隔
        val mp0 = p.mp
        val casts = (0 until 80).count { _ =>
          val before = p.mp
          r.castAt(1, m)
          r.run(50)
          p.mp < before
        }
        assertTrue(step <= Pace.SpellAnimMs + 50, casts >= 4, casts <= 4000 / Pace.SpellIntervalMs + 1, p.mp < mp0)
      },
      test("按住技能键（浏览器连发）：空着就放、照施法间隔连放；松手后不再多放一下（#1558）") {
        val r = Rig()
        val p = r.join(Job.Wizard, List(1))
        val m = r.sturdy(Cell(34, 30))
        r.run(500)
        r.castAt(1, m)
        // 按住 2 秒，连发每 50 毫秒一次
        val casts = (0 until 40).count { _ =>
          val before = p.mp
          r.ctl.castSkill(SkillId(1), press = KeyPress.Repeat)
          r.run(50)
          p.mp < before
        }
        assertTrue(casts >= 2000 / Pace.SpellIntervalMs - 1, castsWithin(r, p, 2000) == 0)
      },
      test("施法间隔里又按一下技能、马上推摇杆跑开：这一下作罢，不会跑一步又回头放（#1558）") {
        val r = Rig()
        val p = r.join(Job.Wizard, List(1))
        val m = r.sturdy(Cell(34, 30))
        r.run(500)
        val mp0 = p.mp
        r.castAt(1, m)
        r.run(500)
        val mp1 = p.mp
        r.castAt(1, m)
        r.ctl.stick(Dir.Left, run = true)
        assertTrue(mp1 < mp0, castsWithin(r, p, 1500) == 0, p.cell.x < 30)
      }
    )
  )
