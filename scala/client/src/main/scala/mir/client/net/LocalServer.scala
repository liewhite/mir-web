package mir.client.net

import mir.client.assets.Assets
import mir.core.*
import mir.data.Catalog
import mir.protocol.*
import mir.rules.Rng
import mir.terrain.Terrain
import mir.world.*
import org.scalajs.dom
import org.scalajs.macrotaskexecutor.MacrotaskExecutor.Implicits.*
import zio.json.*

import scala.collection.mutable
import scala.concurrent.Future
import scala.scalajs.js.typedarray.Int8Array

/**
 * 开发用的本地服务端（页面地址带 ?local）：在浏览器里直接跑共用的世界（mir.world.World），说和真服务端同一套协议，
 * 服务端没好或不想连线时也能验证客户端。指令和消息都过一遍 JSON 编解码，和走网络时一样。
 * 只有一个本地角色，不存档（刷新就没了）；换图时按需建目的地图的世界。
 */
final class LocalServer(catalog: Catalog, assets: Assets, listener: LinkEvent => Unit) extends Transport:
  import LocalServer.*

  private val worlds = mutable.HashMap.empty[MapId, Future[World]]
  private val uids   = UidSource.counter(1)
  private val rng    = Rng.seeded(System.currentTimeMillis())
  private var chars  = Vector.empty[(CharSummary, CharacterData)]
  /** 自己在哪张图、对象编号 */
  private var here   = Option.empty[(World, ActorId)]
  private var timer  = Option.empty[Int]

  // 和真服务端一样：连上后先告诉客户端登录的是谁
  dom.window.setTimeout(
    () =>
      listener(LinkEvent.Up)
      deliver(ServerMsg.loggedIn("本地", Release.of("")))
    ,
    0
  ): Unit

  private def clock: Millis = Millis(math.round(dom.window.performance.now()))

  def send(cmd: ClientCmd): Unit =
    // 过一遍编解码：和真服务端收到的一样
    val json = SessionCmd.clientCmd.encoder.encodeJson(cmd, None).toString
    SessionCmd.clientCmd.decoder.decodeJson(json) match
      case Left(err)            => dom.console.error("指令编码有误", err, json)
      case Right(s: SessionCmd) => session(s)
      case Right(g: GameCmd)    => here.foreach((w, id) => w.handle(id, g))
      case Right(s: SocialCmd)  => social(s)

  def close(): Unit = timer.foreach(dom.window.clearInterval)

  private def deliver(m: ServerMsg): Unit =
    m.toJson.fromJson[ServerMsg] match
      case Right(back) => listener(LinkEvent.Received(back))
      case Left(err)   => dom.console.error("消息编码有误", err)

  private def session(c: SessionCmd): Unit = c match
    case SessionCmd.Login(account, _) => deliver(ServerMsg.loggedIn(account, Release.of("")))
    case SessionCmd.ListChars         => deliver(ServerMsg.CharList(chars.map(_._1).toList))
    case SessionCmd.CreateChar(name, job, sex) =>
      val id = CharId(chars.size + 1L)
      val base = CharacterData.newbie(catalog, name, job, sex, uids)
      val strong = if hero then heroOf(base) else base
      val mined  = if miner then minerOf(strong) else strong
      val geared = if gear180 then gear180Of(mined) else mined
      val worn   = if wornOut then wornOutOf(geared) else geared
      val tried  = if trial then trialOf(worn) else worn
      val guilded = if guildKit then guildKitOf(tried) else tried
      val tailored = if tailor then tailorOf(guilded) else guilded
      val hiring = if hireKit then hireKitOf(tailored) else tailored
      val dragon = if dragonKit then dragonKitOf(hiring) else hiring
      val carded = if pokerOn then pokerOf(dragon) else dragon
      val market = if exchangeKit then exchangeKitOf(carded) else carded
      val data   = startAt.fold(market)(p => market.copy(place = p))
      chars :+= CharSummary(id, name, job, sex, data.level) -> data
      deliver(ServerMsg.CharList(chars.map(_._1).toList))
    case SessionCmd.DeleteChar(id) =>
      chars = chars.filterNot(_._1.id == id)
      deliver(ServerMsg.CharList(chars.map(_._1).toList))
    case SessionCmd.EnterGame(id) =>
      chars.find(_._1.id == id) match
        case None => deliver(ServerMsg.Refused("没有这个角色"))
        case Some((_, data)) =>
          here.flatMap((w, me) => w.leave(me)).foreach(d => chars = chars.map(c => if c._1.id == id then c._1 -> d else c))
          here = None
          enter(chars.find(_._1.id == id).fold(data)(_._2), Carried())
    case SessionCmd.Ping(ms) => deliver(ServerMsg.Pong(ms, clock))
    case SessionCmd.Reloading => () // 本地服务端跟着页面一起刷新，没有要留的
    case SessionCmd.Loaded(_, _) => () // 只给线上记日志
    case SessionCmd.Net(_, _)    => () // 只给线上记日志

  /** 本机只有一个角色：组队、私聊、好友、行会照同一套规则跑（别人总是「不在线」、查无此人），换图不变。 */
  private val society = mir.social.Social()

  private def social(s: SocialCmd): Unit = for
    (w, id) <- here
    p       <- w.player(id)
  do
    val find = (n: String) => Option.when(n.equalsIgnoreCase(p.charName))(mir.social.Seen(p.charName, !p.isDead))
    society.handle(p.charName, s, mir.social.Directory.onlineOnly(find)).filter(_.to == p.charName).foreach(l => deliver(l.msg))

  /** 地址带 at=图,x,y（如 `?local&at=H006,83,27`，#1322，本机看某张图某处用）：新建的角色就出生在那里；写错了照常出生。 */
  private def startAt: Option[Place] =
    Option(new dom.URLSearchParams(dom.window.location.search).get("at")).map(_.split(',')).collect {
      case Array(m, x, y) if x.toIntOption.isDefined && y.toIntOption.isDefined => Place(MapId(m), Cell(x.toInt, y.toInt))
    }

  /** 地址带 &hero：新建的角色 40 级、学会本职业全部技能（3 级，前 8 个按 F1–F8）、左手镯戴护身符、包裹里放灰黄药粉（本机看技能效果用）。 */
  private def hero: Boolean = dom.window.location.search.contains("hero")

  private def heroOf(d: CharacterData): CharacterData =
    val skills = catalog.skills.filter(_.job == d.job).zipWithIndex.map { (s, i) =>
      mir.model.LearnedSkill(s.id, 3, 0, Option.when(i < 8)(i + 1))
    }
    val charm = catalog.item(ItemName("护身符")).map(it => mir.model.ItemInstance(uids.next(), it.name, 100_000, 100_000))
    val powders = List("灰色药粉(大量)", "黄色药粉(大量)").flatMap(n => catalog.item(ItemName(n))).map(it => mir.model.ItemInstance(uids.next(), it.name, 100_000, 100_000))
    val free    = d.bag.indices.filter(d.bag(_).isEmpty)
    val bag     = free.zip(powders).foldLeft(d.bag)((b, p) => b.updated(p._1, Some(p._2)))
    d.copy(level = 40, hp = Hp(99_999), mp = Mp(99_999), skills = skills.toList, bag = bag, worn = d.worn ++ charm.map(mir.model.EquipSlot.BraceletL -> _))

  /**
   * 地址带 &miner（#1286，本机看挖矿、铁匠强化用）：新建的角色包裹里放鹤嘴锄、炼狱、几块不同纯度的黑铁矿石、
   * 力量戒指和绿色项链，50 万金币（强化一次 10 万起）。
   */
  private def miner: Boolean = dom.window.location.search.contains("miner")

  private def minerOf(d: CharacterData): CharacterData =
    def one(n: String, dura: Option[Int] = None) =
      catalog.item(ItemName(n)).map(it => mir.model.ItemInstance.fresh(uids.next(), it)).map(i => dura.fold(i)(x => i.copy(dura = x)))
    val kit = List(one("鹤嘴锄"), one("炼狱"), one("力量戒指"), one("绿色项链")) ++
      List(17000, 15000, 12000, 9000).map(p => one("黑铁矿石", Some(p)))
    val free = d.bag.indices.filter(d.bag(_).isEmpty)
    d.copy(gold = Gold(500_000), bag = free.zip(kit.flatten).foldLeft(d.bag)((b, p) => b.updated(p._1, Some(p._2))))

  /**
   * 地址带 &gear180（#1312，本机看 1.80 新装备的图标、外观、说明用）：新建的角色 60 级，穿本职业的雷霆/烈焰/光芒整套和终极武器、
   * 本职业的四档勋章（#1332），包裹里放三职业其余 1.80 装备和勋章（放得下的部分）。
   */
  private def gear180: Boolean = dom.window.location.search.contains("gear180")

  private def gear180Of(d: CharacterData): CharacterData =
    import mir.model.{EquipSlot, Job, Sex}
    def one(n: String) = catalog.item(ItemName(n)).map(it => mir.model.ItemInstance.fresh(uids.next(), it))
    val (set, weapon, medal) = d.job match
      case Job.Warrior => ("雷霆", "开天", "荣誉勋章43号")
      case Job.Wizard  => ("烈焰", "镇天", "荣誉勋章44号")
      case Job.Taoist  => ("光芒", "玄天", "荣誉勋章45号")
    val armor = (d.job, d.sex) match
      case (Job.Warrior, Sex.Male) => "雷霆战甲(男)"
      case (Job.Warrior, _)        => "雷霆战甲(女)"
      case (Job.Wizard, Sex.Male)  => "烈焰魔衣(男)"
      case (Job.Wizard, _)         => "烈焰魔衣(女)"
      case (Job.Taoist, Sex.Male)  => "光芒道袍(男)"
      case (Job.Taoist, _)         => "光芒道袍(女)"
    val gear = catalog.items.filter(it => it.id >= 2000).map(_.name.value)
    val worn = List(EquipSlot.Dress -> armor, EquipSlot.Weapon -> weapon, EquipSlot.Medal -> medal) ++
      gear.filter(n => n.startsWith(set)).flatMap { n =>
        catalog.item(ItemName(n)).map(_.kind).collect { case mir.data.ItemKind.Equip(s :: _, _) => s -> n }
      }.filterNot((s, _) => s == EquipSlot.Dress)
    val wornMap = worn.flatMap((s, n) => one(n).map(s -> _)).toMap
    val rest    = gear.filterNot(n => worn.exists(_._2 == n)).flatMap(one)
    val free    = d.bag.indices.filter(d.bag(_).isEmpty)
    d.copy(level = 60, bag = free.zip(rest).foldLeft(d.bag)((b, p) => b.updated(p._1, Some(p._2))), worn = d.worn ++ wornMap)

  /**
   * 地址带 &wornout（#1411，本机看修理用）：新建的角色手拿持久磨光的炼狱、包裹里放一把磨到 20/32 的裁决之杖，10 万金币。
   * 配 `at=0159,5,11` 生在铁匠铺老板（会特殊修理）身边。
   */
  private def wornOut: Boolean = dom.window.location.search.contains("wornout")

  private def wornOutOf(d: CharacterData): CharacterData =
    def one(n: String, dura: Int) = catalog.item(ItemName(n)).map(it => mir.model.ItemInstance.fresh(uids.next(), it).copy(dura = dura))
    val free = d.bag.indices.filter(d.bag(_).isEmpty)
    d.copy(
      gold = Gold(100_000),
      worn = d.worn ++ one("炼狱", 0).map(mir.model.EquipSlot.Weapon -> _),
      bag = free.zip(one("裁决之杖", 20_000).toList).foldLeft(d.bag)((b, p) => b.updated(p._1, Some(p._2)))
    )

  /**
   * 地址带 &trial（#1515，本机看试炼房用）：新建的角色 45 级、生在盟重试炼使者身边，包裹里放 5 件祖玛档武器衣服首饰和祝福油、超级祝福油各一瓶，
   * 160 万金币（配 &gear180 能打得过）。
   */
  private def trial: Boolean = dom.window.location.search.contains("trial")

  private def trialOf(d: CharacterData): CharacterData =
    def one(n: String) = catalog.item(ItemName(n)).map(it => mir.model.ItemInstance.fresh(uids.next(), it))
    val kit  = List("绿色项链", "骑士手镯", "裁决之杖", "力量戒指", "战神盔甲(男)", "祝福油", "超级祝福油").flatMap(one)
    val free = d.bag.indices.filter(d.bag(_).isEmpty)
    val npc  = catalog.data.merchants.find(_.service == mir.data.MerchantService.Trial)
    d.copy(
      level = math.max(d.level, 45),
      gold = Gold(1_600_000),
      bag = free.zip(kit).foldLeft(d.bag)((b, p) => b.updated(p._1, Some(p._2))),
      place = npc.fold(d.place)(m => Place(m.map, m.at.step(mir.core.Dir.Down)))
    )

  /**
   * 地址带 &guildkit（#1603，本机看建行会、行会窗口用）：新建的角色生在盟重行会管理员身边，包裹里放建会物品，金币够建会。
   * 本机只有自己：能建会、改公告职位、看行会窗口，别人都不在线。
   */
  private def guildKit: Boolean = dom.window.location.search.contains("guildkit")

  private def guildKitOf(d: CharacterData): CharacterData =
    val horn = catalog.item(ItemName(mir.rules.GuildRules.foundItem)).map(it => mir.model.ItemInstance.fresh(uids.next(), it))
    val free = d.bag.indices.filter(d.bag(_).isEmpty)
    val npc  = catalog.data.merchants.find(_.service == mir.data.MerchantService.Guild)
    d.copy(
      gold = Gold(mir.rules.GuildRules.foundGold + mir.rules.GuildRules.warGold),
      bag = free.zip(horn.toList).foldLeft(d.bag)((b, p) => b.updated(p._1, Some(p._2))),
      place = npc.fold(d.place)(m => Place(m.map, m.at.step(mir.core.Dir.Down)))
    )

  /**
   * 地址带 &hirekit（#1712，本机看雇佣兵用）：新建的角色生在盟重雇佣兵头领身边，2 亿金币（雇得起 3 个星王）。
   */
  private def hireKit: Boolean = dom.window.location.search.contains("hirekit")

  private def hireKitOf(d: CharacterData): CharacterData =
    val npc = catalog.data.merchants.find(_.service == mir.data.MerchantService.Hire)
    d.copy(gold = Gold(200_000_000), place = npc.fold(d.place)(m => Place(m.map, m.at.step(mir.core.Dir.Down))))

  /**
   * 地址带 &exchangekit（#1776，本机看交易所用）：新建的角色生在盟重交易所身边，1000 万金币，包裹里放一把带极品的炼狱、一叠强效金创药好挂卖；
   * 交易所里先有几单路人挂的。
   */
  private def exchangeKit: Boolean = dom.window.location.search.contains("exchangekit")

  private def exchangeKitOf(d: CharacterData): CharacterData =
    val npc  = catalog.data.merchants.find(m => m.service == mir.data.MerchantService.Exchange && m.map.value == "3")
    val sword = catalog.item(ItemName("炼狱")).map(it => mir.model.ItemInstance.fresh(uids.next(), it).copy(bonus = Some(mir.model.ItemBonus(dc = 2, luck = 1))))
    val pots  = catalog.item(ItemName("强效金创药")).map(it => mir.model.ItemInstance.fresh(uids.next(), it).copy(count = 50))
    val free  = d.bag.indices.filter(d.bag(_).isEmpty)
    d.copy(
      gold = Gold(10_000_000),
      bag = free.zip(sword.toList ++ pots.toList).foldLeft(d.bag)((b, p) => b.updated(p._1, Some(p._2))),
      place = npc.fold(d.place)(m => Place(m.map, m.at.step(mir.core.Dir.Down)))
    )

  /**
   * 地址带 &dragonkit（#1759，本机看火龙神殿用）：新建的角色 55 级、生在盟重火龙将军身边，包裹里放 7 颗龙魂（换龙炎之刃）和火龙神掉的三灵器各一件，金币够进一次神殿。
   */
  private def dragonKit: Boolean = dom.window.location.search.contains("dragonkit")

  private def dragonKitOf(d: CharacterData): CharacterData =
    val npc   = catalog.data.merchants.find(m => mir.rules.ManorRules.venueOf(m.name).exists(_.map.value == "D2083"))
    val venue = npc.flatMap(m => mir.rules.ManorRules.venueOf(m.name))
    val soul  = mir.rules.Barter.offers(npc.fold("")(_.name)).headOption.toList.flatMap(o => catalog.item(o.give).toList.flatMap(it => List.fill(o.count)(mir.model.ItemInstance.fresh(uids.next(), it))))
    // 神殿里的怪掉的装备各一件（看拿在手上的样子）
    val drops = mir.tuning.Tuning.current.drops
    val loot  = venue.toList.flatMap(v => mir.tuning.Tuning.current.spawns.on(v.map).map(_.monster).distinct.flatMap(drops.on(_, v.map))).map(_.item).distinct
      .flatMap(catalog.item).filter(_.kind.isInstanceOf[mir.data.ItemKind.Equip]).map(it => mir.model.ItemInstance.fresh(uids.next(), it))
    val free  = d.bag.indices.filter(d.bag(_).isEmpty)
    d.copy(
      level = math.max(d.level, venue.fold(d.level)(_.minLevel) + 5),
      gold = venue.fold(d.gold)(v => Gold(v.fee.value + 100_000)),
      bag = free.zip(soul ++ loot).foldLeft(d.bag)((b, p) => b.updated(p._1, Some(p._2))),
      place = npc.fold(d.place)(m => Place(m.map, m.at.step(mir.core.Dir.Down)))
    )

  /**
   * 地址带 &tailor（#1703，本机看裁缝铺换性别用）：新建的角色生在第一家裁缝铺身边，包裹里放一件带极品、持久磨过的天魔神甲、
   * 一件凤天魔甲、一件不能换的战神盔甲，600 万金币（换得起一件凤天、换不起两件）。
   */
  private def tailor: Boolean = dom.window.location.search.contains("tailor")

  private def tailorOf(d: CharacterData): CharacterData =
    def one(n: String) = catalog.item(ItemName(n)).map(it => mir.model.ItemInstance.fresh(uids.next(), it))
    val worn = one("天魔神甲").map(i => i.copy(dura = i.duraMax / 2, bonus = Some(mir.model.ItemBonus(ac = 2))))
    val kit  = (worn :: List("凤天魔甲", "战神盔甲(男)").map(one)).flatten
    val free = d.bag.indices.filter(d.bag(_).isEmpty)
    val npc  = catalog.data.merchants.find(mir.rules.DressSwap.offeredBy)
    d.copy(
      gold = Gold(6_000_000),
      bag = free.zip(kit).foldLeft(d.bag)((b, p) => b.updated(p._1, Some(p._2))),
      place = npc.fold(d.place)(m => Place(m.map, m.at.step(mir.core.Dir.Down)))
    )

  private def enter(data: CharacterData, carried: Carried): Unit =
    world(data.place.map).recoverWith(_ => world(CharacterData.start.map)).foreach { w =>
      val place = if w.mapId == data.place.map then data.place else CharacterData.start
      here = Some(w -> w.join(data.copy(place = place), carried))
      if pokerOn then
        val npc = catalog.data.merchants.filter(m => m.service == mir.data.MerchantService.Poker && m.map == w.mapId).flatMap(m => w.occupant(m.at).map(m.at -> _.id)).headOption
        npc.foreach { (at, nid) =>
          gamblers = PokerFriends.zipWithIndex.map { (name, i) =>
            val d  = CharacterData.newbie(catalog, name, mir.model.Job.values(i % 3), mir.model.Sex.Female, uids)
            val id = w.join(d.copy(gold = Gold(1_000_000), place = Place(w.mapId, at.step(mir.core.Dir.Left).step(mir.core.Dir.Down))))
            w.handle(id, GameCmd.PokerSit(nid, mir.tuning.Tuning.current.poker.stakes.head.name, mir.tuning.Tuning.current.poker.stakes.head.maxBuyIn))
            id
          }.toList
        }
      if buddyOn then
        buddy = Some(w.join(CharacterData.newbie(catalog, BuddyName, mir.model.Job.Taoist, mir.model.Sex.Female, uids).copy(place = Place(w.mapId, place.cell))))
      society.online(data.name, data.social).foreach(l => deliver(l.msg))
      if timer.isEmpty then timer = Some(dom.window.setInterval(() => tick(), TickMs))
    }

  /** 本机的交易所（#1776，同服务端：各图共用一份；本机只有自己，挂了只能自己撤回）；带 &exchangekit 时先放几单「路人」挂的，好看购买页 */
  private lazy val exchange =
    val b = mir.social.ExchangeBoard()
    if exchangeKit then
      val until = Millis(clock.value + mir.rules.ExchangeRules.lotMs)
      List(("路人甲", "炼狱", 1, 800_000), ("路人乙", "金创药(中量)", 30, 9_000), ("路人甲", "骑士手镯", 1, 1_200_000), ("路人丙", "魔法药(中量)", 20, 6_000),
        ("路人乙", "祝福油", 3, 300_000), ("路人丙", "裁决之杖", 1, 5_000_000), ("路人甲", "雷电术", 1, 50_000), ("路人丙", "黑铁头盔", 1, 2_000_000))
        .foreach { (who, n, count, price) =>
          catalog.item(ItemName(n)).foreach(d => b.list(who, mir.rules.Charges.fresh(uids.next(), d).copy(count = count), price, mir.rules.ExchangeRules.feePct, clock, until))
        }
    b

  /** 本机的悬赏登记（#1723，同服务端：各图共用一份；目标只能是本机建的角色） */
  private lazy val bounty = mir.social.BountyBoard(n => chars.map(_._2).find(_.name.equalsIgnoreCase(n.trim)).map(d => d.name -> d.level))

  /** 本机的试炼房登记（#1515，同服务端：各图共用一份） */
  private lazy val trialRooms = mir.world.TrialRooms(mir.rules.TrialRules.rooms(catalog.data))

  private def world(id: MapId): Future[World] =
    worlds.getOrElseUpdate(
      id,
      catalog.map(id) match
        case None => Future.failed(Exception(s"没有地图 ${id.value}"))
        case Some(defn) =>
          assets.bytes(s"map/${defn.asset}.bin").flatMap { buf =>
            Terrain.parseBin(new Int8Array(buf).toArray) match
              case Left(e)  => Future.failed(Exception(e))
              case Right(t) => Future.successful(World(catalog, defn, t, rng, uids, clock, desk = trialRooms, hall = society, bounties = bounty, exchange = exchange))
          }
    )

  /**
   * 地址带 &buddy：进图时身边放一个本地角色「木头人」（本机看交易窗口用）：你对它点交易它就同意，
   * 打开后它放 2 瓶小红和 10 金币，你确认后它也确认。换图就没了。
   */
  private def buddyOn: Boolean = dom.window.location.search.contains("buddy")
  private var buddy        = Option.empty[ActorId]

  private def actBuddy(w: World, me: ActorId, b: ActorId, msgs: Vector[ServerMsg]): Unit = msgs.foreach {
    case ServerMsg.Notice(text, _) if text.contains("想和你交易") => w.handle(b, GameCmd.DealTry(me))
    case ServerMsg.Deal(Some(d)) if d.mine.isEmpty && !d.theirs.confirmed =>
      w.player(b).flatMap(_ => w.snapshot(b)).flatMap(_.belt.flatten.headOption).foreach(it => w.handle(b, GameCmd.DealPut(it.uid, Some(2))))
      w.handle(b, GameCmd.DealGold(Gold(10)))
    case ServerMsg.Deal(Some(d)) if d.theirs.confirmed && !d.mine.confirmed => w.handle(b, GameCmd.DealConfirm)
    case _ => ()
  }

  /**
   * 地址带 &poker（#1774，本机看德州扑克牌桌用）：新角色生在拉斯维加斯（赌桌 NPC）旁、带 100 万金币；进图时旁边放两个本地角色先在第一档入座，
   * 你入座就凑够 3 人开局。她们轮到时想一下（1.5 秒）再按固定的路子打：能过牌就过牌，跟注不超过一个大盲的 4 倍就跟、偶尔加注，不然弃牌。换图就没了。
   */
  private def pokerOn: Boolean = dom.window.location.search.contains("poker")
  private var gamblers     = List.empty[ActorId]
  private val PokerFriends = Vector("牌友小红", "牌友小兰")
  /** 轮到牌友说话：她看到的牌桌、到什么时候出手 */
  private var thinking     = Map.empty[ActorId, (mir.protocol.PokerView, Double)]

  private def pokerOf(d: CharacterData): CharacterData =
    val npc = catalog.data.merchants.find(_.service == mir.data.MerchantService.Poker)
    d.copy(gold = Gold(1_000_000), place = npc.fold(d.place)(m => Place(m.map, m.at.step(mir.core.Dir.Down))))

  private def actGambler(w: World, b: ActorId, msgs: Vector[ServerMsg]): Unit = msgs.foreach {
    case ServerMsg.Poker(t) =>
      t.filter(_.choice.isDefined) match
        case None    => thinking -= b
        case Some(v) => if !thinking.get(b).exists(_._1.hand == v.hand) || thinking.get(b).exists(_._1.choice != v.choice) then thinking += b -> (v, dom.window.performance.now() + 1500)
    case _ => ()
  }

  /** 到点的牌友出手：能过牌就过牌，跟注不超过 4 个大盲就跟（偶尔加注），不然多半弃牌 */
  private def gamble(w: World): Unit =
    val now = dom.window.performance.now()
    thinking.filter(_._2._2 <= now).foreach { case (b, (t, _)) =>
      thinking -= b
      t.choice.foreach { c =>
        val r = scala.util.Random.nextInt(10)
        val move =
          if c.canRaise && r == 0 then mir.poker.Move.Raise(c.minRaiseTo)
          else if c.canCheck then mir.poker.Move.Check
          else if c.call <= t.bigBlind * 4 || r < 3 then mir.poker.Move.Call
          else mir.poker.Move.Fold
        w.handle(b, GameCmd.PokerAct(t.hand, move))
      }
    }

  private def tick(): Unit = here.foreach { (w, me) =>
    // 行会（#1603，本机只有自己：能建会、看行会窗口）
    w.player(me).foreach(p => society.tick(clock).filter(_.to == p.charName).foreach(l => deliver(l.msg)))
    w.tick(clock)
    bounty.tick(clock)
    exchange.tick(clock)
    exchange.drain().foreach(l => dom.console.log(l)) // 同服务端每步取走交易所日志（#1779：不取会一直攒着）
    w.player(me).foreach(p => bounty.drain()._1.filter(_.to == p.charName).foreach(l => deliver(l.msg)))
    val out = w.flush()
    out.messages.get(me).foreach(_.foreach(deliver))
    buddy.filter(b => w.player(b).isDefined).foreach(b => out.messages.get(b).foreach(actBuddy(w, me, b, _)))
    gamblers.filter(b => w.player(b).isDefined).foreach(b => out.messages.get(b).foreach(actGambler(w, b, _)))
    if gamblers.nonEmpty then gamble(w)
    out.departures.find(_.player == me).foreach { d =>
      here = None
      enter(d.data, d.carried)
    }
  }

object LocalServer:
  /** 本地世界多久推进一次 */
  val TickMs = 50
  val BuddyName = "木头人"
