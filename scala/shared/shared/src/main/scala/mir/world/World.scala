package mir.world

import mir.core.*
import mir.data.{Catalog, MapDef, MonsterActionTable}
import mir.model.*
import mir.protocol.*
import mir.rules.{Charges, Rng}
import mir.terrain.{Reachable, Terrain}

import scala.collection.mutable

/** 世界处理完一批指令、推进一次之后要发出去的东西。 */
final case class Outbox(
    /** 每个玩家（按本世界里的对象编号）要收的消息，按顺序 */
    messages: Map[ActorId, Vector[ServerMsg]],
    /** 离开本图去别的图的玩家：服务端把他交给目的地图的世界 */
    departures: Vector[Departure],
    /** 要立刻存档的玩家（升级、交易成交；交易双方一起存） */
    checkpoints: Set[ActorId] = Set.empty,
    /** 要写进服务端日志的事（boss 刷出、死亡，#1277） */
    chronicle: Vector[Chronicle] = Vector.empty
)

/** 一个玩家换图：存档（位置已是目的地）、跟着走的不进存档的东西。 */
final case class Departure(player: ActorId, data: CharacterData, carried: Carried):
  def to: Place = data.place

/**
 * 换图时跟着人走、但不进存档的东西：身上的限时状态（含灰名）、还没回完的药和治疗量、下一次降 PK 值的时刻、宝宝模式
 * （时刻都是服务端统一的时钟；没有就从进图时重新计）。
 * pets 只用来接住 #1383 之前的旧版停服快照里的宝宝；现在宝宝进角色存档（CharacterData.pets），新版这里总是空。
 */
final case class Carried(
    pets: List[PetData] = Nil,
    statuses: List[Timed] = Nil,
    /** 待回的血蓝（#1728 起普通药和治愈术共用的池子；之前的版本存的是 potions，旧快照里的那个字段忽略，没回完的药作废） */
    refill: Option[Refilling] = None,
    pkDecayAt: Option[Millis] = None,
    /** 宝宝模式（#1386）：原版开关在人身上、换图不变；不进存档，重新上线回到进攻 */
    petMode: PetMode = PetMode.Attack,
    /** 上次打架的时刻（随身仓库限制，#1487）：换图躲不掉 */
    brawlAt: Option[Millis] = None,
    /** 进试炼房的凭证（#1515）：从试炼使者那里带进试炼房；停服快照里的带着它，重启后重连回到房里接着打 */
    trial: Option[TrialPass] = None,
    /** 跟着换图的人机随从（#1709）：新图上照原样放回主人身边（Bots.rejoin）；下线不带 */
    retainers: List[Retainer] = Nil,
    /** 上次复活戒指生效的时刻（#1735）：换图躲不掉冷却 */
    revivedAt: Option[Millis] = None,
    /** 战士剑术蓄力（#1833）：蓄好的烈火、逐日和攻杀计数，原版换图不丢 */
    sword: SwordCharge = SwordCharge(),
    /** 技能冷却：技能 → 可再用的时刻（#1833）：换图不清零，不然换个图就能马上再蓄烈火、逐日 */
    cooldowns: Map[SkillId, Millis] = Map.empty,
    /** 上次传送戒指定点传送的时刻（#1975）：换图躲不掉冷却 */
    positionMovedAt: Option[Millis] = None,
    /** 上次探测项链查人的时刻（#2092）：换图躲不掉冷却 */
    probedAt: Option[Millis] = None
)

/** 战士剑术蓄力（#1833）：烈火、逐日蓄好没有，攻杀数到哪了（每 every 刀里第 point 刀出攻杀，Combat.resolveHit）。 */
final case class SwordCharge(
    fireReady: Boolean = false,
    sunReady: Boolean = false,
    powerHitReady: Boolean = false,
    powerHitCount: Int = 0,
    powerHitPoint: Int = 0
)

/**
 * 跟着主人换图的一个人机随从（#1709）：人机档表的哪一档、警戒圈、此刻的样子（装备、血蓝、技能、它的宝宝，落点是主人去的地方）；
 * 雇来的另带契约（#1712，剩多久从离开旧图那一刻算）。
 */
final case class Retainer(rank: String, data: CharacterData, hire: Option[Hireling] = None)

/**
 * 组队（#1220）在世界这边的样子：队伍本身跨地图、归服务端（mir.social.Social），世界只问「这个人和谁一队」来分打怪经验、判自己人（Hostility.allied）、攻击模式里的队友（编组模式不打队友，#1438）。
 */
trait Company:
  /** 和这个角色同队的全部人名（含他自己）；没组队为空 */
  def mates(name: String): Seq[String]

object Company:
  /** 没有组队这回事（测试、本机单人） */
  val Alone: Company = _ => Nil

/**
 * 行会（#1603）在世界这边的样子：行会跨地图、存在服务端（mir.social.Guilds），世界只问「这个人在哪个行会、什么头衔」（头顶第二行、查看装备）、
 * 「两个人什么关系」（行会攻击模式不打本会和联盟、行会战里互杀不算 PK），以及在行会管理员那里建会、宣战：
 * 世界先查 NPC、金币和物品，再问行会这边能不能成（行会名、是不是掌门人……），成了（行会那边已经登记好并通知了会里的人）世界才收钱收物。
 * 同一个线程里先后调，中间不会插进别的事。人按角色名认。
 */
trait GuildHall:
  def badge(name: String): Option[GuildTag]
  def tie(a: String, b: String): Option[GuildTie]
  /** 建会：成了返回行会名 */
  def found(chief: String, name: String, now: Millis): Either[String, String]
  /** 掌门人 chief 向行会 foe 宣战（已在打就从现在起重新计时）：成了返回对方的行会名 */
  def declareWar(chief: String, foe: String, now: Millis): Either[String, String]

object GuildHall:
  /** 没有行会这回事（测试） */
  val Closed: GuildHall = new GuildHall:
    def badge(name: String): Option[GuildTag]                          = None
    def tie(a: String, b: String): Option[GuildTie]                    = None
    def found(chief: String, name: String, now: Millis)                = Left("这里不能建行会")
    def declareWar(chief: String, foe: String, now: Millis)            = Left("这里不能申请行会战")

/** 查到的一个在线玩家：规范的角色名、在哪张图（显示名）哪一格（#2092 探测项链）。 */
final case class Sighting(name: String, map: String, cell: Cell)

/**
 * 跨地图按名字找在线的真人玩家（#2092 探测项链，原版 UserEngine.GetPlayObject）：人在哪张图归服务端（mir.server.game.Maps 把各图接起来），
 * 世界只问「某某现在在哪」。不认人机（同私聊、好友）。名字不分大小写，优先大小写完全一样的（同 mir.social.Social.pick）。
 */
trait Whereabouts:
  def locate(name: String): Option[Sighting]

object Whereabouts:
  /** 没有别的图（测试、本机单人）：只查得到同图的人（PlayerOps 先查本图） */
  val Nowhere: Whereabouts = _ => None

object World:
  private def k[A](key: mir.tuning.WorldParams.Key[A]): A = mir.tuning.Tuning.current.world(key)

  /** 视野：玩家能看到身边多少格以内（切比雪夫距离；world.tsv 的 viewRange） */
  def ViewRange: Int = k(mir.tuning.WorldParams.viewRange)
  /** 指令到早了也算数的余量（网络抖动），毫秒；客户端也按它排动作，数值和缘由见 Pace.EarlyMs */
  def Slack: Int = mir.rules.Pace.EarlyMs
  /** 尸体留多久、地上的东西留多久（world.tsv） */
  def CorpseMs: Long   = k(mir.tuning.WorldParams.corpseMs)
  def ItemKeepMs: Long = k(mir.tuning.WorldParams.itemKeepMs)
  /** 东西掉地上时在周围几格内找没东西的格 */
  def DropSearchRadius: Int = k(mir.tuning.WorldParams.dropSearchRadius)

  /** 离 c 正好 r 格（切比雪夫距离）的一圈格子，从上到下、从左到右 */
  def ring(c: Cell, r: Int): Iterator[Cell] =
    for
      dy <- (-r to r).iterator
      dx <- (-r to r).iterator
      if math.max(math.abs(dx), math.abs(dy)) == r
    yield Cell(c.x + dx, c.y + dy)

/**
 * 一张地图的世界：地图上的玩家、怪物、NPC、地上的东西，时间推进和玩家指令。
 *
 * - 单线程使用：服务端每张图一个，自己排队调用 handle / tick / flush。内部状态可变，对外只有「指令进、消息出」。
 * - 随机数和时钟从外面传入（测试可固定）；没人的图 tick 什么也不做。
 * - 这里只放对象表、时钟、定时器和每次推进的顺序；各管一摊的部分在各自的类里，只对 world 包开放：
 *   Mailbox（要发的消息）、Trades（玩家交易）、Placement（占位与移动：格子、朝向、动作只由它改）、Vitals（血蓝与生死：血量蓝量只由它改）、
 *   Conditions（身上状态、地上法术）、Hostility（敌我）、Justice（PK：灰名、PK 值、死了掉东西）、Retinue（随从：主人是谁、跟着主人走，#1709）、Roster（进出图）、Spawner（开图放 NPC 守卫、刷怪）、
 *   Visibility（按视野算出每个玩家要收的消息）、Quarry（矿区的矿脉、挖矿）、Trials（试炼房里的这一场，#1515）。
 */
final class World(
    val catalog: Catalog,
    val mapDef: MapDef,
    val terrain: Terrain,
    rng: Rng,
    uids: UidSource,
    start: Millis,
    private[world] val company: Company = Company.Alone,
    /** 试炼房的门房（#1515，服务端全服一份；测试和没有试炼房的场合不开） */
    private[world] val desk: TrialDesk = TrialDesk.Closed,
    /** 行会（#1603，服务端全服一份，就是 company 那个 Social；测试和本机单人可以不开） */
    private[world] val hall: GuildHall = GuildHall.Closed,
    /** 悬赏（#1723，服务端全服一份 mir.social.BountyBoard；测试和没给的场合不开） */
    private[world] val bounties: BountyDesk = BountyDesk.Closed,
    /** 德州扑克洗牌用的随机数（#1774）：服务端给安全随机数（别人猜不出下一副牌），测试和本机单人默认同 rng */
    cards: Option[Rng] = None,
    /** 交易所（#1776，服务端全服一份 mir.social.ExchangeBoard；测试和没给的场合不开） */
    private[world] val exchange: ExchangeDesk = ExchangeDesk.Closed,
    /** 跨地图找人（#2092 探测项链，服务端由 Maps 接上全部开着的图；测试和本机单人只查本图） */
    private[world] val whereabouts: Whereabouts = Whereabouts.Nowhere
):
  import World.*
  private[world] given Rng = rng

  private var clock: Millis = start
  def now: Millis           = clock
  def mapId: MapId          = mapDef.id

  private val actors     = mutable.LinkedHashMap.empty[ActorId, Actor]
  /**
   * actors 里的真人（同样的先后），只在 enter、remove 里跟着 actors 改：每步对每张图问「有没有人」、每个玩家算视野，
   * 不用把全图上千只怪扫一遍（#1869 线上取样里空图上找人约占游戏线程 6%）。
   */
  private val people     = mutable.LinkedHashMap.empty[ActorId, Person]
  private val ground     = mutable.LinkedHashMap.empty[GroundId, GroundItem]
  private var nextActor  = 1
  private var nextGround = 1

  // ---------------- 各管一摊的部分（world 包里的规则经 w.vitals.strike 这样点名调用） ----------------

  private[world] val out: Mailbox               = Mailbox(this)
  private[world] val grid: Placement            = Placement(this)
  private[world] val vitals: Vitals             = Vitals(this)
  private[world] val conditions: Conditions     = Conditions(this)
  private[world] val hostility: Hostility       = Hostility(this)
  private[world] val justice: Justice           = Justice(this)
  private[world] val retinue: Retinue           = Retinue(this)
  private[world] val houses: Houses             = Houses(this)
  private[world] val roster: Roster             = Roster(this)
  private[world] val spawner: Spawner           = Spawner(this, start)
  private[world] val visibility: Visibility     = Visibility(this)
  private[world] val trades: Trades             = Trades(this)
  private[world] val quarry: Quarry             = Quarry(this)
  private[world] val bots: Bots                 = Bots(this)
  private[world] val trials: Trials             = Trials(this)
  private[world] val outposts: Outposts         = Outposts(this)
  private[world] val casino: Casino             = Casino(this, cards.getOrElse(rng))
  private[world] val tolls: TollKeeper         = TollKeeper(this)

  // 对外（服务端、测试）开放的查询和进出图
  export grid.{occupant, occupants, canEnter, walkableFor, freeCellNear, randomSpot}
  export conditions.activeFields
  export hostility.{allied, canAttack, harms, isEnemy}
  export roster.{join, leave, snapshot, carriedOf}
  export spawner.bossSpots
  /** 本图人机站点上「boss报告」档各组的样子（#1620，管理命令查） */
  def garrisonSpots: Vector[GarrisonSpot] = bots.garrisonSpots
  export visibility.{viewOf, visibleTo, fieldsVisibleTo}

  // ---------------- 查询 ----------------

  /** 真人玩家（不含人机，#1440）：发消息、算视野、自动功能、降 PK 值都只对他们 */
  def players: Iterable[Person] = people.values.toVector
  /**
   * 本图按名字找真人玩家（#2092，跨图找人 Whereabouts 用）：不分大小写，优先大小写完全一样的；人机不算。
   */
  def sighting(name: String): Option[Sighting] =
    val n = name.trim
    people.values.find(_.charName == n).orElse(people.values.find(_.charName.equalsIgnoreCase(n)))
      .map(p => Sighting(p.charName, mapDef.title, p.cell))
  /** 图上有没有真人：只有人机的图和空图一样不推进 */
  def hasPlayers: Boolean       = people.nonEmpty
  /** 要不要推进：有真人（只有人机的图不推进） */
  def awake: Boolean            = hasPlayers
  def actor(id: ActorId): Option[Actor] = actors.get(id)
  /** 某个玩家角色（真人或人机：宝宝找主人、归属都按编号查） */
  def player(id: ActorId): Option[Player] = actors.get(id).collect { case p: Player => p }
  /** 全部玩家角色，含人机（药慢慢回血这类两边都要的） */
  private[world] def characters: Vector[Player] = actors.values.collect { case p: Player => p }.toVector
  def groundItems: Iterable[GroundItem] = ground.values
  def groundItem(id: GroundId): Option[GroundItem] = ground.get(id)
  private[world] def rngOf: Rng = rng
  /**
   * 本图从主区域走得到的格子（#1369）：刷怪、随机传送、找空格放人放怪只挑这些，不落进地图边上走不进去的小块。
   * 门、别的图传进来的落点、传送菜单的落点所在的块都算（传送菜单按现在生效的表：换表改了本图的落点，retune 清掉、下次用到时重算，#1586）。
   * 第一次用到时才算（要扫整张图），算好的连同当时的传送落点一起记着。
   */
  private[world] def reachable: Reachable =
    reach.map(_._2).getOrElse {
      val teleports = teleportLandings
      val arrivals  = catalog.data.routes.filter(_.to == mapId).map(_.target)
      val r         = Reachable.of(terrain, doorCells.toVector ++ arrivals ++ teleports)
      reach = Some(teleports -> r)
      r
    }
  private def teleportLandings: Vector[Cell] = mir.tuning.Tuning.current.teleports.on(mapId).map(_.at)
  // 要在用到 reachable 的初始化（类末尾的 spawner.open）之前
  private var reach: Option[(Vector[Cell], Reachable)] = None
  /** 此刻全部对象的快照（遍历时可以增删） */
  private[world] def actorsNow: Vector[Actor] = actors.values.toVector
  /** 全部对象（不拷贝；遍历时不能增删） */
  private[world] def eachActor: Iterator[Actor] = actors.valuesIterator
  private[world] def monsters: Vector[Monster] = actors.values.collect { case m: Monster => m }.toVector
  private[world] def actTable(m: Monster): Option[MonsterActionTable] = catalog.actions(m.defn)

  // ---------------- 对象进出本图 ----------------

  private[world] def newActorId(): ActorId =
    val id = ActorId(nextActor)
    nextActor += 1
    id

  /** 对象放上本图（占住它的格子）。 */
  private[world] def enter(a: Actor): Unit =
    actors(a.id) = a
    a match
      case p: Person => people(p.id) = p
      case _         => people.remove(a.id): Unit
    grid.occupy(a)

  /** 对象离开本图：让出格子，视野里不再有它。 */
  private[world] def remove(a: Actor): Unit =
    grid.vacate(a)
    actors.remove(a.id)
    people.remove(a.id)
    visibility.forget(a.id)

  /** a 还在这张图上。对象编号在一张图里不重复使用，所以「这个编号上还是它」就是它还在。 */
  private[world] def present(a: Actor): Boolean = actors.get(a.id).exists(_ eq a)

  // ---------------- 定时器 ----------------

  private final case class Timer(at: Millis, seq: Long, run: () => Unit)
  private val timers   = mutable.ArrayBuffer.empty[Timer]
  private var timerSeq = 0L

  /** 过 ms 毫秒后对 a 做 f（飞行技能命中、钻回地下等）：到点时 a 已不在这张图上（下线、换图、尸体清掉）或已死就不做。 */
  private[world] def afterOn[A <: Actor](a: A, ms: Long)(f: A => Unit): Unit =
    timerSeq += 1
    timers += Timer(clock + ms, timerSeq, () => if present(a) && !a.dead then f(a))

  // ---------------- 时间推进 ----------------

  /**
   * 只把时钟对到 to（不会倒退），什么也不跑。服务端只推进有真人的图，空图的时钟停在最后有人那一刻；
   * 有人进来之前先对到现在，进图时按「还剩多久」带来的东西（雇佣兵契约、冷却、蓄力）才从现在起算，
   * 不会把这张图空着的那段时间当成已经过去（#1846）。
   */
  def catchUp(to: Millis): Unit =
    if to > clock then clock = to

  /** 推进到 to（不会倒退）。没有玩家的图什么也不做（时钟照走）。 */
  def tick(to: Millis): Unit =
    catchUp(to)
    if awake then
      refreshGuilds()
      actorsNow.foreach(conditions.expire)
      hostility.refresh()
      val due = timers.filter(_.at <= clock).sortBy(t => (t.at.value, t.seq))
      timers.filterInPlace(_.at > clock)
      due.foreach(_.run())
      players.toVector.foreach(justice.decay)
      spawner.run()
      bots.run()
      trials.run()
      tolls.run()
      actorsNow.foreach { a =>
        if actors.contains(a.id) then
          a match
            case m: Monster            => MonsterAi.think(this, m)
            case b: Bot                => bots.think(b)
            case _                     => ()
          vitals.tickPoison(a)
          vitals.tickRefill(a)
          vitals.regen(a)
      }
      conditions.tickFields()
      actorsNow.foreach {
        case m: Monster if m.dead && clock >= m.removeAt => actors.remove(m.id): Unit
        case _                                           => ()
      }
      ground.values.toVector.foreach(g => if clock - g.droppedAt > ItemKeepMs then ground.remove(g.id): Unit)
      trades.settle()
      casino.run()
      Consignments.deliver(this)

  /** 真人的行会头衔照行会那边对一遍（#1603：入会、被踢、改头衔后头顶跟着变，变了由视野发出去） */
  private[world] def refreshGuilds(): Unit =
    players.foreach(p => p.guild = hall.badge(p.charName))

  // ---------------- 地上的东西 ----------------

  /**
   * 本图的出入口：格 → 踩上去传到哪（同一格写了几条的取数据表里第一条）。踩门传送（Placement.arrived）、地上东西避门、
   * 人机不踩门、算走得到的区域都认这一份（#1963、#1968）。
   */
  private[world] lazy val doors: Map[Cell, mir.data.RouteDef] =
    catalog.routesByMap.getOrElse(mapId, Nil).foldLeft(Map.empty[Cell, mir.data.RouteDef])((m, r) => if m.contains(r.at) then m else m.updated(r.at, r))

  /** 本图的出入口格（踩上去就传走）：东西不放在这上面，人机也不踩（#1963） */
  private[world] def doorCells: collection.Set[Cell] = doors.keySet

  /**
   * 放到 at 附近没有东西的可走格上；出入口格不放（站上去就被传走、捡不到，#1963）。
   * 附近都占满了就叠在 at 上；at 正好是出入口格时，往外找最近的非出入口可走格（不管有没有东西）。
   */
  private[world] def dropAt(at: Cell, loot: Loot, warden: Option[String] = None): Unit =
    val taken = ground.valuesIterator.map(_.cell).toSet
    def open(c: Cell) = terrain.walkable(c) && !doorCells.contains(c)
    def rings(upTo: Int) = (0 to upTo).iterator.flatMap(r => World.ring(at, r))
    val cell = rings(World.DropSearchRadius).find(c => open(c) && !taken.contains(c))
      .orElse(Option.when(!doorCells.contains(at))(at))
      .orElse(rings(math.max(terrain.width, terrain.height)).find(open))
      .getOrElse(at)
    val g = GroundItem(GroundId(nextGround), cell, loot, clock, warden)
    nextGround += 1
    ground(g.id) = g

  // ---------------- 停服快照（#1279） ----------------

  /** 停服、各人下线之前（#1779）：德州扑克在打的这一手作废，坐着的回到开局时的筹码，这一手里离开的人押进去的退回（待领） */
  def voidCardHands(): Unit = casino.void()

  /** 停服前（玩家和宝宝已下线）：本图活着的野怪、地上的东西、各刷怪点的补怪时刻、缺人的人机站点组（#1748）。 */
  def freeze(): FrozenMap =
    val (alive, refills) = spawner.freeze()
    FrozenMap(alive, ground.values.map(g => FrozenGround(g.cell, g.loot, g.droppedAt, g.ward)).toList, refills, bots.freezeGarrisons())

  /**
   * 刚开的图接上快照（在第一次 tick 之前调）。数据表里已没有的物品、怪丢掉；开图满员放好的人机站点组，停服时缺人的撤下那几位、接着等补齐（#1748）。
   */
  def thaw(f: FrozenMap): Thawed =
    val monsters = spawner.thaw(f.monsters, f.refills)
    val items = f.ground.filter {
      case FrozenGround(_, Loot.Item(it), _, _) => catalog.item(it.name).isDefined
      case _                                    => true
    }
    items.foreach { g =>
      ground(GroundId(nextGround)) = GroundItem(GroundId(nextGround), g.cell, g.loot, g.droppedAt, g.ward.map(_.owner))
      nextGround += 1
    }
    Thawed(monsters, items.size, bots.thawGarrisons(f.garrisons))

  private[world] def removeGround(id: GroundId): Unit = ground.remove(id).foreach(_ => ())

  private[world] def newItem(name: ItemName): Option[ItemInstance] =
    catalog.item(name).map(d => Charges.fresh(uids.next(), d))

  private[world] def newUid(): ItemUid = uids.next()

  // ---------------- 指令进、消息出 ----------------

  /** 执行一个玩家的游戏指令；不合法的回 Refused（或移动回 MoveDenied）。 */
  def handle(id: ActorId, cmd: GameCmd): Unit =
    player(id).foreach(PlayerOps.handle(this, _, cmd))
    trades.settle() // 指令可能动了交易栏里的东西（用掉、扔掉）或把人传走

  /** 取走到目前为止要发的全部消息。 */
  def flush(): Outbox = visibility.flush(out.drain())

  /**
   * 换了数值表（#1452）：图上的角色（含人机）按新表重算属性（职业加成等），宝宝（召唤的、诱惑来的）跟着主人按现查的怪物表重算（Vitals.refreshPets，#1588）；下次 flush 发给本人。
   * 刷新变短的刷怪点把下次补怪时刻提前（Spawner.retune）。在场的宝宝（召唤的、诱惑来的）按新表重定走路、出手间隔（#1581：
   * 间隔存在宝宝身上，召唤加成没变时 recalc 不会动它）。本图传送落点变了的，主区域（reachable）下次用到时重算（#1586）。
   * 在场人机（站点之外的：试炼对手、赏金猎人、雇佣兵）的阵营按现在的档重设（#1747；站点上的组阵营变了由 Outposts 整组重刷）。
   */
  def retune(): Unit =
    if reach.exists(_._1 != teleportLandings) then reach = None
    characters.foreach(vitals.recalc)
    monsters.filter(m => m.master.isDefined && !m.dead).foreach(MonsterAi.petPace)
    spawner.retune()
    outposts.retune()
    bots.recamp()

  /** 视野重来：玩家同图传送后，进图消息之后重新发身边的一切。 */
  private[world] def resetView(p: Player): Unit = visibility.restart(p.id)

  // 开图：放 NPC、守卫，人机站点放人机（放在类的最后，字段都已初始化）
  spawner.open()
  outposts.open()
