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
    chronicle: Vector[Chronicle] = Vector.empty,
    /** 离开本图去别的图的人机（攻沙巴克里从盟重冲进皇宫，#1441）：服务端交给目的地图的 admitBot */
    botsLeaving: Vector[BotTransfer] = Vector.empty
)

/** 一个玩家换图：存档（位置已是目的地）、跟着走的不进存档的东西。 */
final case class Departure(player: ActorId, data: CharacterData, carried: Carried):
  def to: Place = data.place

/**
 * 换图时跟着人走、但不进存档的东西：身上的限时状态（含灰名）、还没回完的药、下一次降 PK 值的时刻、宝宝模式
 * （时刻都是服务端统一的时钟；没有就从进图时重新计）。
 * pets 只用来接住 #1383 之前的旧版停服快照里的宝宝；现在宝宝进角色存档（CharacterData.pets），新版这里总是空。
 */
final case class Carried(
    pets: List[PetData] = Nil,
    statuses: List[Timed] = Nil,
    potions: List[PotionCourse] = Nil,
    pkDecayAt: Option[Millis] = None,
    /** 宝宝模式（#1386）：原版开关在人身上、换图不变；不进存档，重新上线回到进攻 */
    petMode: PetMode = PetMode.Attack,
    /** 上次打架的时刻（随身仓库限制，#1487）：换图躲不掉 */
    brawlAt: Option[Millis] = None,
    /** 进试炼房的凭证（#1515）：从试炼使者那里带进试炼房；停服快照里的带着它，重启后重连回到房里接着打 */
    trial: Option[TrialPass] = None
)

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

/**
 * 攻沙巴克（#1441）在世界这边的样子：一场跨盟重和皇宫两张图，归服务端的裁判（mir.siege.Siege），世界只问「这个真人现在站哪边」，
 * 每步开头照它给玩家插旗、拔旗（World.refreshBanners）。人机的旗是放出来时定的，不问它。
 */
trait Muster:
  def bannerOf(name: String): Option[Banner]

object Muster:
  /** 没有攻城这回事（测试、本机） */
  val Nobody: Muster = _ => None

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

/**
 * 一张地图的世界：地图上的玩家、怪物、NPC、地上的东西，时间推进和玩家指令。
 *
 * - 单线程使用：服务端每张图一个，自己排队调用 handle / tick / flush。内部状态可变，对外只有「指令进、消息出」。
 * - 随机数和时钟从外面传入（测试可固定）；没人的图 tick 什么也不做。
 * - 这里只放对象表、时钟、定时器和每次推进的顺序；各管一摊的部分在各自的类里，只对 world 包开放：
 *   Mailbox（要发的消息）、Trades（玩家交易）、Placement（占位与移动：格子、朝向、动作只由它改）、Vitals（血蓝与生死：血量蓝量只由它改）、
 *   Conditions（身上状态、地上法术）、Hostility（敌我）、Justice（PK：灰名、PK 值、死了掉东西）、Roster（进出图）、Spawner（开图放 NPC 守卫、刷怪）、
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
    private[world] val muster: Muster = Muster.Nobody,
    /** 试炼房的门房（#1515，服务端全服一份；测试和没有试炼房的场合不开） */
    private[world] val desk: TrialDesk = TrialDesk.Closed,
    /** 行会（#1603，服务端全服一份，就是 company 那个 Social；测试和本机单人可以不开） */
    private[world] val hall: GuildHall = GuildHall.Closed
):
  import World.*
  private[world] given Rng = rng

  private var clock: Millis = start
  def now: Millis           = clock
  def mapId: MapId          = mapDef.id

  private val actors     = mutable.LinkedHashMap.empty[ActorId, Actor]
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
  private[world] val roster: Roster             = Roster(this)
  private[world] val spawner: Spawner           = Spawner(this, start)
  private[world] val visibility: Visibility     = Visibility(this)
  private[world] val trades: Trades             = Trades(this)
  private[world] val quarry: Quarry             = Quarry(this)
  private[world] val bots: Bots                 = Bots(this)
  private[world] val trials: Trials             = Trials(this)
  private[world] val manor: Manor               = Manor(this)

  // 对外（服务端、测试）开放的查询和进出图
  export grid.{occupant, occupants, canEnter, walkableFor, freeCellNear, randomSpot}
  export conditions.activeFields
  export hostility.{allied, canAttack, harms, isEnemy}
  export roster.{join, leave, snapshot, carriedOf}
  export spawner.bossSpots
  /** 卧龙山庄「boss报告」档各组的样子（#1620，管理命令查） */
  def garrisonSpots: Vector[GarrisonSpot] = bots.garrisonSpots
  export visibility.{viewOf, visibleTo, fieldsVisibleTo}

  // ---------------- 查询 ----------------

  /** 真人玩家（不含人机，#1440）：发消息、算视野、自动功能、降 PK 值都只对他们 */
  def players: Iterable[Person] = actors.values.collect { case p: Person => p }
  /** 图上有没有真人：只有人机的图和空图一样不推进 */
  def hasPlayers: Boolean       = actors.valuesIterator.exists { case _: Person => true; case _ => false }
  /** 要不要推进：有真人，或有攻沙巴克的人机（守军要回防、攻方要往皇宫冲，就算这张图上没真人，#1441） */
  def awake: Boolean            = hasPlayers || bots.enlisted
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
      val doors     = catalog.routesByMap.getOrElse(mapId, Nil).map(_.at)
      val arrivals  = catalog.data.routes.filter(_.to == mapId).map(_.target)
      val r         = Reachable.of(terrain, doors ++ arrivals ++ teleports)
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
    grid.occupy(a)

  /** 对象离开本图：让出格子，视野里不再有它。 */
  private[world] def remove(a: Actor): Unit =
    grid.vacate(a)
    actors.remove(a.id)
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

  /** 推进到 to（不会倒退）。没有玩家的图什么也不做（时钟照走）。 */
  def tick(to: Millis): Unit =
    if to > clock then clock = to
    if awake then
      refreshBanners()
      refreshGuilds()
      actorsNow.foreach(conditions.expire)
      hostility.refresh()
      val due = timers.filter(_.at <= clock).sortBy(t => (t.at.value, t.seq))
      timers.filterInPlace(_.at > clock)
      due.foreach(_.run())
      characters.foreach(vitals.drinkPotions)
      players.toVector.foreach(justice.decay)
      spawner.run()
      bots.run()
      trials.run()
      actorsNow.foreach { a =>
        if actors.contains(a.id) then
          a match
            case m: Monster            => MonsterAi.think(this, m)
            case b: Bot                => bots.think(b)
            case _                     => ()
          vitals.tickPoison(a)
          vitals.tickMending(a)
          vitals.regen(a)
      }
      conditions.tickFields()
      actorsNow.foreach {
        case m: Monster if m.dead && clock >= m.removeAt => actors.remove(m.id): Unit
        case _                                           => ()
      }
      ground.values.toVector.foreach(g => if clock - g.droppedAt > ItemKeepMs then ground.remove(g.id): Unit)
      trades.settle()

  // ---------------- 攻沙巴克（#1441） ----------------

  /**
   * 照裁判给真人插旗、拔旗，宝宝跟主人。刚插上旗的把诱惑来的宝宝寄存起来（不进战场，用户 11-29 17:34），
   * 刚拔掉旗的（出局、打完）放回身边。
   */
  private[world] def refreshBanners(): Unit =
    players.toVector.foreach { p =>
      val now = muster.bannerOf(p.charName)
      if now != p.banner then
        p.banner = now
        if now.isDefined then roster.parkTamed(p) else roster.releaseParked(p)
    }
    monsters.foreach(m => m.master.flatMap(player).foreach(o => m.banner = o.banner))

  /** 真人的行会头衔照行会那边对一遍（#1603：入会、被踢、改头衔后头顶跟着变，变了由视野发出去） */
  private[world] def refreshGuilds(): Unit =
    players.foreach(p => p.guild = hall.badge(p.charName))

  /** 把本图的一个真人送到某处（攻沙巴克开打时传进战场）：同图直接挪，别的图经 Outbox.departures 交给服务端。 */
  def relocate(id: ActorId, to: Place): Unit =
    player(id).collect { case p: Person => p }.foreach(roster.transfer(_, to))

  /** 放一批攻沙巴克的人机（见 Bots.enlist） */
  def enlistBots(side: Banner, squads: Vector[SiegeSquad]): Unit = bots.enlist(side, squads)

  /** 别的图冲过来的人机在本图落地 */
  def admitBot(t: BotTransfer): Unit = bots.admit(t)

  /** 攻沙巴克打完：本图这场的人机连宝宝全部清掉 */
  def dismissBots(): Unit = bots.dismiss()

  /** 攻方进了皇宫：守外围的人机沿路回防皇宫（用户 17:33） */
  def raiseAlarm(): Unit = bots.fallBack()

  /** 本图带旗、活着、在图上的人（真人加人机，不算宝宝）按哪边数 */
  def census: Map[Banner, Int] =
    characters.iterator.filter(p => !p.dead).flatMap(_.banner).toVector.groupBy(identity).view.mapValues(_.size).toMap

  // ---------------- 地上的东西 ----------------

  /** 放到 at 附近没有东西的可走格上。 */
  private[world] def dropAt(at: Cell, loot: Loot, warden: Option[String] = None): Unit =
    val taken = ground.valuesIterator.map(_.cell).toSet
    val cell = (0 to World.DropSearchRadius).iterator.flatMap { r =>
      for
        dy <- (-r to r).iterator
        dx <- (-r to r).iterator
        c = Cell(at.x + dx, at.y + dy)
        if terrain.walkable(c) && !taken.contains(c)
      yield c
    }.nextOption().getOrElse(at)
    val g = GroundItem(GroundId(nextGround), cell, loot, clock, warden)
    nextGround += 1
    ground(g.id) = g

  // ---------------- 停服快照（#1279） ----------------

  /** 停服前（玩家和宝宝已下线）：本图活着的野怪、地上的东西、各刷怪点的补怪时刻。 */
  def freeze(): FrozenMap =
    val (alive, refills) = spawner.freeze()
    FrozenMap(alive, ground.values.map(g => FrozenGround(g.cell, g.loot, g.droppedAt, g.ward)).toList, refills)

  /**
   * 刚开的图接上快照（在第一次 tick 之前调）。数据表里已没有的物品、怪丢掉。返回放回了几只怪、几件东西。
   */
  def thaw(f: FrozenMap): (Int, Int) =
    val monsters = spawner.thaw(f.monsters, f.refills)
    val items = f.ground.filter {
      case FrozenGround(_, Loot.Item(it), _, _) => catalog.item(it.name).isDefined
      case _                                    => true
    }
    items.foreach { g =>
      ground(GroundId(nextGround)) = GroundItem(GroundId(nextGround), g.cell, g.loot, g.droppedAt, g.ward.map(_.owner))
      nextGround += 1
    }
    (monsters, items.size)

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
   */
  def retune(): Unit =
    if reach.exists(_._1 != teleportLandings) then reach = None
    characters.foreach(vitals.recalc)
    monsters.filter(m => m.master.isDefined && !m.dead).foreach(MonsterAi.petPace)
    spawner.retune()
    manor.retune()

  /** 视野重来：玩家同图传送后，进图消息之后重新发身边的一切。 */
  private[world] def resetView(p: Player): Unit = visibility.restart(p.id)

  // 开图：放 NPC、守卫，卧龙山庄放人机（放在类的最后，字段都已初始化）
  spawner.open()
  manor.open()
