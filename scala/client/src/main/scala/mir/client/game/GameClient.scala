package mir.client.game

import mir.auto.{Order, Pilot}
import mir.client.assets.MapData
import mir.client.net.{LinkEvent, NetWatch, ServerClock, Transport}
import mir.client.render.*
import mir.core.*
import mir.data.Catalog
import mir.model.{GearTier, ItemBonus}
import mir.rules.{AutoRules, GearTiers, PickupClass, Pace, RandomUpgrade, Rates, Rules, Upgrade}
import mir.model.{Skill, SkillUse}
import mir.protocol.*
import mir.view.ViewState
import org.scalajs.macrotaskexecutor.MacrotaskExecutor.Implicits.*

import scala.concurrent.Future
import mir.rules.SkillCost

/** 客户端核心要的外部能力（换掉就能在测试里跑）。 */
final case class ClientEnv(
    /** 本地单调时钟（毫秒） */
    localNow: () => Double,
    loadMap: MapId => Future[MapData],
    /** 播音效：编号、声源格（None 是自己身上）、自己所在格 */
    sound: (Int, Option[Cell], Option[Cell]) => Unit,
    /** 服务端发来它的版本：判断页面过没过时，要马上刷新的这里就刷新、刷不成新版的这里显示提示画面（#1242、#1289、#1486）；测试里默认同一版 */
    serverRelease: Release => Freshness = _ => Freshness.Current,
    /** 现在刷新页面换服务端这个提交的新版（Stale 等到切画面时调，#1289）；调之前已告诉服务端别下线角色 */
    refresh: String => Unit = _ => (),
    /** 这一页的加载计时（#1327）：连上、第一次进图时把设备和耗时报给服务端；本地模式和测试里不报 */
    load: Option[LoadTimer] = None,
    /** 这一页的网络和页面状况（#1401）：对时往返、断线经过由客户端核心记，帧和前后台由入口记；本地模式和测试里不报 */
    net: Option[NetWatch] = None
)

/**
 * 客户端核心：收服务端消息维护视野副本（ViewState）、自己走路本地先走（SelfMotion）、一次性画面（Transients）、
 * 对时；发指令。不碰 DOM：画面由 Renderer 读 scene，界面读 view 并收 UiEvents。
 */
final class GameClient(val catalog: Catalog, env: ClientEnv):
  /** 界面：建好界面后接上（界面也要读客户端，所以不能在构造时给） */
  var ui: UiEvents = UiEvents.Ignore
  private var transport = Option.empty[Transport]
  val clock             = ServerClock()

  var view: ViewState    = ViewState()
  var motion: SelfMotion = SelfMotion()
  /** 自己出刀、施法后什么时候能做下一个动作（断线、进图清空：服务端重启后时钟不接着算） */
  private var pace = SelfPace()
  var fx: Transients     = Transients()
  /** 当前地图的格子数据（进图后下载好才有） */
  var map: Option[MapData] = None
  /** 锁定的目标（点怪锁定，攻击键、技能打它） */
  var locked: Option[ActorId] = None
  /** 挂机的记忆（#1483：挂机在客户端算，Controller 每帧推进，服务端只执行指令） */
  var pilot: Pilot = Pilot()
  /** 进这张图（含同图传送、随机）的时刻（服务端时钟，挂机落地后等一会儿用） */
  var arrivedAt: Millis = Millis.zero
  /** 上次出手（攻击、放会现身的技能）的时刻（服务端时钟）：自动隐身、自动随机照它等一会儿 */
  var revealedAt: Option[Millis] = None
  /** 鼠标指着的对象（原版操作 #1353，每帧由 Input 按鼠标位置重算；触屏操作永远为空） */
  var hovered: Option[ActorId] = None
  var options: ViewOptions    = ViewOptions()
  /** 选好的角色：断线重连后自动再进 */
  private var playing = Option.empty[CharId]
  /** 页面旧了、等机会刷新到哪一步了（#1289） */
  private var update: PendingUpdate = PendingUpdate.Idle
  /** 这张图上已在聊天栏提示过的好装备（#1301，同一件只提示一次；地上物品编号每张图各自排，进图清空） */
  private var announced = Set.empty[GroundId]
  /** 这张图里已经提示过的 boss（按对象编号，#1323）；进图清空，重刷的 boss 编号不同会再提示 */
  private var bossesSeen = Set.empty[ActorId]
  /** 进图时自己的位置：自己的全貌可能比周围的怪后到，提示 boss 方向时先用它 */
  private var entryCell: Option[Cell] = None
  /**
   * 这张图已经进入画面（地图下完、ui.entered 调过）。之前界面还在选人，聊天栏提示会落到选人画面上看不见，
   * 所以好装备和 boss 的提示等进入画面时把已收到的一起过一遍（#1323）。
   */
  private var arrived = false

  def connect(t: Transport): Unit = transport = Some(t)

  /** 正在玩的角色（刷新页面前记下，刷新后接着进） */
  def current: Option[CharId] = playing

  /** 刷新页面前在玩这个角色：当作断线重连，连上就直接进游戏，不回选人（在 connect 前调） */
  def resume(id: CharId): Unit = playing = Some(id)
  /** 最近发出的指令（给 window.__mir 测试看） */
  var recent: Vector[ClientCmd] = Vector.empty

  def send(cmd: ClientCmd): Unit =
    recent = (recent :+ cmd).takeRight(GameClient.RecentKeep)
    transport.foreach(_.send(cmd))

  def serverNow: Millis = clock.now(env.localNow())

  def enterGame(id: CharId): Unit =
    playing = Some(id)
    sendEnter(id)

  private def sendEnter(id: CharId): Unit =
    env.load.foreach(_.entering(env.localNow()))
    send(SessionCmd.EnterGame(id))

  def ping(): Unit =
    val ms = math.round(env.localNow())
    env.net.foreach(_.pinged(ms))
    send(SessionCmd.Ping(ms))

  // ---------------- 收 ----------------

  def receive(e: LinkEvent): Unit = e match
    // 连上后先等 LoggedIn 比过版本再进游戏：要马上刷新就不进，免得进去又马上断开，把停服快照里留给自己的宝宝、状态领了又丢掉
    case LinkEvent.Up =>
      clock.reset()
      ui.link(None)
      env.net.flatMap(_.linkUp(env.localNow())).foreach(send)
      ping()
    case LinkEvent.Down(why, code) =>
      env.net.foreach(_.linkDown(env.localNow(), code))
      motion = SelfMotion()
      pace = SelfPace()
      ui.link(Some(why))
    case LinkEvent.Received(m) => onMessage(m)

  private def onMessage(m: ServerMsg): Unit =
    val before = view
    view = view(m)
    val local = env.localNow()
    env.net.foreach(_.heard(local))
    m match
      case ServerMsg.EnterMap(_, _, _, _, _) if refreshAtCut.isDefined =>
        // 换图、回城、复活本来就要黑一下：趁这时刷新换新版，先叫服务端别下线角色
        refreshAtCut.foreach { commit =>
          update = PendingUpdate.Idle
          map = None
          send(SessionCmd.Reloading)
          env.refresh(commit)
        }
      case ServerMsg.EnterMap(_, mapId, cell, _, now) =>
        entryCell = Some(cell)
        arrivedAt = now
        pilot = pilot.reset
        update match
          case PendingUpdate.AwaitRejoin(commit) => update = PendingUpdate.AtNextCut(commit)
          case _                                 => ()
        clock.roughly(now, local)
        motion = SelfMotion()
        pace = SelfPace()
        fx = fx.cleared
        locked = None
        announced = Set.empty
        bossesSeen = Set.empty
        arrived = false
        if !map.exists(_.id == mapId) then
          map = None
          env.loadMap(mapId).foreach { md =>
            if view.map.contains(mapId) then
              map = Some(md)
              arrive(mapId)
          }
        else arrive(mapId)
      case ServerMsg.MoveOk                 => motion = motion.ok
      case ServerMsg.MoveDenied(_, _)       => motion = motion.denied(serverNow)
      case ServerMsg.Disappear(id)          => if locked.contains(id) then locked = None
      case ServerMsg.Effect(e)              => fx = fx.effect(e)
      case ServerMsg.GroundAppear(g)        => spotted(g)
      case ServerMsg.Appear(a)              => sighted(a)
      case ServerMsg.Sound(id, at)          => env.sound(id, at, view.self.map(_.cell))
      case ServerMsg.Damage(t, n, by)       =>
        // 护身把伤害全挡成扣蓝时是 0：不飘「-0」（#1737），挨打还手照旧
        if n > 0 then fx = fx.float(Floater(t, s"-$n", if view.me.contains(t) then FloatTone.HurtMe else FloatTone.HurtOther, local))
        if view.me.contains(t) then by.foreach(b => pilot = pilot.struck(b))
      case ServerMsg.Assailed(by)           => pilot = pilot.struck(by)
      case ServerMsg.Miss(t)                => fx = fx.float(Floater(t, "MISS", FloatTone.Miss, local))
      case ServerMsg.Heal(t, n)             => if n > 0 then fx = fx.float(Floater(t, s"+$n", FloatTone.Heal, local))
      case ServerMsg.Spent(g)               => view.me.foreach(me => fx = fx.float(Floater(me, s"-${g.value}", FloatTone.Spent, local)))
      case ServerMsg.Chat(from, text, kind) =>
        // 队伍、行会聊天照原版只进聊天框（系统消息），不在头上冒字
        if kind != ChatKind.Group && kind != ChatKind.Guild then speaker(from).foreach(id => fx = fx.say(Bubble(id, text, local)))
        ui.chat(from, text, kind)
      // 私聊照原版只进聊天框，不在头上冒字
      case ServerMsg.Whisper(peer, text, way) => ui.whisper(peer, text, way)
      case ServerMsg.Announce(text)         => ui.announce(text)
      // 服务端的数值表差量（#1452、#1529）：并上后和现在的一样就不重装；解不开说明服务端换的表是新版程序才认的（页面旧了）：
      // 接着用手上这份（伤害、掉落以服务端为准），提示玩家刷新，说明文字和走跑、挂机的预测才跟得上（#1584）
      case ServerMsg.Tables(patch)          =>
        val now = mir.tuning.Tuning.current
        mir.tuning.Tables.patched(now, patch).fold(
          e =>
            println(s"数值表解不开，接着用手上这份：${e.mkString("；")}")
            ui.notice("游戏数值更新了，这个页面是旧版：请刷新页面，说明和操作手感才是新的", Tone.Bad),
          t => if t ne now then mir.tuning.Tuning.install(t)
        )
      case ServerMsg.Notice(text, tone)     => ui.notice(text, tone)
      case ServerMsg.Refused(why, kind)     =>
        ui.notice(why, Tone.Bad)
        // 挂机刚发的持续施法缺东西、随机卷被拒就停下（Pilot.refused）
        val (p, orders) = Pilot.refused(why, kind, serverNow, pilot)
        pilot = p
        orders.foreach { case Order.Warn(text) => ui.notice(text, Tone.Bad); case _ => () }
      case ServerMsg.LevelUp(lv)            => ui.levelUp(lv)
      case ServerMsg.Died                   =>
        pilot = pilot.reset
        ui.died()
      case ServerMsg.NpcOpened(npc, ref)    => ui.npcOpened(npc, ref)
      case ServerMsg.Inspected(v)           => ui.inspected(v)
      case ServerMsg.Bounties(b)            => ui.bountyBoard(b, serverNow)
      case ServerMsg.Exchange(v)            => ui.exchange(v)
      case ServerMsg.GuildOffered(o)        => ui.guildOffered(o)
      case ServerMsg.Deal(Some(d)) if before.deal.isEmpty => ui.dealOpened(d.partner)
      case ServerMsg.Poker(Some(_)) if before.poker.isEmpty => ui.pokerOpened()
      case ServerMsg.Kicked(why)            =>
        playing = None
        ui.kicked(why)
      // 每次连上都发：比过版本，已经在玩就直接回游戏（断线重连、刷新前在玩），不回选人
      case ServerMsg.LoggedIn(account, build, wire, data) =>
        def proceed(): Unit =
          env.load.flatMap(_.connected()).foreach(send)
          playing match
            case Some(id) => sendEnter(id)
            case None     => ui.loggedIn(account)
        env.serverRelease(Release(build, wire, data)) match
          case Freshness.Reload  => () // 页面马上刷新，不再进游戏或选人
          case Freshness.Current =>
            update = PendingUpdate.Idle
            proceed()
          case Freshness.Stale =>
            // 接着玩：马上来的进图是重连回原处，再下一次才是切画面
            update = if playing.isDefined then PendingUpdate.AwaitRejoin(build) else PendingUpdate.Idle
            ui.notice("游戏有新版本，下次换地图、回城或复活时自动更新", Tone.Good)
            proceed()
          case Freshness.Stuck   =>
            update = PendingUpdate.Idle
            ui.notice("游戏已更新，请手动刷新页面", Tone.Bad)
            proceed()
          case Freshness.Stranded =>
            // 旧脚本看不懂新版的消息（#1486）：不进游戏、不选人，断开连接免得收到看不懂的消息又断线重连；提示画面由入口显示
            update = PendingUpdate.Idle
            transport.foreach(_.close())
      case ServerMsg.CharList(chars)        =>
        env.load.foreach(_.listed(local))
        ui.charList(chars)
      case ServerMsg.Pong(sent, server)     =>
        env.net.foreach(_.ponged(sent, local))
        clock.pong(sent.toDouble, server, local)
      case ServerMsg.Act(id, _, _, _) if locked.contains(id) && view.actors.get(id).exists(_.dead) => locked = None
      case _                                => ()
    // 死了就不再本地先走
    if before.self.exists(!_.dead) && view.self.exists(_.dead) then motion = SelfMotion()

  /** 进入画面：界面切到游戏，再补发进图到现在收到的好装备和 boss 提示。 */
  private def arrive(mapId: MapId): Unit =
    ui.entered(mapId)
    env.load.flatMap(_.arrived(env.localNow())).foreach(send)
    arrived = true
    view.ground.values.foreach(spotted)
    view.actors.values.foreach(sighted)

  /**
   * 视野里出现了达到设置档位的装备（不分谁打的，#1301）：聊天栏提示一句，同一件只提示一次。
   * 门槛是自动捡装备那张「职业 × 档位」表里这件所属职业那一行（#1485，不管开没开自动捡）。
   * 过了「自动捡小极品」拖动条那一挡的小极品也提示（#1628，不管档位；#1662 起门槛是玩家自己拖的点数）；两样都算的合成一句。
   * 自动捡「特殊」名单里的东西（#1715，用户 12-07 要提示）勾着「特殊」时也提示（和档位一样：不捡就不提示）。
   */
  private def spotted(g: GroundView): Unit = g.thing match
    case GroundThing.Item(n, bonus) if arrived && !announced(g.id) =>
      val (tier, listed) = catalog.item(n).fold((None, false))(GameClient.alertOf(_, view.settings, wearer.map(_.job)))
      val special = AutoRules.smallSpecial(view.settings.smallSpecialAt, bonus)
      GameClient.dropHint(n, bonus, tier, special, listed, g.cell).foreach { hint =>
        announced += g.id
        ui.notice(hint, Tone.Item)
      }
    case _ => ()

  /** 活的 boss 进入视野时在聊天栏红字提示一次（用户 11-26 在 #1323 提）；boss 名单是 Rates.bosses（怪物表 monsters.tsv 的 boss 列，#1536）。 */
  private def sighted(a: ActorView): Unit = a.look match
    case m: Look.Monster if arrived && !a.dead && m.pet.isEmpty && Rates.bosses(m.kind) && !bossesSeen(a.id) =>
      bossesSeen += a.id
      ui.notice(GameClient.bossHint(catalog.displayName(m.kind), view.self.map(_.cell).orElse(entryCell), a.cell), Tone.Bad)
    case _ => ()

  /** 等到切画面就刷新：刷成服务端哪个提交 */
  private def refreshAtCut: Option[String] = update match
    case PendingUpdate.AtNextCut(commit) => Some(commit)
    case _                               => None

  /** 说话的人：名字对得上的玩家。 */
  private def speaker(name: String): Option[ActorId] =
    view.actors.values.find(_.look match
      case h: Look.Human => h.name == name
      case _             => false
    ).map(_.id)

  // ---------------- 查 ----------------

  /** 画出来的自己（本地先走）。 */
  def self: Option[ActorView] = view.self.map(motion.shown(_, serverNow))

  /** 画面上的全部对象（自己换成本地先走的样子）。 */
  def actors: Iterable[ActorView] =
    val now = serverNow
    view.actors.values.map(a => if view.me.contains(a.id) then motion.shown(a, now) else a)

  /** 自己作为穿戴者（比装备好坏用，#1200）；还没进游戏时为空。 */
  def wearer: Option[Upgrade.Wearer] =
    for
      a <- view.self
      h <- a.look match
        case h: Look.Human => Some(h)
        case _             => None
    yield Upgrade.Wearer(h.job, h.sex, view.worn)

  /** 一件物品换下身上同部位那件后主属性提升多少（不是提升为空，#1200）。 */
  def upgradeOf(name: ItemName, bonus: Option[ItemBonus]): Option[Upgrade.Gain] =
    for
      w <- wearer
      d <- catalog.item(name)
      g <- Upgrade.gain(w, d, bonus, catalog.item)
    yield g

  /** 地上比身上强的装备（设置里关了就不算）。 */
  private def groundUpgrades: Set[GroundId] =
    if !options.upgradeHint then Set.empty
    else
      view.ground.values.collect {
        case GroundView(id, _, GroundThing.Item(n, b), _) if upgradeOf(n, b).isDefined => id
      }.toSet

  def actor(id: ActorId): Option[ActorView] = if view.me.contains(id) then self else view.actors.get(id)

  /**
   * 能打的：活着、和自己敌对、露在外面（野怪、发狂的怪；不是守卫、宝宝），和服务端同一条规则（Look.hostile）；
   * 自己或对方在安全区里时人机不算（安全区停战 Look.truce，#1740）。
   */
  def isEnemy(a: ActorView): Boolean =
    !a.dead && self.exists(me => me.id != a.id && Look.hostile(me.look, a.look, catalog.isGuard) && !truce(me, a))

  /**
   * 锁定了能亲手打的：敌人，加上守卫（#1205，同原版；服务端同一条规则 Look.attackable），
   * 加上安全区外、攻击模式允许的玩家和宝宝（PK，#1225 / #1438，服务端 Justice.duel 同两条 Look.duel + Look.modeAllows）。
   * 自动找怪仍只找 isEnemy，不会自己挑上人；攻击模式不让打的（如和平模式下的人）点了只锁定。
   */
  def canAttack(a: ActorView): Boolean =
    !a.dead && self.exists { me =>
      me.id != a.id && !truce(me, a) && (Look.attackable(me.look, a.look, catalog.isGuard) || pk(me, a))
    }

  /**
   * 我的范围招会伤到的（服务端 Hostility.harms 同一口径：敌人，加上 PK 打得到的玩家和宝宝）。
   * 不含守卫：范围攻击不会顺手打到守卫（Look.attackable 只管亲手选的单个目标）。
   */
  def harms(a: ActorView): Boolean =
    !a.dead && self.exists(me => me.id != a.id && !truce(me, a) && (Look.hostile(me.look, a.look, catalog.isGuard) || pk(me, a)))

  /** PK 打得到 a：双方在安全区外（Look.duel）、攻击模式允许（服务端 Justice.duel 同两条） */
  private def pk(me: ActorView, a: ActorView): Boolean =
    view.map.exists(Look.duel(_, me.look, me.cell, a.look, a.cell)) && modeAllows(me, a)

  /** 我和 a 之间此刻安全区停战（锁定卡上标一行，#1747） */
  def truced(a: ActorView): Boolean = self.exists(truce(_, a))

  /** 安全区停战（#1740，服务端 Hostility 同一条 Look.truce）：我和人机一边之间，任一方在安全区里就打不着 */
  private def truce(me: ActorView, a: ActorView): Boolean =
    view.map.exists(Look.truce(_, me.look, me.cell, a.look, a.cell, catalog.isGuard))

  /**
   * 自己的攻击模式让不让打 a（玩家或宝宝，#1438）：和服务端 Justice.permits 共用 Look.modeAllows，这里只给队伍名单和视野里的人。
   * 红名要主人在视野里才认得出（认不出当不是，服务端照样为准）。
   */
  private def modeAllows(me: ActorView, a: ActorView): Boolean =
    Look.modeAllows(view.attackMode, me.id, me.look, a.id, a.look, view.group.members.contains, kin, actor(_).map(_.look))

  /** 和我同会或联盟的人（#1603，行会攻击模式不打）：看视野里同名玩家外观上的行会；不在视野的认不出，服务端照样为准 */
  private def kin(name: String): Boolean =
    view.guild.exists(g => view.actors.values.exists(_.look match
      case h: Look.Human => h.name == name && h.guild.exists(t => g.kin(t.guild))
      case _             => false))

  /**
   * 头顶名字按行会关系换色的玩家（#1603，原版 GetCharColor + GetGuildRelation）：自己的行会在打行会战时，
   * 自己和对方都在安全区外、对方不是红名：本会、联盟的人蓝名，打着仗的行会的人橙名。没有行会战时不变色（同原版）。
   */
  private def guildTies: Map[ActorId, mir.model.GuildTie] =
    (for
      g   <- view.guild if g.wars.nonEmpty
      me  <- self
      map <- view.map if !mir.rules.SafeZone.covers(map, me.cell)
    yield actors.iterator.flatMap { a =>
      a.look match
        case h: Look.Human if a.id != me.id && h.isPerson && h.pk != mir.rules.PkStanding.Red && !mir.rules.SafeZone.covers(map, a.cell) =>
          h.guild.flatMap { t =>
            if t.guild == g.name then Some(mir.model.GuildTie.Same)
            else if g.allies.contains(t.guild) then Some(mir.model.GuildTie.Ally)
            else Option.when(g.atWarWith(t.guild))(mir.model.GuildTie.War)
          }.map(a.id -> _)
        case _ => None
    }.toMap).getOrElse(Map.empty)

  /** 自己人（治疗、加防的对象）：活着的别的玩家和宝宝，和服务端 SpellCtx.isFriend 同一条 Look.ally（人机一边不算）。 */
  def isFriend(a: ActorView): Boolean =
    !a.dead && self.exists(me => me.id != a.id && Look.ally(me.look, a.look, catalog.isGuard))

  /**
   * 此刻哪些格子能走进去：地形能走、没有别的玩家或 NPC 站着——人物穿怪，怪（含宝宝）不挡路（#1240，
   * 和服务端 Placement.walkableFor 同一条规则；按看得到的算，服务端最终判定）。
   * 先把站人的格子收成集合，寻路时反复查也不慢。
   */
  def passable: Cell => Boolean =
    val taken = actors.iterator.filter(a => !a.dead && !view.me.contains(a.id) && a.look.blocksPlayers).map(_.cell).toSet
    c => map.exists(_.terrain.walkable(c)) && !taken.contains(c)

  /**
   * 挖矿（#1286）：在矿区地图上、手上是有持久的鹤嘴锄时，身边挡路的格子（矿壁）朝哪个方向——先看正朝着的，再按方向顺序找；
   * 不是矿区、没拿鹤嘴锄或身边没有为空（别的图上攻击键照常找怪）。
   */
  def rockToDig: Option[Dir] = rocksAround.headOption

  /** 同上，身边全部能挖的方向（正朝着的在前）。 */
  def rocksAround: List[Dir] =
    (for
      me   <- self
      md   <- map
      _    <- view.map.flatMap(catalog.map).filter(_.has(mir.data.MapFlag.Mine))
      wpn  <- view.worn.get(mir.model.EquipSlot.Weapon) if wpn.dura > 0
      d    <- catalog.item(wpn.name) if mir.rules.Mining.isPickaxe(d)
    yield (me.dir :: Dir.values.toList).distinct.filter { d =>
      val c = me.cell.step(d)
      md.terrain.inside(c) && !md.terrain.walkable(c)
    }).getOrElse(Nil)

  /** 清掉放完的特效（画面每帧画时清；画面停了由后台节拍清，免得后台挂几个小时特效越攒越多，#1510） */
  def tidy(local: Double): Unit = fx = fx.prune(clock.now(local), local)

  def scene(local: Double): Option[Scene] =
    for
      md <- map
      me <- view.me
    yield
      val now = clock.now(local)
      tidy(local)
      Scene(
        md, me, actors, view.ground.values, view.fields.values, fx, locked, hovered,
        meInvisible = Pilot.selfHidden(view, catalog, now),
        server = now, local = local, options = options, upgrades = groundUpgrades, ties = guildTies
      )

  // ---------------- 发：走路 ----------------

  /**
   * 朝 dir 走一步（run 且两格都空就跑）；正前方走不了试左右偏一点。走成了返回 true。
   * 没准备好（上一步没回音、还在动作里）返回 false，什么也不发。
   */
  def walk(dir: Dir, run: Boolean): Boolean =
    val now = serverNow
    self.filter(s => !s.dead && map.isDefined && canAct(s, now)) match
      case None => false
      case Some(s) =>
        val tries = (if run then List(dir -> true) else Nil) ++ List(0, 1, -1, 2, -2).map(k => dir.turn(k) -> false)
        val free  = passable
        tries.find((d, r) => (1 to (if r then 2 else 1)).forall(k => free(s.cell.step(d, k)))) match
          case Some((d, r)) =>
            val (m, cmd) = motion.step(s, d, r, now)
            motion = m
            send(cmd)
            true
          case None =>
            if s.dir != dir then send(GameCmd.Turn(dir))
            false

  /** 自己在做的攻击、施法等动作完了没、服务端不再忙了没（忙的时候来的攻击被丢、走路被拉回，#1321）。 */
  def actionDone(s: ActorView, now: Millis): Boolean = pace.ready(s.action, hitInterval, now)

  /** 能做下一个动作了：上一步走完、服务端也回了，攻击、施法也做完了。不满足时发的动作服务端会丢掉或拉回。 */
  def canAct(s: ActorView, now: Millis): Boolean = motion.ready(now, view.self) && actionDone(s, now)

  /** 能放下一个魔法了：能做动作，而且离上一个魔法够了施法间隔（#1525）。 */
  def canSpell(s: ActorView, now: Millis): Boolean = canAct(s, now) && pace.spellReady(s.action, spellInterval, now)

  /** 朝 dir 出一刀（挖矿也是它）：调用方先确认 actionDone。 */
  def attack(dir: Dir, target: Option[ActorId]): Unit =
    send(GameCmd.Attack(dir, target))
    revealedAt = Some(serverNow)
    pace = pace.sent(serverNow, Pace.hitBusyMs(hitInterval))

  /**
   * 放技能。看得出服务端会收（进施法动作的魔法、不在冷却、蓝够、不忙）就从现在起按施法间隔排下一个动作；
   * 其余等服务端的动作回来再算（猜错了会白卡住走路一会儿）。quiet：放不出来服务端不回原因（挂机自动放的）。
   */
  def cast(skill: SkillId, target: Option[ActorId], cell: Cell, quiet: Boolean = false): Unit =
    val now = serverNow
    val likely = self.exists(canSpell(_, now)) && castable(skill, now)
    send(GameCmd.Cast(skill, target, cell, quiet))
    // 隐身术放出来不现身，别的出手都现身（服务端 Combat.reveal）
    if !Skill.of(skill).contains(Skill.Invisible) then revealedAt = Some(now)
    if likely then pace = pace.spellSent(now, spellInterval)

  private def castable(id: SkillId, now: Millis): Boolean =
    (for
      s     <- Skill.of(id) if s.use == SkillUse.Spell
      known <- view.skills.find(_.id == id)
      d     <- catalog.skill(id)
      mp    <- view.stats.map(_.mp.value)
    yield view.cooldowns.get(id).forall(_ <= now) && mp >= SkillCost.mana(d, known.level) && mir.auto.Pilot.hasReagent(view, catalog, s))
      .getOrElse(false)

  private def hitInterval: Int = view.stats.fold(Rules.HitIntervalBaseMs)(_.stats.hitInterval)
  private def spellInterval: Int = view.stats.fold(Pace.SpellIntervalMs)(_.stats.spellInterval)

object GameClient:
  val RecentKeep = 20

  /**
   * 地上出现好装备的聊天栏提示：入了档的（#1301）如「[掉落] 裁决之杖（祖玛）在 (123,45)」，
   * 小极品（#1628；special 是总点数，#1656 起名字里带「(极品+N)」）如「[极品] 炙火剑(极品+3) 在 (123,45)」、「[极品] 裁决之杖(极品+2)（祖玛）在 …」；
   * 入档的极品也带名字后缀；listed（#1715：自动捡「特殊」名单里的、且勾着「特殊」）如「[掉落] 沃玛号角 在 (123,45)」；都不是为空。
   */
  /**
   * 地上一件东西该不该提示（按装备档位的那一档、按「特殊」勾）：归「特殊」类的（AutoRules.pickupClass，如麻痹戒指）只看「特殊」勾，
   * 不再按档位（#1737：原来两边各判各的，取消「特殊」照样按星王档提示）；其余按档位（GearTiers.worthAnnouncing，不知道自己职业不提示）。
   */
  def alertOf(d: mir.data.ItemDef, s: mir.model.CharSettings, me: Option[mir.model.Job]): (Option[GearTier], Boolean) =
    AutoRules.pickupClass(d) match
      case PickupClass.Special => (None, s.pickupSpecial)
      case _                   => (me.flatMap(GearTiers.worthAnnouncing(d, s.pickupTiers, _)), false)

  def dropHint(name: ItemName, bonus: Option[ItemBonus], tier: Option[GearTier], special: Option[Int], listed: Boolean, at: Cell): Option[String] =
    val head  = if special.isDefined then "[极品]" else "[掉落]"
    val shown = RandomUpgrade.shownName(name, bonus) + tier.fold(" ")(t => s"（${t.label}）")
    Option.when(tier.isDefined || special.isDefined || listed)(s"$head ${shown}在 (${at.x},${at.y})")

  /** boss 进入视野的提示（#1323），如「[BOSS] 沃玛教主出现在你东北方 (123,45)」；不知道自己在哪就不写方向 */
  def bossHint(name: MonsterName, me: Option[Cell], at: Cell): String =
    val where = me.fold("")(c => s"在你${bearing(c, at)}")
    s"[BOSS] ${name.value}出现$where (${at.x},${at.y})"

  /** 从 from 看 to 在哪个方向（地图 y 向下为南）：八个方向各占 45°，重合时是「身边」。 */
  def bearing(from: Cell, to: Cell): String =
    val dx = to.x - from.x
    val dy = to.y - from.y
    val ns = if dy < 0 then "北" else "南"
    val ew = if dx > 0 then "东" else "西"
    val (ax, ay) = (math.abs(dx).toDouble, math.abs(dy).toDouble)
    val Tan22 = 0.4142 // 斜向与正向的分界 tan 22.5°
    if dx == 0 && dy == 0 then "身边"
    else if ay <= ax * Tan22 then s"${ew}边"
    else if ax <= ay * Tan22 then s"${ns}边"
    else s"$ew${ns}方"
