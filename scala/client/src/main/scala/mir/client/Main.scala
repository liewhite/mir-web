package mir.client

import mir.client.assets.{Assets, SpriteStore}
import mir.client.audio.Audio
import mir.client.game.{BadData, ClientEnv, Controller, Freshness, GameClient, LoadTimer, LoginForm}
import mir.client.input.{Input, Joystick}
import mir.client.net.{AccountApi, LocalServer, NetWatch, Retry, WsTransport}
import mir.client.render.{GpuName, Renderer, ViewOptions}
import mir.client.ui.{ClassicUi, Gfx, Insets, Lobby, UiEnv, Viewport}
import mir.core.*
import mir.data.Catalog
import mir.protocol.{Device, DisplayInfo, Release}
import org.scalajs.dom
import org.scalajs.macrotaskexecutor.MacrotaskExecutor.Implicits.*
import zio.json.*

import scala.concurrent.Future
import scala.scalajs.js
import scala.util.control.NonFatal

/**
 * 入口：读游戏数据 → 登录（地址带 ?local 时跳过，在浏览器里跑本地服务端）→ 连服务端 → 选角色 → 主循环。
 * 模块：net（连接、对时、本地服务端）、assets（素材）、render（画面）、audio、input（触屏键盘）、game（客户端状态、意图）、ui。
 */
object Main:
  /** 进图前最多等多久预下载（网络慢也别卡住） */
  val PreloadCapMs = 30000
  /** 对时间隔：也是网络统计的往返采样（#1401 从 10 秒改 5 秒，每分钟 12 个样本） */
  val PingEveryMs  = 5000
  /** 画面停了多久算到了后台、改由后台节拍推进挂机（#1510），和后台节拍的间隔（前台一帧约 16 毫秒） */
  val BackstageAfterMs = 300
  val BackstageTickMs  = 100
  val OptionsKey   = "mir176.options"
  /** sessionStorage（只在本标签页）：上次为服务端哪一版刷新过页面、刷新前在玩哪个角色（#1242） */
  val ReloadedForKey = "mir176.reloadedFor"
  val ResumeKey      = "mir176.resume"
  /** 为新版刷新时加在网址上的参数（值是服务端提交，#1486） */
  val FreshParam     = "r"

  def main(args: Array[String]): Unit =
    BrowserCompat.install()
    val local = new dom.URLSearchParams(dom.window.location.search).has("local")
    cleanUrl()
    if !local then ErrorReport.install()
    // 显卡名要临时建一个 WebGL 上下文：在登录页闲着时取好，别在游戏里第一次报统计时才建、卡一帧（#1968）
    dom.window.setTimeout(() => GpuName.value: Unit, 0)
    Lobby.status("读取游戏数据…")
    // 素材要登录后才给，先登录再读数据（旧版留下的 cookie 新服务端不认，也会走到登录表单）
    val boot =
      for
        form    <- if local then Future.successful(None) else Lobby.ensureLogin()
        loggedIn = dom.window.performance.now()
        _        = Lobby.status("读取游戏数据…")
        data    <- Retry.onNetwork(Lobby.retrying)(() => loadData())
        (assets, text, catalog) = data
        audio   <- Audio.load(assets)
      yield start(catalog, Release.of(text), assets, audio, local, form, loggedIn)
    // 自动重试过程中的失败不上报，只报最终失败（#1422）
    def failed(e: Throwable): Unit =
      ErrorReport.caught("启动", e)
      if Retry.transient(e) then Lobby.bootFailed("网络不通，自动重试也没连上。检查网络后点「重新加载」", offerReload = true)
      else Lobby.bootFailed(s"出错了：${e.getMessage}", offerReload = false)
    // 数据解不开多半是页面旧了（部署前打开、部署后才登录，#1517）：服务端是另一版就刷新成新版，同一版本标签页只自动刷一次
    boot.failed.foreach {
      case e: BadGameData if !local =>
        Assets.serverBuild().foreach { server =>
          val reloadedFor = Option(dom.window.sessionStorage.getItem(ReloadedForKey))
          Freshness.afterBadData(Build.commit, server, reloadedFor) match
            case BadData.Refresh(commit) => reload(commit, None)
            // 刷过还是旧页面（#1553）：不是新 bug，只记一行不带堆栈；按钮带新的 ?r= 再刷一次
            case BadData.StillStale(commit) =>
              ErrorReport.notice("页面为新版刷新过仍是旧脚本（启动时数据解不开）", s"页面 ${Build.commit} 服务端 $commit")
              Lobby.mustReload(
                "游戏已更新，但浏览器还在用旧页面。请点「重新加载」；还不行就按 Ctrl+F5（手机上关掉页面重新打开）。",
                () => reload(commit, None)
              )
            case BadData.Broken => failed(e)
        }
      case e => failed(e)
    }

  /** 游戏数据（game.json）解不开：不是网络问题，重试也没用 */
  final case class BadGameData(reason: String) extends Exception(s"游戏数据有误：$reason")

  /** 素材版本、游戏数据（原文和解好的） */
  private def loadData(): Future[(Assets, String, Catalog)] =
    for
      assets  <- Assets.load()
      text    <- assets.text("data/game.json")
      catalog <- Catalog.decode(text).fold(e => Future.failed(BadGameData(e.toString)), Future.successful)
    yield (assets, text, catalog)

  /**
   * mine：页面自己的版本（本脚本的提交、通讯格式 + 读到的游戏数据），和服务端的比（#1289）；
   * form：出过登录框的经过（带 cookie 回来的没有）；loggedInAt：登录好的时刻（加载计时用）
   */
  private def start(catalog: Catalog, mine: Release, assets: Assets, audio: Audio, local: Boolean, form: Option[LoginForm], loggedInAt: Double): Unit =
    val dataAt   = dom.window.performance.now()
    val touch    = dom.window.matchMedia("(pointer: coarse)").matches
    val canvas   = dom.document.querySelector("#game").asInstanceOf[dom.HTMLCanvasElement]
    val sprites  = SpriteStore(assets, ErrorReport.assetFailed)
    val renderer = Renderer(canvas, sprites, assets, catalog, ErrorReport.assetFailed)
    val joystick = Joystick()
    var view     = Viewport.choose(dom.window.innerWidth, dom.window.innerHeight)
    val device   = Device.of(dom.window.navigator.userAgent, touch)
    def visible  = dom.document.visibilityState == "visible"
    def display  = Some(DisplayInfo(canvas.width, canvas.height, renderer.pixelRatio, GpuName.value))
    val net      = Option.unless(local)(NetWatch(device, dataAt, visible, () => display))
    // 本机素材库里旧版本的图开页一分钟后再清，不和进图抢（#1424）
    dom.window.setTimeout(() => assets.pruneStale(): Unit, 60000)

    // 地图下载要知道自己在哪（预下载周围一屏），client 建好后才有
    var clientRef = Option.empty[GameClient]
    val env = ClientEnv(
      localNow = () => dom.window.performance.now(),
      loadMap = id =>
        catalog.map(id) match
          case None => Future.failed(Exception(s"数据表里没有地图 ${id.value}"))
          case Some(d) =>
            Lobby.status(s"加载地图 ${d.title}…")
            assets.map(id, d.asset).flatMap { md =>
              val center = clientRef.flatMap(_.view.self).map(_.cell).getOrElse(Cell(0, 0))
              val preload = renderer.preloadAround(md, center, (n, total) => Lobby.status(s"加载画面… $n/$total"))
              Future.firstCompletedOf(List(preload, Assets.sleep(PreloadCapMs))).map(_ => md)
            }
      ,
      sound = (id, at, me) => audio.play(id, at, me),
      serverRelease = server => freshen(mine, server, clientRef.flatMap(_.current)),
      refresh = commit => reload(commit, clientRef.flatMap(_.current)),
      load = Option.unless(local)(LoadTimer(device, form, loggedInAt, dataAt)),
      net = net
    )
    val client = GameClient(catalog, env)
    clientRef = Some(client)
    takeResume().foreach(client.resume)
    ErrorReport.playingAs(() => client.self.map(_.look).collect { case h: mir.protocol.Look.Human => h.name })
    val lobby = Lobby(client.send)
    val ctl   = Controller(client)
    def applyOptions(o: ViewOptions): Unit =
      client.options = o
      audio.soundOn = o.soundOn
      audio.music(o.musicOn)
    val uiEnv = UiEnv(
      sound = id => audio.play(id, None, None),
      saveOptions = o =>
        dom.window.localStorage.setItem(OptionsKey, o.toJson)
        applyOptions(o),
      // 退出：重新打开页面回到选人（服务端在断线时存档）
      logout = () => dom.window.location.reload(),
      // 清掉会话 cookie 再重开页面，就从登录画面开始（清没清成都重开：本地模式没有账号接口）
      signOut = () => AccountApi.logout().onComplete(_ => dom.window.location.reload()),
      uiScale = () => view.uiScale
    )
    val ui    = ClassicUi(Gfx(renderer.ctx, sprites), catalog, client, ctl, joystick, lobby, uiEnv, touch)
    client.ui = ui

    applyOptions(loadOptions())
    val input = Input(canvas, renderer, client, ctl, ui, joystick, () => view.uiScale, () => dom.window.innerWidth / view.uiScale)
    // 声音解锁：iOS 只认触摸松开/点击这类手势，所以几种都挂；捕获阶段先于游戏的处理，这一下的攻击声就能放出来（#1180）
    val unlock: js.Function1[dom.Event, Unit] = _ => audio.unlock()
    for ev <- List("pointerdown", "pointerup", "touchend", "click", "keydown") do
      dom.window.addEventListener(ev, unlock, useCapture = true)
    // 切 App 回来：试着恢复声音，不成就等下一次手势
    val wake: js.Function1[dom.Event, Unit] = _ => if dom.document.visibilityState == "visible" then audio.wake()
    dom.document.addEventListener("visibilitychange", wake)
    dom.window.addEventListener("pageshow", wake)
    dom.window.addEventListener("focus", wake)

    def fit(): Unit =
      view = Viewport.choose(dom.window.innerWidth, dom.window.innerHeight)
      renderer.resize(dom.window.innerWidth, dom.window.innerHeight, view.worldZoom)
      val css = dom.window.getComputedStyle(dom.document.documentElement)
      def inset(name: String): Double = css.getPropertyValue(name).trim.stripSuffix("px").toDoubleOption.getOrElse(0.0) / view.uiScale
      ui.safe = Insets(inset("--safe-l"), inset("--safe-r"), inset("--safe-t"), inset("--safe-b"))
    fit()
    dom.window.addEventListener("resize", (_: dom.Event) => fit())
    // iOS 转屏后 innerWidth 有时晚一帧才更新
    dom.window.addEventListener("orientationchange", (_: dom.Event) => dom.window.setTimeout(() => fit(), 300): Unit)

    lobby.status("连接服务器…")
    client.connect(if local then LocalServer(catalog, assets, client.receive) else WsTransport(client.receive))
    // 对时、每分钟的网络统计都走后台也不停的定时（#1510）：后台页面照样按时对时，不被服务端当掉线
    Pulse.every(PingEveryMs)(() => client.ping())
    // 网络和页面状况（#1401）：前后台切换随时记，每分钟报一次
    net.foreach { w =>
      dom.document.addEventListener("visibilitychange", (_: dom.Event) => w.visibility(visible, dom.window.performance.now()))
      Pulse.every(NetWatch.ReportEveryMs)(() => w.minute(dom.window.performance.now()).foreach(client.send))
    }

    // 上一帧画面的时刻：画面停了（页面在后台、窗口被挡住或最小化）就由后台节拍推进挂机和操作（#1510）
    var lastFrameAt = dom.window.performance.now()
    Pulse.every(BackstageTickMs) { () =>
      val t = dom.window.performance.now()
      if t - lastFrameAt > BackstageAfterMs then
        try
          ctl.update()
          client.tidy(t)
        catch case NonFatal(e) => ErrorReport.caught("后台节拍", e)
    }

    // 鼠标样子跟着界面的指针模式（批量卖出时是 $，#1300），变了才改
    var cursor = ""
    // 一帧出错只上报、接着画下一帧（不接住的话异常抛出去就不再约下一帧，画面定住）
    lazy val frame: js.Function1[Double, Unit] = t =>
      val began = dom.window.performance.now()
      lastFrameAt = began
      try
        input.frame()
        ctl.update()
        client.scene(t).foreach(renderer.draw)
        if client.map.isEmpty then
          renderer.ctx.fillStyle = "#000"
          renderer.ctx.fillRect(0, 0, renderer.width, renderer.height)
        renderer.scaleTo(view.uiScale)
        ui.draw(dom.window.innerWidth / view.uiScale, dom.window.innerHeight / view.uiScale, view.ctlScale)
        val want = ui.pointerMode.css
        if want != cursor then
          canvas.style.cursor = want
          cursor = want
      catch case NonFatal(e) => ErrorReport.caught("画面一帧", e)
      // 帧率、卡住按 requestAnimationFrame 的时刻算，每帧耗时是这一帧脚本从头到尾用的时间（#1905）。
      // 先约下一帧再记：记帧出错也不会让画面定住（#1968）
      val spent = dom.window.performance.now() - began
      dom.window.requestAnimationFrame(frame): Unit
      try net.foreach(_.frame(t, spent)) catch case NonFatal(e) => ErrorReport.caught("记帧", e)
    dom.window.requestAnimationFrame(frame): Unit

    DebugHandle.install(client, ctl, renderer, ui)

  /**
   * 服务端是另一版：要马上刷新的现在刷（还在选人、没进游戏的，能接着玩也现在刷，反正不打断什么）；
   * 同一版本标签页只刷一次（见 Freshness）。
   */
  private def freshen(mine: Release, server: Release, playing: Option[CharId]): Freshness =
    val reloadedFor = Option(dom.window.sessionStorage.getItem(ReloadedForKey))
    val verdict = Freshness.judge(mine, server, reloadedFor) match
      case Freshness.Stale if playing.isEmpty => Freshness.Reload
      case v                                  => v
    verdict match
      case Freshness.Reload => reload(server.commit, playing)
      // 刷新过还是旧脚本：不该发生，报给服务端核实是哪种浏览器（#1486；走 HTTP 报错，不吃通讯格式）
      case Freshness.Stuck | Freshness.Stranded =>
        ErrorReport.notice(s"页面为新版刷新过仍是旧脚本（$verdict）", s"页面 ${mine.commit} 服务端 ${server.commit} 通讯格式/数据${if mine.compatible(server) then "兼容" else "不兼容"}")
        if verdict == Freshness.Stranded then
          Lobby.mustReload(
            "游戏已更新，但浏览器还在用旧版页面，进不了游戏。请点「重新加载」；还不行就手动刷新：" +
              "手机微信点右上角「···」选「刷新」，电脑版微信点窗口上方的刷新按钮，或复制网址到浏览器里打开。",
            () => reload(server.commit, playing)
          )
      case Freshness.Current | Freshness.Stale => ()
    verdict

  /**
   * 刷新页面：记下为服务端哪个提交刷的（刷完还对不上就是 Stuck/Stranded）和在玩的角色（刷完接着进）。
   * 不用 location.reload()：网址带上「?r=新提交-此刻」（每次都不同）当成另一个页面打开，不守 no-cache 的内置浏览器（微信电脑版，#1486）也只能重新取页面，
   * 页面里的 main.js 地址又带着服务端的提交（见服务端 IndexPage），脚本也是新取的。启动后由 cleanUrl 把 r 去掉。
   */
  private def reload(forCommit: String, playing: Option[CharId]): Unit =
    val store = dom.window.sessionStorage
    store.setItem(ReloadedForKey, forCommit)
    playing.foreach(id => store.setItem(ResumeKey, id.value.toString))
    Lobby.status("游戏已更新，正在刷新…")
    val url = new dom.URL(dom.window.location.href)
    url.searchParams.set(FreshParam, s"$forCommit-${js.Date.now().toLong}")
    dom.window.location.replace(url.href)

  /** 去掉刷新时加的 ?r=（不重开页面）：之后手动刷新、收藏网址都是干净的地址 */
  private def cleanUrl(): Unit =
    val url = new dom.URL(dom.window.location.href)
    if url.searchParams.has(FreshParam) then
      url.searchParams.delete(FreshParam)
      dom.window.history.replaceState(dom.window.history.state, "", url.href)

  /** 取出刷新前在玩的角色（取一次就删，之后手动刷新照常回选人）。 */
  private def takeResume(): Option[CharId] =
    val store = dom.window.sessionStorage
    val id    = Option(store.getItem(ResumeKey)).flatMap(_.toLongOption).map(CharId(_))
    store.removeItem(ResumeKey)
    id

  private def loadOptions(): ViewOptions =
    Option(dom.window.localStorage.getItem(OptionsKey)).flatMap(_.fromJson[ViewOptions].toOption).getOrElse(ViewOptions())

/**
 * 给自动化测试（browser-cli）看的把手：window.__mir 上读状态摘要、触发操作。只读视野副本、只调公开的意图入口，不绕过协议。
 */
object DebugHandle:
  def install(client: GameClient, ctl: Controller, renderer: Renderer, ui: ClassicUi): Unit =
    val handle = js.Dynamic.literal(
      state = () =>
        js.JSON.parse(
          zio.json.ast.Json.Obj(
            "me"     -> client.self.fold(zio.json.ast.Json.Null)(s => zio.json.ast.Json.Str(s"${s.cell.x},${s.cell.y} hp=${s.hp.value} dead=${s.dead}")),
            "map"    -> client.view.map.fold(zio.json.ast.Json.Null)(m => zio.json.ast.Json.Str(m.value)),
            "loaded" -> zio.json.ast.Json.Bool(client.map.isDefined),
            "locked" -> client.locked.fold(zio.json.ast.Json.Null)(id => zio.json.ast.Json.Num(id.value)),
            "exp"    -> client.view.stats.fold(zio.json.ast.Json.Null)(s => zio.json.ast.Json.Num(s.exp.value)),
            "actors" -> zio.json.ast.Json.Arr(client.actors.toSeq.sortBy(_.id.value).map { a =>
              zio.json.ast.Json.Str(s"${a.id.value} ${a.look.getClass.getSimpleName} ${lookName(a.look)} ${a.cell.x},${a.cell.y} ${a.action.kind} hp=${a.hp.value}/${a.maxHp.value}${if a.dead then " dead" else ""}")
            }*)
          ).toJson
        ),
      stick = (dir: Int, run: Boolean) => ctl.stick(Dir.fromCode(dir), run),
      release = () => ctl.stickReleased(),
      tap = (id: Int) => ctl.tapActor(ActorId(id)),
      attack = () => ctl.attack(),
      goTo = (x: Int, y: Int) => ctl.goTo(Cell(x, y)),
      teleport = (i: Int) => mir.tuning.Tuning.current.teleports.rows.lift(i).foreach(t => client.send(mir.protocol.GameCmd.Teleport(t.ref))),
      cast = (skill: Int) => ctl.castSkill(SkillId(skill)),
      newChar = (name: String, job: Int) =>
        client.send(mir.protocol.SessionCmd.CreateChar(name, mir.model.Job.fromOrdinal(job), mir.model.Sex.Male)),
      enter = (id: Int) => client.enterGame(CharId(id.toLong)),
      cam = () => js.Array(renderer.camX, renderer.camY, renderer.zoom),
      screen = () => ui.screen.toString.takeWhile(_ != '('),
      chat = () => js.Array(ui.chat.map(_.text)*),
      bag = () => js.Array(client.view.bag.flatten.map(_.name.value)*),
      worn = () => js.Array(client.view.worn.toSeq.map((s, i) => s"${s.key}=${i.name.value}")*),
      gold = () => client.view.stats.fold(0L)(_.gold.value),
      sent = () => js.Array(client.recent.filterNot(_.isInstanceOf[mir.protocol.SessionCmd]).map(_.toString)*),
      group = () => ui.run(mir.client.ui.UiAction.Group),
      friends = () => ui.run(mir.client.ui.UiAction.Friends),
      guild = () => ui.run(mir.client.ui.UiAction.Guild),
      trade = () => ui.run(mir.client.ui.UiAction.Trade),
      storage = () => ui.run(mir.client.ui.UiAction.Storage),
      settings = () => ui.run(mir.client.ui.UiAction.Settings),
      /** 弹输入对话框（#1741），确定后把输入的字写进聊天栏 */
      ask = (hint: String, prefill: String) => ui.ask(hint, prefill)(t => ui.message(s"输入了：$t")),
      /** 挂机这会儿在做什么（#1483） */
      chore = () => client.pilot.chore.toString,
      deal = () => client.view.deal.fold("")(_.toString),
      /** 直接发一条指令（协议 JSON，如 {"DealConfirm":{}}）：测试用，照样由服务端判定 */
      cmd = (json: String) =>
        mir.protocol.SessionCmd.clientCmd.decoder.decodeJson(json).fold(e => s"解不开：$e", c => { client.send(c); "ok" })
    )
    dom.window.asInstanceOf[js.Dynamic].__mir = handle

  private def lookName(l: mir.protocol.Look): String = l match
    case h: mir.protocol.Look.Human   => h.name
    case m: mir.protocol.Look.Monster => m.kind.value
    case n: mir.protocol.Look.Npc     => n.merchant.name
