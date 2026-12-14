package mir.client.ui

import mir.client.input.Pt
import mir.core.ItemUid
import mir.model.{ItemInstance, ItemPlace, Shelf}
import mir.protocol.{GameCmd, ShelfOp, StorageAccess, Tone}
import mir.rules.{PocketStorage, RandomUpgrade, Shelves}

/**
 * 仓库窗（#1487 随身仓库；#1961 改成包裹那样的格子 + 分页，NPC 仓库也用它）：在包裹左边打开。随身仓库是包裹「仓库」键（电脑 J 键），
 * NPC 仓库是仓库 NPC 对话里的「打开仓库」，两处是同一个仓库。
 *
 * 左边一列是页签：第一页「默认」，下面是自建的页，最下面「＋ 新建」；一次显示 6 个，多了用页签列下面的 ▲▼ 翻。点一页切过去；
 * 选着自建页时格子下面有「改名」「删除」键（再点一下选着的页签也弹这两项；删了东西退回「默认」页）。右边是这一页的格子（6×5，多了用 ▲▼ 翻）。
 * - 存：电脑拿起包裹里的物品点进格子（存进这一页）或点到某个页签上（存进那一页），或按住 Ctrl 点包裹里的物品；
 *   手机点包裹物品选「存仓库」（存进正在看的页）。成叠的先问存几个。
 * - 取：电脑双击格子里的物品，或点一下拿起再点包裹；手机点物品选「取回」。
 * - 挪页：电脑点一下拿起，点到别的页签上；手机点物品选「移到…」。
 * 随身仓库打过人或挨过打之后一段时间不能存取（PocketStorage，服务端同一条），窗口里显示还剩几秒；挪页、管页不受限。
 *
 * 手机上整个窗口按触屏倍数放大（#1968，同行会窗：倍数取 ctlScale 和「右边还放得下包裹」的较小者），包裹跟着往右挪（outerWidth）。
 * 下面的版面都写窗口里的坐标（左上角 0,0、放大前），画时整体放大，点按、说明框位置经 scr 换成界面坐标。
 */
final class StorageWindow(ui: ClassicUi) extends ToggleWindow:
  import StorageWindow.*
  import ui.{catalog, g}

  /** 在哪儿开的（随身 / 某个仓库 NPC） */
  private var access: StorageAccess = StorageAccess.Pocket
  /** 正在看哪一页（名字；这页没了就看默认页） */
  private var current: String = Shelf.Default
  /**
   * 刚新建、改名的页（名字，发出时的各页名）：服务端回来（各页里出现这个名字）就切过去；各页变了却没有它（被拒、别处改了）就作罢（#1968）。
   * 在那之前不把「正在看的页」退回默认页。
   */
  private var pending = Option.empty[(String, List[String])]
  /** 页签列从第几个开始显示（页多了上下翻） */
  private var tabTop = 0
  /** 格子翻到第几屏 */
  private var screen = 0
  /** 电脑：拿起的仓库里的一件（编号） */
  private var lifted = Option.empty[ItemUid]

  def origin: Pt = Pt(ui.safe.left, 0)

  /** 放大倍数：电脑 1；手机按触屏倍数放大，右边要放得下包裹、上下放得下（#1968） */
  def scale: Double =
    val room = math.min((ui.W - ui.safe.left - ui.safe.right - BagWindow.Width - BagWindow.StorageGap) / Width, (ui.H - 8) / Height)
    math.max(1.0, math.min(ui.ctlScale, room))

  /** 窗口在界面上占多宽（包裹摆在它右边） */
  def outerWidth: Double = Width * scale

  /** 窗口里的坐标 → 界面坐标 */
  private def scr(r: Rect): Rect =
    val o = origin
    val s = scale
    Rect(o.x + r.x * s, o.y + r.y * s, r.w * s, r.h * s)

  /** 界面上的一点 → 窗口里的坐标 */
  private def local(p: Pt): Pt =
    val o = origin
    val s = scale
    Pt((p.x - o.x) / s, (p.y - o.y) / s)

  /** 在某处打开（随身仓库、仓库 NPC） */
  def openAt(a: StorageAccess): Unit =
    access = a
    screen = 0
    lifted = None
    pending = None
    super.show()

  override def show(): Unit = openAt(StorageAccess.Pocket)

  override def close(): Unit =
    super.close()
    lifted = None

  /** 现在的各页（第一页是默认页） */
  private def shelves(m: Me): List[Shelf] = m.view.storage

  /** 正在看的那页 */
  private def page(m: Me): Shelf =
    val all = shelves(m)
    all.find(_.name == current).getOrElse(all.headOption.getOrElse(Shelf(Shelf.Default, Nil)))

  private def title: String = access match
    case StorageAccess.Pocket   => "随身仓库"
    case StorageAccess.AtNpc(_) => "保管物品"

  def draw(m: Me): Unit =
    access match
      // NPC 不在视野里了（走远、换图）：关掉
      case StorageAccess.AtNpc(npc) if !ui.client.view.actors.contains(npc) => close()
      case _ => drawOpen(m)

  private def drawOpen(m: Me): Unit =
    val all   = shelves(m)
    val names = all.map(_.name)
    pending.foreach { (n, before) =>
      if names.contains(n) then
        current = n
        pending = None
        // 刚建、刚改名的页翻到看得见
        val at = names.indexOf(n)
        tabTop = tabTop.min(at).max(at - TabRows + 1)
      else if names != before then pending = None
    }
    if !names.contains(current) && pending.isEmpty then
      current = Shelf.Default
      tabTop = 0
    // 删了页、页数变少：不留空翻
    tabTop = tabTop.min((names.size + 1 - TabRows).max(0)).max(0)
    lifted = lifted.filter(uid => all.exists(_.items.exists(_.uid == uid)))
    val o  = origin
    val pg = page(m)
    ui.area(scr(Rect(0, 0, Width, Height)))
    g.scaled(o.x, o.y, scale) {
      g.frame(Rect(0, 0, Width, Height), "#0e0a06", "#8a6a3a")
      g.text(s"$title（${all.map(_.items.size).sum} 件）", 10, 7, "#ffe08a", bold = true)
      val x = Rect(Width - 24, 4, 20, 18)
      g.frame(x, if ui.isPressed(scr(x)) then "#b8862a" else "#3a2a16", "#c9a060")
      g.text("×", x.x + (x.w - g.width("×")) / 2, x.y + 3, "#ffe08a", bold = true)
      ui.button(Button(scr(x), () => close()))
      waitLeft.foreach(ms => g.text(s"${(ms + 999) / 1000} 秒后才能存取", 150, 7, "#f66", bold = true))
      drawTabs(m, all)
      drawGrid(m, pg)
      drawFooter(pg)
    }

  // ---------------- 页签 ----------------

  /** 页签列里第 i 个（从 0 起，含看不见的）；翻出去看不见的没有 */
  private def tabRect(i: Int): Option[Rect] =
    Option.when(i >= tabTop && i < tabTop + TabRows)(Rect(8, Top + (i - tabTop) * TabH, TabW, TabH - 2))

  private def drawTabs(m: Me, all: List[Shelf]): Unit =
    val canAdd = Shelves.addRefusal(all.map(_.name)).isEmpty
    all.zipWithIndex.foreach { (s, i) => tabRect(i).foreach { r =>
      val on = s.name == current
      g.frame(r, if on then "#b8862a" else if ui.isPressed(scr(r)) then "#5a4220" else "#3a2a16", if on then "#ffe08a" else "#c9a060")
      val n    = Option.when(s.items.nonEmpty)(s.items.size.toString)
      val nW   = n.fold(0.0)(x => g.width(x) + 4)
      // 页名和件数挤不下时页名截短（#1968：宽字的页名和两位数件数会叠在一起）
      g.text(fit(s.name, r.w - 9 - nW), r.x + 5, r.y + (r.h - 12) / 2, if on then "#fff" else "#ffe08a", bold = on)
      n.foreach(x => g.text(x, r.x + r.w - g.width(x) - 4, r.y + (r.h - 12) / 2, "#aaa"))
      ui.hit(scr(r))(clickTab(m, s, scr(r)))
    } }
    if canAdd then tabRect(all.size).foreach { r =>
      g.frame(r, if ui.isPressed(scr(r)) then "#5a4220" else "#20170c", "#8a6a3a")
      g.text("＋ 新建", r.x + 5, r.y + (r.h - 12) / 2, "#c9a060")
      ui.hit(scr(r))(addShelf(m))
    }
    // 页签多了放不下：页签列下面翻
    val entries = all.size + (if canAdd then 1 else 0)
    if entries > TabRows then
      val y = Top + GridRows * CellH + 6
      arrow(Rect(8, y, 31, 20), "▲", () => tabTop = (tabTop - 1).max(0))
      arrow(Rect(43, y, 31, 20), "▼", () => tabTop = (tabTop + 1).min(entries - TabRows))

  /** 名字放进 w 宽：放不下就逐字截短、末尾加「…」（按码点截，表情不拆半） */
  private def fit(name: String, w: Double): String =
    if g.width(name) <= w then name
    else
      // 每个码点的结束位置（Scala.js 没有 String.codePoints 的流），从长到短试
      val ends = Iterator.iterate(0)(i => i + Character.charCount(name.codePointAt(i))).drop(1).takeWhile(_ <= name.length).toVector
      ends.reverseIterator.drop(1).map(e => name.substring(0, e) + "…").find(g.width(_) <= w).getOrElse("…")

  /** 点页签：拿着东西就存进 / 挪到那页；没拿东西点别的页就切过去，点正在看的自建页弹「改名 / 删除」 */
  private def clickTab(m: Me, s: Shelf, r: Rect): Unit =
    (ui.hand, lifted) match
      case (Some(h), _) => dropHand(h, s.name)
      case (None, Some(uid)) =>
        lifted = None
        // 拿起的总是正在看的这页里的（切页要点页签，拿着东西点页签就是挪）
        if s.name != current then ui.send(GameCmd.Shelve(ShelfOp.Move(uid, s.name)))
      case (None, None) =>
        if s.name != current then
          current = s.name
          screen = 0
        else if Shelves.fixedRefusal(s.name).isEmpty then shelfMenu(s, r)

  private def addShelf(m: Me): Unit =
    val names = shelves(m).map(_.name)
    Shelves.addRefusal(names) match
      case Some(why) => ui.message(why, Tone.Bad)
      case None =>
        ui.ask(s"新建仓库页：输入页名（最多 ${Shelves.nameMax} 个字，如 小极品、药品）", "") { raw =>
          Shelves.name(raw, names) match
            case Left(why) => ui.message(why, Tone.Bad)
            case Right(n) =>
              pending = Some((n, names))
              screen = 0
              ui.send(GameCmd.Shelve(ShelfOp.Add(n)))
        }

  /** 自建页的「改名 / 删除」 */
  private def shelfMenu(s: Shelf, r: Rect): Unit =
    val lines = List(Line(s"「${s.name}」页", Tint.Title), Line(s"${s.items.size} 件东西"))
    ui.itemMenu.show(ItemMenu(lines, List(
      MenuAction("改名", () => renameShelf(s)),
      MenuAction("删除", () => removeShelf(s, r)),
      MenuAction("取消", () => ())
    ), r))

  private def renameShelf(s: Shelf): Unit = ui.me.foreach { m =>
    ui.ask(s"「${s.name}」页改名（最多 ${Shelves.nameMax} 个字）", s.name) { raw =>
      Shelves.name(raw, shelves(m).map(_.name).filterNot(_ == s.name)) match
        case Left(why) => ui.message(why, Tone.Bad)
        case Right(n) =>
          if current == s.name then pending = Some((n, shelves(m).map(_.name)))
          ui.send(GameCmd.Shelve(ShelfOp.Rename(s.name, n)))
    }
  }

  private def removeShelf(s: Shelf, r: Rect): Unit =
    val lines =
      if s.items.isEmpty then List(Line(s"删除「${s.name}」页？", Tint.Title))
      else List(Line(s"删除「${s.name}」页？", Tint.Title), Line(s"里面的 ${s.items.size} 件东西会退回「${Shelf.Default}」页，不会丢"))
    ui.itemMenu.show(ItemMenu(lines, List(
      MenuAction("确定删除", () => ui.send(GameCmd.Shelve(ShelfOp.Remove(s.name)))),
      MenuAction("取消", () => ())
    ), r))

  // ---------------- 格子 ----------------

  private def cellRect(k: Int): Rect =
    Rect(GridX + (k % GridCols) * CellW, Top + (k / GridCols) * CellH, CellW, CellH)

  private def screens(pg: Shelf): Int = math.max(1, (pg.items.size + PerScreen - 1) / PerScreen)

  private def drawGrid(m: Me, pg: Shelf): Unit =
    screen = math.min(screen, screens(pg) - 1)
    val shown = pg.items.slice(screen * PerScreen, (screen + 1) * PerScreen).toVector
    (0 until PerScreen).foreach { k =>
      val r  = cellRect(k)
      val it = shown.lift(k)
      g.frame(r, if it.exists(i => lifted.contains(i.uid)) then "#4a3a1a" else "#1a130a", "#3a2a16")
      it.filterNot(i => lifted.contains(i.uid)).foreach(i => catalog.item(i.name).foreach(d => g.item(d.look, i.count, r.moved(-1, 1))))
      ui.itemHit(scr(r))(clickCell(m, it, scr(r)))
    }

  /** 点一格：拿着包裹里的东西就存进这页；手机点物品弹说明和操作；电脑点一下拿起（再点放下），双击取回 */
  private def clickCell(m: Me, there: Option[ItemInstance], r: Rect): Unit =
    ui.hand match
      case Some(h) => dropHand(h, current)
      case None =>
        there match
          case None => lifted = None
          case Some(it) if ui.touch =>
            ui.clink(it)
            itemMenu(m, it, r)
          case Some(it) =>
            if ui.isDouble(s"storage${it.uid}") then
              lifted = None
              withdraw(it)
            else if lifted.contains(it.uid) then lifted = None
            else
              ui.clink(it)
              lifted = Some(it.uid)

  /** 手机：点了仓库里的一件，弹说明和「取回」「移到…」 */
  private def itemMenu(m: Me, it: ItemInstance, r: Rect): Unit =
    val others = shelves(m).map(_.name).filterNot(_ == current)
    val move   = Option.when(others.nonEmpty)(MenuAction("移到…", () => moveMenu(it, others, r)))
    ui.itemMenu.show(ItemMenu(ui.describe(m, it), MenuAction("取回", () => withdraw(it)) :: move.toList, r))

  private def moveMenu(it: ItemInstance, others: List[String], r: Rect): Unit =
    val picks = others.map(n => MenuAction(n, () => ui.send(GameCmd.Shelve(ShelfOp.Move(it.uid, n)))))
    ui.itemMenu.show(ItemMenu(List(Line(s"把 ${label(it)} 移到哪一页", Tint.Title)), picks :+ MenuAction("取消", () => ()), r))

  /** 格子下面：自建页的「改名」「删除」键（#1961 用户 12-14 反映找不到删除）、第几屏、翻屏 */
  private def drawFooter(pg: Shelf): Unit =
    val y = Top + GridRows * CellH + 6
    if Shelves.fixedRefusal(pg.name).isEmpty then
      val ren = Rect(GridX, y, 38, 20)
      val del = Rect(GridX + 42, y, 38, 20)
      arrow(ren, "改名", () => renameShelf(pg))
      arrow(del, "删除", () => removeShelf(pg, scr(del)))
    val n = screens(pg)
    if n > 1 then g.text(s"${screen + 1}/$n", GridX + 88, y + 4, "#c9a060")
    arrow(Rect(Width - 64, y, 26, 20), "▲", () => screen = math.max(0, screen - 1))
    arrow(Rect(Width - 34, y, 26, 20), "▼", () => screen = math.min(screens(pg) - 1, screen + 1))

  /** 窗口里的一个文字键（r 是窗口里的坐标，在 g.scaled 里画） */
  private def arrow(r: Rect, label: String, act: () => Unit): Unit =
    g.frame(r, if ui.isPressed(scr(r)) then "#b8862a" else "#3a2a16", "#c9a060")
    g.text(label, r.x + (r.w - g.width(label)) / 2, r.y + 4, "#ffe08a")
    ui.button(Button(scr(r), act))

  /** 滚轮翻格子（电脑）：滚在格子上才算；接了返回 true */
  def wheel(p: Pt, deltaPx: Double): Boolean =
    val q    = local(p)
    val grid = Rect(GridX, Top, GridCols * CellW, GridRows * CellH)
    isOpen && grid.contains(q.x, q.y) && {
      ui.me.foreach(m => screen = (screen + (if deltaPx > 0 then 1 else -1)).max(0).min(screens(page(m)) - 1))
      true
    }

  /** 电脑悬停：格子里的物品说明，页签怎么用 */
  override def hover(m: Me, p: Pt): Option[List[Line]] =
    val q   = local(p)
    val pg  = page(m)
    val all = shelves(m)
    val cell = (0 until PerScreen).find(k => cellRect(k).contains(q.x, q.y)).flatMap(k => pg.items.lift(screen * PerScreen + k))
    cell.map(ui.describe(m, _)).orElse {
      all.indices.find(i => tabRect(i).exists(_.contains(q.x, q.y))).map { i =>
        val s = all(i)
        List(Line(s"「${s.name}」页（${s.items.size} 件）", Tint.Title)) ++
          (if Shelves.fixedRefusal(s.name).isEmpty then List(Line("选着时下面有「改名」「删除」（删了东西退回「默认」页），再点一下页签也行")) else Nil) ++
          List(Line("拿着东西点这里：存进 / 挪到这一页"))
      }
    }

  /** 电脑：拿起的那件跟着鼠标画（ClassicUi 在所有窗口之后调，盖在包裹上面） */
  def drawLifted(m: Me): Unit =
    for
      uid <- lifted
      if isOpen && !ui.touch
      it  <- shelves(m).iterator.flatMap(_.items).find(_.uid == uid)
      d   <- catalog.item(it.name)
    do g.item(d.look, it.count, Rect(ui.mouse.x - 20, ui.mouse.y - 16, 40, 32))

  /** 电脑：拿着仓库里的东西点包裹、快捷栏：取回。接了返回 true */
  def dropLiftedOnBag(): Boolean =
    lifted.flatMap(uid => ui.me.flatMap(shelves(_).iterator.flatMap(_.items).find(_.uid == uid))) match
      case Some(it) =>
        lifted = None
        withdraw(it)
        true
      case None => false

  /** 电脑：手上拿着仓库里的一件（这时不弹悬停说明） */
  def lifting: Boolean = isOpen && lifted.isDefined

  /** 右键：放下拿起的那件。接了返回 true */
  def cancelLift(): Boolean =
    val had = lifted.isDefined
    lifted = None
    had

  // ---------------- 存、取 ----------------

  /** 还要等多少毫秒才能用；能用为空（只有随身仓库有这个限制） */
  private def waitLeft: Option[Long] = access match
    case StorageAccess.Pocket   => PocketStorage.waitMs(ui.client.view.status.brawlAt, ui.client.serverNow)
    case StorageAccess.AtNpc(_) => None

  /** 能用就做，不能用提示原因（和服务端同一条） */
  private def whenUsable(f: => Unit): Unit = access match
    case StorageAccess.Pocket   => PocketStorage.refusal(ui.client.view.status.brawlAt, ui.client.serverNow).fold(f)(ui.message(_, Tone.Bad))
    case StorageAccess.AtNpc(_) => f

  private def withdraw(it: ItemInstance): Unit = whenUsable {
    ui.askCount(it, s"取回 ${RandomUpgrade.shownName(it)}", _ => None, n => ui.send(GameCmd.Withdraw(access, it.uid, Some(n))))
  }

  /** 存一件（包裹或快捷栏里的）进正在看的页：成叠的先问几个 */
  def deposit(it: ItemInstance): Unit = depositTo(it, current)

  private def depositTo(it: ItemInstance, shelf: String): Unit = whenUsable {
    val to = Option.unless(shelf == Shelf.Default)(shelf)
    if ui.deal.offers(it.uid) then ui.message("交易栏里的东西先拿回来再存", Tone.Bad)
    else ui.askCount(it, s"存进「$shelf」页 ${RandomUpgrade.shownName(it)}", _ => None, n => ui.send(GameCmd.Deposit(access, it.uid, Some(n), to)))
  }

  /** 拿着包裹里的东西点进格子或页签 */
  private def dropHand(h: Hand, shelf: String): Unit =
    ui.hand = None
    h.from match
      case ItemPlace.Worn(_) => ui.message("先把装备脱下来放进包裹", Tone.Bad)
      case _                 => depositTo(h.item, shelf)

  /** 手机点包裹、快捷栏里的物品：窗口开着时加「存仓库」（存进正在看的页） */
  def bagActions(it: ItemInstance): List[MenuAction] =
    if isOpen then List(MenuAction(if current == Shelf.Default then "存仓库" else s"存进「$current」", () => deposit(it))) else Nil

object StorageWindow:
  /** 窗口大小（放大前；包裹摆在它右边，outerWidth） */
  val Width  = 308.0
  val Height = 222.0
  /** 页签和格子的顶边 */
  private val Top   = 28.0
  /** 页签列：宽、每个高 */
  private val TabW  = 66.0
  private val TabH  = 24.0
  /** 页签列一次显示几个（含「＋ 新建」），和格子一样高 */
  private val TabRows = 6
  /** 格子：左边、列数行数、格子大小（同包裹） */
  private val GridX    = 80.0
  private val GridCols = 6
  private val GridRows = 5
  private val CellW    = 36.0
  private val CellH    = 32.0
  private val PerScreen = GridCols * GridRows

  /** 名字（成叠带数量、装备带极品） */
  def label(it: ItemInstance): String = if it.count > 1 then s"${it.name.value} ×${it.count}" else RandomUpgrade.shownName(it)
