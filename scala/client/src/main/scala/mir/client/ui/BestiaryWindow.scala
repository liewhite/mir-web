package mir.client.ui

import mir.model.MonsterRank
import mir.rules.Bestiary
import mir.rules.Bestiary.{Entry, Section}

/**
 * 怪物图鉴窗口（#1384，用户 11-27 要求）：沃玛寺庙及更高级地图里每种怪的身板、刷在哪、多久刷、掉什么装备和书。
 * 原版没有，画成和传送窗口同色调的面板，按触屏倍数放大；左上角「图鉴」键或 G 键打开。
 * 三层：选地区 → 选怪（boss 在前、金字）→ 这种怪的说明（左栏身板和刷新，右栏掉落；太长分页）。右上角「返回」回上一层。
 * 内容全部由 mir.rules.Bestiary 从游戏数据和本服规则现算，文字在 BestiaryText。
 */
final class BestiaryWindow(ui: ClassicUi) extends ToggleWindow:
  import BestiaryWindow.*
  import ui.g

  /** 算一次要扫全部怪和爆率，留着用；换了数值表（#1452，经验、爆率表 drops.tsv）就重算 */
  private var built = Option.empty[(mir.tuning.Tables, List[Section])]
  private def sections: List[Section] = built match
    case Some((t, s)) if t eq mir.tuning.Tuning.current => s
    case _ =>
      val t = mir.tuning.Tuning.current
      val s = Bestiary.build(ui.catalog)
      built = Some(t -> s)
      s

  private enum View:
    case Shelves
    case Monsters(section: Section)
    case Detail(section: Section, entry: Entry)

  private var view = View.Shelves
  private var page = 0

  override def show(): Unit =
    super.show()
    go(View.Shelves)

  private def go(v: View): Unit =
    view = v
    page = 0

  private def back(): Unit = view match
    case View.Shelves          => close()
    case View.Monsters(_)      => go(View.Shelves)
    case View.Detail(s, _)     => go(View.Monsters(s))

  /** 一个可点的格子：文字、副标题、颜色 */
  private final case class Cell(label: String, sub: String, color: String, onClick: () => Unit)

  def draw(m: Me): Unit =
    val want = ui.ctlScale
    val s    = math.min(want, math.min((ui.W - 8) / W, (ui.H - 8) / H))
    val o    = ui.dialogOrigin(W * s, H * s)
    def toUi(r: Rect) = Rect(o.x + r.x * s, o.y + r.y * s, r.w * s, r.h * s)
    ui.area(toUi(Rect(0, 0, W, H)))
    val (title, pages, body) = view match
      case View.Shelves     => grid("怪物图鉴：选地区", sections.map(shelfCell))
      case View.Monsters(sec) => grid(s"怪物图鉴：${sec.label}", sec.entries.map(monsterCell(sec, _)))
      case View.Detail(sec, e) => detail(sec, e)
    page = math.min(page, pages - 1)
    val closeBtn = Rect(W - 50, 4, 46, 30)
    val keys: List[(Rect, String, () => Unit)] =
      List((closeBtn, "关闭", () => close())) ++
        Option.when(view != View.Shelves)((Rect(closeBtn.x - 52, 4, 46, 30), "返回", () => back())).toList ++
        Option.when(pages > 1)(List(
          (Rect(closeBtn.x - 52 - 76, 4, 34, 30), "‹", () => page = math.max(0, page - 1)),
          (Rect(closeBtn.x - 52 - 38, 4, 34, 30), "›", () => page = math.min(pages - 1, page + 1))
        )).toList.flatten
    val cells = body(page)
    g.scaled(o.x, o.y, s) {
      g.frame(Rect(0, 0, W, H), "rgba(16,11,6,.96)", "#8a6a3a")
      g.text(title, Pad + 4, 13, "#ffe08a", bold = true)
      if pages > 1 then
        val p = s"${page + 1}/$pages"
        g.text(p, closeBtn.x - 52 - 76 - 6 - g.width(p), 13, "#c0c0c0")
      keys.foreach { (r, label, _) =>
        g.frame(r, if ui.isPressed(toUi(r)) then "#7a5a2a" else "#3a2a16", "#c9a060")
        g.text(label, r.x + (r.w - g.width(label)) / 2, r.y + (r.h - 14) / 2 + 1, "#ffe08a", bold = true)
      }
      cells.foreach { (r, c) =>
        g.frame(r, if ui.isPressed(toUi(r)) then "#7a5a2a" else "#3a2a16", "#c9a060")
        val text = fit(c.label, r.w - 8)
        g.text(text, r.x + (r.w - g.width(text)) / 2, r.y + 4, c.color, bold = true)
        g.text(c.sub, r.x + (r.w - g.width(c.sub)) / 2, r.y + 20, "#a89870")
      }
    }
    view match
      case View.Detail(sec, e) => g.scaled(o.x, o.y, s)(drawDetail(sec, e))
      case _                   => ()
    keys.foreach((r, _, act) => ui.button(Button(toUi(r), act)))
    cells.foreach((r, c) => ui.button(Button(toUi(r), c.onClick)))

  /** 按格子分页：返回标题、页数、第几页的格子位置 */
  private def grid(title: String, all: List[Cell]): (String, Int, Int => List[(Rect, Cell)]) =
    val per   = Cols * Rows
    val pages = math.max(1, (all.size + per - 1) / per)
    val at = (p: Int) =>
      all.slice(p * per, (p + 1) * per).zipWithIndex.map { (c, i) =>
        Rect(Pad + (i % Cols) * (CellW + Gap), Head + (i / Cols) * (CellH + Gap), CellW, CellH) -> c
      }
    (title, pages, at)

  private def shelfCell(sec: Section): Cell =
    val bosses = sec.entries.count(_.rank == MonsterRank.Boss)
    val sub    = s"${sec.entries.size} 种怪" + (if bosses > 0 then s"，$bosses 个 boss" else "")
    Cell(sec.label, sub, "#fff", () => go(View.Monsters(sec)))

  private def monsterCell(sec: Section, e: Entry): Cell =
    val boss = e.rank == MonsterRank.Boss
    Cell(BestiaryText.label(sec, e), s"${e.stats.level} 级" + (if boss then "  boss" else ""), if boss then "#ffd96b" else "#fff",
      () => go(View.Detail(sec, e)))

  /** 说明页的两栏（折好行），按页切 */
  private def columns(sec: Section, e: Entry): (List[Line], List[Line]) =
    (g.wrap(BestiaryText.profile(sec, e), LeftW), g.wrap(BestiaryText.loot(e), RightW))

  private def detail(sec: Section, e: Entry): (String, Int, Int => List[(Rect, Cell)]) =
    val (l, r) = columns(sec, e)
    val pages  = math.max(1, math.max((l.size + Lines - 1) / Lines, (r.size + Lines - 1) / Lines))
    (s"怪物图鉴：${sec.label}", pages, _ => Nil)

  private def drawDetail(sec: Section, e: Entry): Unit =
    val (l, r) = columns(sec, e)
    def col(lines: List[Line], x: Double): Unit =
      lines.slice(page * Lines, (page + 1) * Lines).zipWithIndex.foreach { (ln, i) =>
        g.text(ln.text, x, Head + i * LineH, ln.tint.color)
      }
    g.rect(Pad + LeftW + ColGap / 2, Head, 1, H - Head - Pad, "#4a3a22")
    col(l, Pad + 4)
    col(r, Pad + LeftW + ColGap)

  /** 放不下就截掉尾巴 */
  private def fit(label: String, w: Double): String =
    Iterator.iterate(label)(_.dropRight(1)).find(t => t.length <= 2 || g.width(t) <= w).getOrElse(label)

object BestiaryWindow:
  val Pad    = 10.0
  val Head   = 40.0
  val Cols   = 4
  val Rows   = 7
  val CellW  = 146.0
  val CellH  = 36.0
  val Gap    = 6.0
  val W      = Pad * 2 + Cols * CellW + (Cols - 1) * Gap
  val H      = Head + Rows * (CellH + Gap) - Gap + Pad
  val LineH  = 16.0
  val Lines  = ((H - Head - Pad) / LineH).toInt
  val ColGap = 16.0
  val LeftW  = 290.0
  val RightW = W - Pad * 2 - LeftW - ColGap - 4
