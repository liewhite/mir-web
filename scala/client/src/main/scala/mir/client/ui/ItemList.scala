package mir.client.ui

import mir.client.input.Pt
import mir.data.ItemDef
import mir.model.ItemInstance

/** 物品列表一行：商店的商品或仓库里的一件；act 是双击（手机点开菜单里的按钮）做的事。 */
final case class MenuRow(name: String, col1: String, col2: String, defn: ItemDef, item: Option[ItemInstance], act: MenuAction)

/** 列表的表头：标题、第一列、第二列（空 = 不画第二列）。 */
final case class ListHeads(title: String, col1: String, col2: Option[String])

/**
 * 原版物品列表框（FState.pas DMenuDlg，prguse 385，308×205）：商人买东西、仓库取东西（NPC 那里和随身仓库，#1487）共用。
 * 电脑点一行选中、双击（或点「确定」）做这一行的事；手机点一行弹说明和按钮。上下翻页，一页 MaxRows 行。
 */
final class ItemList(ui: ClassicUi):
  import ItemList.*
  import ui.g

  private var top   = 0
  private var index = -1

  /** 换了列表（换页面、重新打开）：回到第一页、不选中 */
  def reset(): Unit =
    top = 0
    index = -1

  def frame(o: Pt): Rect = Rect(o.x, o.y, Width, Height)

  /** keepOpen：手机菜单做完留着（连续买药）；close：右上角关闭键 */
  def draw(m: Me, o: Pt, heads: ListHeads, rows: Vector[MenuRow], keepOpen: Boolean, close: () => Unit): Unit =
    val x = o.x
    val y = o.y
    ui.area(frame(o))
    g.img(Gfx.Main, 385, x, y)
    g.text(heads.title, x + 19, y + 11)
    g.text(heads.col1, x + 156, y + 11)
    heads.col2.foreach(g.text(_, x + 245, y + 11))
    rows.zipWithIndex.slice(top, top + MaxRows).foreach { (r, i) =>
      val row   = i - top
      val ly    = y + 32 + row * LineH
      val color = if i == index then "#f00" else "#fff"
      if i == index then g.text("•", x + 10, ly, color)
      g.text(r.name, x + 19, ly, color)
      g.text(r.col1, x + 156, ly, color)
      if heads.col2.isDefined then g.text(r.col2, x + 245, ly, color)
      val rr = rowRect(o, row)
      ui.hit(rr) {
        if ui.touch then
          index = i
          ui.itemMenu.show(ItemMenu(Describe.itemLines(ui.catalog, r.defn, r.item, m.job, m.stats, None), List(r.act), rr, keepOpen))
        else
          if index == i && ui.isDouble(s"menu$i") then r.act.run() else ui.isDouble(s"menu$i"): Unit
          index = i
      }
    }
    ui.button(Button(Rect(x + 43, y + 175, 24, 24), () => top = math.max(0, top - MaxRows), img = Some(388), always = true))
    ui.button(Button(Rect(x + 90, y + 175, 24, 24), () => if top + MaxRows < rows.size then top += MaxRows, img = Some(387), always = true))
    ui.button(Button(Rect(x + 215, y + 171, 44, 16), () => rows.lift(index).foreach(_.act.run()), img = Some(386), always = true))
    ui.button(Button(Rect(x + 291, y, 16, 23), close, img = Some(64)))

  /** 电脑上鼠标停在某行：那件东西的说明 */
  def hover(m: Me, p: Pt, o: Pt, rows: Vector[MenuRow]): Option[List[Line]] =
    rows.zipWithIndex.slice(top, top + MaxRows).find((_, i) => rowRect(o, i - top).contains(p.x, p.y))
      .map((r, _) => Describe.itemLines(ui.catalog, r.defn, r.item, m.job, m.stats, None))

  private def rowRect(o: Pt, row: Int): Rect = Rect(o.x + 14, o.y + 32 + row * LineH, 265, LineH)

object ItemList:
  /** 行高、一页几行 */
  val LineH   = 14.0
  val MaxRows = 10
  val Width   = 308.0
  val Height  = 205.0
