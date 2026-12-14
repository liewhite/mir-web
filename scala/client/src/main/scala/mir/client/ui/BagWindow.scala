package mir.client.ui

import mir.client.input.Pt
import mir.model.{ItemInstance, ItemPlace}
import mir.protocol.GameCmd
import mir.rules.RandomUpgrade

/**
 * 包裹（照 FState.pas DItemBag）：8×N 格、金币、物品信息栏、「使用」框。
 * 商人开着时挪到商人窗右边，随身仓库（#1487）开着时挪到仓库窗右边。
 */
final class BagWindow(ui: ClassicUi) extends ToggleWindow:
  import ui.{catalog, g}

  def origin: Pt =
    val x = if ui.merchant.isOpen then 475 else if ui.storage.isOpen then ui.storage.outerWidth + BagWindow.StorageGap else 0
    Pt(x + ui.safe.left, 0)

  def gridCell(i: Int): Rect =
    val o = origin
    Rect(o.x + 20 + (i % 8) * 36, o.y + 13 + (i / 8) * 32, 36, 32)

  def draw(m: Me): Unit =
    val o = origin
    ui.area(Rect(o.x, o.y, BagWindow.Width, 270))
    g.img(Gfx.Main, 3, o.x, o.y)
    m.view.bag.zipWithIndex.foreach { (slot, i) =>
      val r = gridCell(i)
      slot.filterNot(_ => ui.handFrom(ItemPlace.Bag(i)) || ui.merchant.holds(ItemPlace.Bag(i)))
        .foreach { it =>
          catalog.item(it.name).foreach(d => g.item(d.look, it.count, r.moved(-1, 1)))
          // 放进交易栏的画暗（#1222）
          if ui.deal.offers(it.uid) then g.rect(r.x, r.y, r.w, r.h, DealWindow.Dim)
        }
      ui.itemHit(r)(ui.clickPlace(ItemPlace.Bag(i), ui.client.view.bag.lift(i).flatten, r))
    }
    g.text(Gfx.gold(m.stats.gold.value), o.x + 64, o.y + 185)
    // 物品信息栏（电脑：鼠标停在哪件上，包裹、装备、快捷栏都算）
    ui.itemUnder(m).foreach { it =>
      catalog.item(it.name).foreach { d =>
        g.text(RandomUpgrade.shownName(d.name, it.bonus), o.x + 70, o.y + 215, "#ff0")
        // 说明的前两条（只取括号前的部分）；穿不了的要求标红
        ui.describe(m, it).slice(1, 3).zipWithIndex.foreach { (l, i) =>
          g.text(l.text.takeWhile(_ != '　'), o.x + 70, o.y + 229 + i * 14, l.tint match
            case Tint.Bad     => "#f00"
            case Tint.Upgrade => Tint.Upgrade.color
            case _            => "#fff")
        }
      }
    }
    ui.button(Button(Rect(o.x + 309, o.y + 203, 14, 20), () => close(), img = Some(371)))
    // 原版包裹里的「使用」框：把手上的东西放上去就用
    ui.button(Button(Rect(o.x + 254, o.y + 183, 48, 22), () => ui.hand.foreach(useHand), img = Some(26)))
    // 随身仓库（#1487，原版没有）：开关左边的仓库窗口；开着时按钮点亮
    smallButton(storageRect, "仓库", ui.storage.isOpen, () => ui.run(UiAction.Storage))
    // 出售（#1178 随时出售，#1487 起就是原来的「批量」#1300）：点一下进入，鼠标变 $，点包裹里的物品直接卖；开着时按钮点亮
    smallButton(sellRect, "出售", ui.pointerMode == PointerMode.Sell, () => ui.toggleBulkSell())

  /** 包裹底部原版没有的小按钮（金边棕底，开着的点亮） */
  private def smallButton(r: Rect, label: String, on: Boolean, act: () => Unit): Unit =
    g.frame(r, if on || ui.isPressed(r) then "#b8862a" else "#3a2a16", if on then "#ffe08a" else "#c9a060")
    g.text(label, r.x + (r.w - g.width(label)) / 2, r.y + 4, if on then "#fff" else "#ffe08a", bold = true)
    ui.button(Button(r, act))

  private def storageRect: Rect = Rect(origin.x + 168, origin.y + 183, 40, 22)
  private def sellRect: Rect    = Rect(origin.x + 211, origin.y + 183, 40, 22)

  /** 电脑悬停「仓库」「出售」：说明怎么用 */
  override def hover(m: Me, p: Pt): Option[List[Line]] =
    if storageRect.contains(p.x, p.y) then Some(BagWindow.storageHelp)
    else Option.when(sellRect.contains(p.x, p.y))(List(Line("出售", Tint.Title), Line("点一下进入，鼠标变成 $，点包裹里的物品直接整叠卖掉（不确认）"), Line("再点一下、右键、Esc 或关掉包裹退出")))

  /** 关包裹也退出批量卖出、关掉随身仓库 */
  override def close(): Unit =
    super.close()
    ui.endBulkSell()
    ui.storage.close()

  private def useHand(h: Hand): Unit =
    ui.hand = None
    h.from match
      case ItemPlace.Worn(_) => ()
      case _                 => ui.send(GameCmd.UseItem(h.item.uid))

  override def itemAt(m: Me, p: Pt): Option[ItemInstance] =
    m.view.bag.indices.collectFirst { case i if gridCell(i).contains(p.x, p.y) => m.view.bag(i) }.flatten

object BagWindow:
  /** 包裹窗宽（底图 3 号） */
  val Width: Double = 336
  /** 随身仓库开着时包裹和仓库窗之间留的缝（包裹横坐标 = 仓库窗放大后的宽 + 这道缝，#1968） */
  val StorageGap: Double = 12

  private def storageHelp: List[Line] = List(
    Line("随身仓库", Tint.Title),
    Line("点一下开关左边的仓库窗口（快捷键 J），和仓库 NPC 那里是同一个仓库"),
    Line("存：拿起包裹里的物品点进仓库格子或某个页签，或按住 Ctrl 点包裹里的物品"),
    Line("取：双击仓库里的物品，或点一下拿起再点包裹"),
    Line("分页：左边「＋ 新建」加一页，拿起仓库里的物品点别的页签就挪过去；再点一下选着的页可改名、删除"),
    Line(s"打过人或挨过打之后 ${mir.rules.PocketStorage.calmMs / 1000} 秒内不能存取")
  )
