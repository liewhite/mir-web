package mir.client.ui

import mir.client.input.Pt
import mir.data.{Catalog, ItemKind}
import mir.model.{ItemInstance, ItemPlace}
import mir.protocol.{GameCmd, StorageAccess, Tone}
import mir.rules.{Durability, PocketStorage, RandomUpgrade}

/**
 * 随身仓库（#1487，原版没有）：包裹底部「仓库」键（电脑 J 键）在包裹左边打开，和仓库 NPC 那里是同一个仓库，
 * 列表沿用 NPC 仓库的「保管物品」框（ItemList）。
 * 存：电脑拿起包裹里的物品点进这个窗口，或按住 Ctrl 点包裹里的物品；手机点包裹物品选「存仓库」。成叠的先问存几个。
 * 取：电脑双击列表里那一行；手机点那一行选「取回」。
 * 打过人或挨过打之后一段时间不能存取（PocketStorage，服务端同一条），窗口里显示还剩几秒。
 */
final class StorageWindow(ui: ClassicUi) extends ToggleWindow:
  import ui.{catalog, g}

  private val list = ItemList(ui)

  def origin: Pt = Pt(ui.safe.left, 0)

  override def show(): Unit =
    super.show()
    list.reset()

  def draw(m: Me): Unit =
    val o = origin
    list.draw(m, o, ListHeads(s"随身仓库（${m.view.storage.size} 件）", "持久", None), rows(m), keepOpen = false, () => close())
    waitLeft.foreach(ms => g.text(s"${(ms + 999) / 1000} 秒后可用", o.x + 122, o.y + 180, "#f66", bold = true))
    // 电脑拿着物品：整个窗口都是放入处（盖在列表各行上面）
    if ui.hand.isDefined then ui.itemHit(list.frame(o))(ui.hand.foreach(dropHand))

  override def hover(m: Me, p: Pt): Option[List[Line]] = list.hover(m, p, origin, rows(m))

  private def rows(m: Me): Vector[MenuRow] = StorageWindow.rows(catalog, m, withdraw)

  /** 还要等多少毫秒才能用；能用为空 */
  private def waitLeft: Option[Long] = PocketStorage.waitMs(ui.client.view.status.brawlAt, ui.client.serverNow)

  /** 能用就做，不能用提示原因（和服务端同一条） */
  private def whenUsable(f: => Unit): Unit =
    PocketStorage.refusal(ui.client.view.status.brawlAt, ui.client.serverNow).fold(f)(ui.message(_, Tone.Bad))

  private def withdraw(it: ItemInstance): Unit = whenUsable {
    ui.askCount(it, s"取回 ${RandomUpgrade.shownName(it)}", _ => None, n => ui.send(GameCmd.Withdraw(StorageAccess.Pocket, it.uid, Some(n))))
  }

  /** 存一件（包裹或快捷栏里的）：成叠的先问几个 */
  def deposit(it: ItemInstance): Unit = whenUsable {
    if ui.deal.offers(it.uid) then ui.message("交易栏里的东西先拿回来再存", Tone.Bad)
    else ui.askCount(it, s"存仓库 ${RandomUpgrade.shownName(it)}", _ => None, n => ui.send(GameCmd.Deposit(StorageAccess.Pocket, it.uid, Some(n))))
  }

  /** 电脑：拿着物品点进窗口 */
  private def dropHand(h: Hand): Unit =
    ui.hand = None
    h.from match
      case ItemPlace.Worn(_) => ui.message("先把装备脱下来放进包裹", Tone.Bad)
      case _                 => deposit(h.item)

  /** 手机点包裹、快捷栏里的物品：窗口开着时加「存仓库」 */
  def bagActions(it: ItemInstance): List[MenuAction] =
    if isOpen then List(MenuAction("存仓库", () => deposit(it))) else Nil

object StorageWindow:
  /** 仓库里的东西做成列表行（NPC 仓库「取回」页和随身仓库共用）：名字（成叠带数量）、装备的持久；act 取回 */
  def rows(catalog: Catalog, m: Me, withdraw: ItemInstance => Unit): Vector[MenuRow] =
    m.view.storage.toVector.flatMap { it =>
      catalog.item(it.name).map { d =>
        val dura = d.kind match
          case ItemKind.Equip(_, _) => s"${Durability.shown(it.dura)}/${Durability.shown(it.duraMax)}"
          case _                 => "-"
        val label = if it.count > 1 then s"${it.name.value} ×${it.count}" else RandomUpgrade.shownName(it)
        MenuRow(label, dura, "", d, Some(it), MenuAction("取回", () => withdraw(it)))
      }
    }
