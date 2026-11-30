package mir.rules

import mir.data.ItemDef
import mir.model.{ItemInstance, ItemPlace}

/**
 * 身上（包裹 + 快捷栏）给一件东西找地方（#1159，照 TS 版 inventory.ts）：可叠的（ItemKind.stacks）并进已有的同名一叠，
 * 否则找空位，药品、卷轴先快捷栏；只看格子，不限重量（用户 11-23 定）。服务端 Inventory 和客户端自动捡物（#1483）共用。
 */
object Room:
  type Slots = collection.IndexedSeq[Option[ItemInstance]]

  /** 身上已有的同名一叠的位置（快捷栏优先）；不可叠的物品没有「一叠」。 */
  def stackOf(bag: Slots, belt: Slots, d: ItemDef): Option[ItemPlace] =
    Option.when(ItemKind.stacks(d))(
      belt.indexWhere(_.exists(_.name == d.name)) match
        case -1 => Some(bag.indexWhere(_.exists(_.name == d.name))).filter(_ >= 0).map(ItemPlace.Bag(_))
        case i  => Some(ItemPlace.Belt(i))
    ).flatten

  /** 空位：药品、卷轴先快捷栏，再包裹。 */
  def freeSlot(bag: Slots, belt: Slots, d: ItemDef): Option[ItemPlace] =
    Option.when(ItemKind.beltable(ItemKind.of(d)))(belt.indexOf(None)).filter(_ >= 0).map(ItemPlace.Belt(_))
      .orElse(Some(bag.indexOf(None)).filter(_ >= 0).map(ItemPlace.Bag(_)))

  /** 放不放得下（并进已有的一叠也算） */
  def has(bag: Slots, belt: Slots, d: ItemDef): Boolean = stackOf(bag, belt, d).isDefined || freeSlot(bag, belt, d).isDefined
