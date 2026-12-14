package mir.world

import mir.core.*
import mir.data.{Catalog, ItemKind}
import mir.model.*
import mir.rules.Charges

import scala.collection.mutable

/**
 * 一个角色的仓库（#1159 不限格、同名可叠的并叠；#1961 分页）：第一页是默认页，后面是玩家自建的页（规矩见 mir.rules.Shelves，
 * 这里不查页数上限、名字，由 PlayerOps.shelve 查好再调）。同名可叠的东西只在同一页里并成一叠；仓库里每件的编号不重复。
 * 存档照旧是一张全部物品的单子 + 自建页各记哪些编号（ShelfTag，见 save / load）。
 */
private[world] final class StorageBox:
  private final class Page(var name: String, val items: mutable.ArrayBuffer[ItemInstance])

  private val pages = mutable.ArrayBuffer(Page(Shelf.Default, mutable.ArrayBuffer.empty))

  private def default: Page = pages.head

  private def page(name: String): Option[Page] = pages.find(_.name == name)

  /** 全部物品（默认页在前，按页的先后） */
  def toList: List[ItemInstance] = pages.iterator.flatMap(_.items).toList

  def isEmpty: Boolean                      = pages.forall(_.items.isEmpty)
  def exists(f: ItemInstance => Boolean): Boolean = pages.exists(_.items.exists(f))
  def find(uid: ItemUid): Option[ItemInstance] = pages.iterator.flatMap(_.items).find(_.uid == uid)

  /** 各页的名字（默认页在前） */
  def names: List[String] = pages.iterator.map(_.name).toList

  def has(name: String): Boolean = page(name).isDefined

  /** 给客户端看的各页 */
  def shelves: List[Shelf] = pages.iterator.map(p => Shelf(p.name, p.items.toList)).toList

  /** 这件在哪一页 */
  def shelfOf(uid: ItemUid): Option[String] = pages.find(_.items.exists(_.uid == uid)).map(_.name)

  /** 存进一页（没有这页就进默认页）：同名可叠的并进这页的一叠。护身符、药粉先换成按次计数（Charges）。 */
  def store(catalog: Catalog, item: ItemInstance, shelf: String = Shelf.Default): Unit =
    put(catalog, page(shelf).getOrElse(default), item)

  private def put(catalog: Catalog, to: Page, item: ItemInstance): Unit =
    val d  = catalog.item(item.name)
    val it = d.fold(item)(Charges.settle(_, item))
    val i  = if d.exists(ItemKind.stacks) then to.items.indexWhere(_.name == it.name) else -1
    if i >= 0 then to.items(i) = to.items(i).copy(count = to.items(i).count + it.count)
    else to.items += it

  /** 这件在哪页的第几个 */
  private def locate(uid: ItemUid): Option[(Page, Int)] =
    pages.iterator.map(p => p -> p.items.indexWhere(_.uid == uid)).find(_._2 >= 0)

  /** 从仓库拿走一件的 n 个（None = 整件）；拿一部分时拿走的那份换新编号（uids），剩下的留在原页原处。 */
  def unstore(uid: ItemUid, n: Option[Int], uids: () => ItemUid): Option[ItemInstance] =
    locate(uid).map { (p, i) =>
      val (taken, rest) = Inventory.split(p.items(i), n, uids)
      rest.fold(p.items.remove(i): Unit)(p.items(i) = _)
      taken
    }

  /** 新建一页（排在最后） */
  def add(name: String): Unit = pages += Page(name, mutable.ArrayBuffer.empty)

  /** 改名（名字已由规则查过） */
  def rename(from: String, to: String): Unit = page(from).foreach(_.name = to)

  /** 删掉一页，东西退回默认页（同名可叠的并进默认页那一叠）；默认页删不掉。 */
  def remove(catalog: Catalog, name: String): Unit =
    page(name).filter(_ ne default).foreach { p =>
      pages -= p
      p.items.foreach(put(catalog, default, _))
    }

  /** 把一件（整叠）挪到另一页（同名可叠的并进那页的一叠）；已经在那页不动。 */
  def move(catalog: Catalog, uid: ItemUid, to: String): Unit =
    for
      dest   <- page(to)
      (p, i) <- locate(uid)
      if p ne dest
    do put(catalog, dest, p.items.remove(i))

  /** 存档：全部物品一张单子（默认页在前）+ 自建页各记哪些编号 */
  def save: (List[ItemInstance], List[ShelfTag]) =
    (toList, pages.iterator.drop(1).map(p => ShelfTag(p.name, p.items.iterator.map(_.uid).toList)).toList)

  /**
   * 读存档（进图时，仓库原来是空的）：先按 tags 建自建页（和默认页重名、重复的页名不认，那页的东西留在默认页），
   * 每件按编号归页（同一编号写在几页里的归第一页），没写的都进默认页；页里的先后照物品单子的先后。
   * 不并叠、不查物品表：之后 Inventory.normalize 每页各自整理。
   */
  def load(items: List[ItemInstance], tags: List[ShelfTag]): Unit =
    tags.foreach(t => if !has(t.name) then add(t.name))
    val home = tags.reverseIterator.flatMap(t => t.items.map(_ -> t.name)).toMap
    items.foreach(it => page(home.getOrElse(it.uid, Shelf.Default)).getOrElse(default).items += it)

  /** 每页各自整理（Inventory.normalize 用）：f 把一页的东西换成整理后的 */
  def tidy(f: Vector[ItemInstance] => Vector[ItemInstance]): Unit =
    pages.foreach { p =>
      val now = f(p.items.toVector)
      p.items.clear()
      p.items ++= now
    }
