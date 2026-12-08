package mir.rules

import mir.core.*
import mir.data.{ItemDef, ItemKind}
import mir.model.{EquipSlot, PickupKind}
import mir.tuning.{ExchangeParams, Tuning}

/**
 * 交易所（寄售行，#1776，用户 12-08 定，类似魔兽世界的拍卖行，原版没有）：各城「交易所」NPC 处挂单、搜索、购买，卖家不在线也能成交。
 *
 * - 挂单：包裹（或快捷栏）里的东西都能挂，装备原样转手（极品、强化、持久都在），一叠可只挂几个；卖家自定金币总价（exchangeMinPrice～exchangeMaxPrice）；
 *   挂上就从包裹拿走，一人同时最多 exchangeMaxLots 单。
 * - 购买：付标价当场拿到，包裹放不下不让买；自己挂的不能买（用撤回）。
 * - 手续费：成交从卖家所得里扣 exchangeFeePct%（向下取整，挂单时定下）；钱直接进卖家金币，在线马上提示、不在线下次上线到账并提示，
 *   身上金币放不下（超上限）的挂起待领，花掉一些后自动到账。
 * - 下架：挂 exchangeLotHours 小时没人买，东西进卖家仓库（不在线的下次上线放进去）；卖家随时可撤回到包裹。
 * 数在 tables/exchange.tsv；全服的挂单和待领在 mir.social.ExchangeBoard（存 mir.db），世界这边在 PlayerOps（挂、买、撤回）和 Consignments（到账）。
 */
object ExchangeRules:
  private def t = Tuning.current(ExchangeParams)

  def feePct: Int   = t(ExchangeParams.exchangeFeePct)
  def maxLots: Int  = t(ExchangeParams.exchangeMaxLots)
  def minPrice: Int = t(ExchangeParams.exchangeMinPrice)
  def maxPrice: Int = t(ExchangeParams.exchangeMaxPrice)
  def lotMinutes: Long = t(ExchangeParams.exchangeLotHours).toLong * Minutes.PerHour
  /** 挂一单多久没人买就下架（毫秒） */
  def lotMs: Long = Minutes.ms(lotMinutes)

  /** 标价 price、手续费 pct% 时扣多少（向下取整） */
  def fee(price: Int, pct: Int): Long = price.toLong * pct / Percent
  /** 卖家实得 */
  def net(price: Int, pct: Int): Long = price.toLong - fee(price, pct)

  private val Percent = 100L

  /**
   * 挂单在世界这边能查的：标价范围、挂几个（1～这一叠有几个）、已挂了几单；不行给原因。
   * have：这一叠有几个；listed：这个人已经挂着几单。
   */
  def refusal(price: Int, count: Int, have: Int, listed: Int): Option[String] =
    if price < minPrice || price > maxPrice then Some(s"标价要在 $minPrice～$maxPrice 金币之间")
    else if count < 1 || count > have then Some(s"挂几个要在 1～$have 之间")
    else if listed >= maxLots then Some(s"最多同时挂 $maxLots 单，你已经挂了 $listed 单")
    else None

  /** 买家付不付得起：不够给原因 */
  def short(gold: Gold, price: Int): Option[String] =
    Option.when(gold.value < price)(s"金币不够：要 $price 金币，你身上只有 ${gold.value}")

  /** 日志、提示里的叫法：一叠写成「金创药(小量) ×5」，装备带极品 */
  def label(it: mir.model.ItemInstance): String = if it.count > 1 then s"${it.name.value} ×${it.count}" else RandomUpgrade.shownName(it)

  /** 挂单时长给人看：「48 小时」（用户说的就是小时） */
  def lotText: String = s"${t(ExchangeParams.exchangeLotHours)} 小时"

  /** 还剩多久给人看：不足一小时写分钟（不足一分钟算一分钟），其余写几小时 */
  def leftText(leftMs: Long): String =
    val minutes = (math.max(0L, leftMs) + Minutes.Ms - 1) / Minutes.Ms
    if minutes < Minutes.PerHour then s"${minutes}分钟" else s"${minutes / Minutes.PerHour}小时"

  /** 列表里的分类（页面上按它筛）：装备按能穿的部位，别的按自动捡物那套分类 */
  enum Shelf(val label: String):
    case Weapon   extends Shelf("武器")
    case Dress    extends Shelf("衣服")
    case Helmet   extends Shelf("头盔")
    case Jewelry  extends Shelf("首饰")
    case Gear     extends Shelf("腰带靴子")
    case Potion   extends Shelf("药")
    case Scroll   extends Shelf("卷轴")
    case Book     extends Shelf("书")
    case Amulet   extends Shelf("符毒")
    case Material extends Shelf("材料")
    case Other    extends Shelf("其他")

  def shelfOf(d: ItemDef): Shelf = d.kind match
    case ItemKind.Equip(slots, _) =>
      slots.headOption match
        case Some(EquipSlot.Weapon) => Shelf.Weapon
        case Some(EquipSlot.Dress)  => Shelf.Dress
        case Some(EquipSlot.Helmet) => Shelf.Helmet
        case Some(EquipSlot.Necklace | EquipSlot.BraceletL | EquipSlot.BraceletR | EquipSlot.RingL | EquipSlot.RingR) => Shelf.Jewelry
        case Some(EquipSlot.Belt | EquipSlot.Boots | EquipSlot.Medal) | None => Shelf.Gear
    case _ =>
      ItemKind.pickupKind(d) match
        case PickupKind.Potion   => Shelf.Potion
        case PickupKind.Scroll   => Shelf.Scroll
        case PickupKind.Book     => Shelf.Book
        case PickupKind.Amulet   => Shelf.Amulet
        case PickupKind.Material => Shelf.Material
        case _                   => Shelf.Other
