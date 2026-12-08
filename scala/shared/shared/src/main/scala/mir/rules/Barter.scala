package mir.rules

import mir.core.ItemName
import mir.model.ItemInstance
import mir.tuning.{BarterOffer, BarterTable, Tuning}

/**
 * 在 NPC 那里交物品换物品（#1759，官服火龙神殿：攒 7 颗龙魂找火龙将军换龙炎之刃）。能换什么全在兑换表 barter.tsv（mir.tuning.BarterTable），每次现查。
 * 只收包裹里的（快捷栏、身上穿的不算）；换到的是新的一件（满持久、不带极品）。服务端 PlayerOps.barter 结算，客户端对话框照它列。
 */
object Barter:
  private def table: BarterTable = Tuning.current(BarterTable)

  /** 这个 NPC（按名字）那里能换的，按表的先后 */
  def offers(npc: String): Vector[BarterOffer] = table.at(npc)

  def find(npc: String, give: ItemName, get: ItemName): Option[BarterOffer] = table.find(npc, give, get)

  /** 包裹里一共有几个这种东西（可叠的按叠里的个数） */
  def held(bag: Iterable[Option[ItemInstance]], n: ItemName): Int = bag.iterator.flatten.filter(_.name == n).map(_.count).sum

  /** 换不了的原因（给玩家看）；None 能换 */
  def refusal(o: BarterOffer, have: Int): Option[String] =
    Option.when(have < o.count)(s"要 ${o.count} 个${o.give.value}，你包裹里只有 $have 个")
