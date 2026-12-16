package mir.rules

import mir.core.{Gold, ItemName}
import mir.data.{MerchantDef, MerchantService}
import mir.model.ItemInstance
import mir.tuning.{EconomyParams as K, Tuning}

/**
 * 裁缝铺给衣服换性别（#1703，用户 12-07 定）：包裹里一件能换的衣服放进框里点确定，收金币换成异性款。
 * - 哪些衣服能换、换成哪件、多少金币：dress-swap.tsv（男换女、女换男同价）。
 * - 换的只是名字（存档里衣服按名字认），编号、极品属性、持久和持久上限原样保留。
 * - 只换包裹里的（身上穿着的换了就穿着异性衣服了）。
 * 客户端显示价钱、服务端执行用同一套；服务端扣钱和换名在一步里做完，玩家确认时看到的价钱和此刻不一样（换了表）就拒绝。
 */
object DressSwap:
  /** 一次换性别：从 from 换成 to，收 gold */
  final case class Quote(from: ItemName, to: ItemName, gold: Gold)

  /** 会换的 NPC：收购种类全在 economy.tsv 的 dressSwapShopModes 里的商店（各城服装店、布衣店） */
  def offeredBy(m: MerchantDef): Boolean = m.service match
    case MerchantService.Shop => m.itemModes.nonEmpty && m.itemModes.forall(Tuning.current.economy(K.dressSwapShopModes).contains)
    case MerchantService.WeaponUpgrade | MerchantService.Storage | MerchantService.Trial | MerchantService.Manor | MerchantService.Guild | MerchantService.Hire | MerchantService.Bounty | MerchantService.Poker | MerchantService.Exchange | MerchantService.Barber => false

  /** 这件能不能换、换成什么、多少钱；不能换的给原因 */
  def quote(it: ItemInstance): Either[String, Quote] =
    Tuning.current.dressSwap(it.name).map((to, gold) => Quote(it.name, to, gold)).toRight(s"${it.name.value}不能换性别")

  /** 不能换的原因（不能换的衣服、金币不够）；能换给报价。客户端确认前和服务端执行时同一套 */
  def check(it: ItemInstance, gold: Gold): Either[String, Quote] =
    for
      q <- quote(it)
      _ <- Either.cond(gold >= q.gold, (), s"金币不够，${q.from.value}换成${q.to.value}要 ${q.gold.value} 金币")
    yield q

  /** 换好后的样子：只改名字 */
  def swapped(it: ItemInstance, q: Quote): ItemInstance = it.copy(name = q.to)

  /** 能换的衣服的价钱从低到高（对话里写价钱范围用） */
  def prices: Vector[Gold] = Tuning.current.dressSwap.pairs.map(_.gold).distinct.sortBy(_.value)
