package mir.client.ui

import mir.core.{Gold, Millis}
import mir.data.Catalog
import mir.model.ItemInstance
import mir.protocol.{ExchangeView, LotView}
import mir.rules.ExchangeRules
import mir.rules.ExchangeRules.Shelf

/** 交易所列表怎么排（#1776）：价格从低到高、从高到低、最新挂出的在前。点一下换下一种。 */
enum LotSort(val label: String):
  case Cheap  extends LotSort("价格从低到高")
  case Dear   extends LotSort("价格从高到低")
  case Newest extends LotSort("最新挂出")

  def next: LotSort = LotSort.values((ordinal + 1) % LotSort.values.length)

/** 交易所「购买」页的筛选（#1776，只在页面上筛，服务端发的是全部在卖的）：分类（空 = 全部）、名字里含的字、排法。 */
final case class LotFilter(shelf: Option[Shelf] = None, query: String = "", sort: LotSort = LotSort.Cheap):
  def apply(catalog: Catalog, lots: List[LotView]): List[LotView] =
    val q = query.trim
    val picked = lots.filter { l =>
      shelf.forall(s => catalog.item(l.item.name).exists(ExchangeRules.shelfOf(_) == s)) &&
      (q.isEmpty || ExchangeRules.label(l.item).toLowerCase.contains(q.toLowerCase))
    }
    sort match
      case LotSort.Cheap  => picked.sortBy(l => (l.price, l.id))
      case LotSort.Dear   => picked.sortBy(l => (-l.price.toLong, l.id))
      case LotSort.Newest => picked.sortBy(-_.id)

/**
 * 交易所（#1776）在界面上的话：NPC 对话（各页的链接、筛选）、挂单和购买的确认说明。
 * 纯函数，手续费、时长、上限都从 shared 的 ExchangeRules（数值表 exchange.tsv）现算。
 */
object ExchangeInfo:
  /** 对话里各页、各筛选的链接命令 */
  val BuyLink   = "@xbuy"
  val MineLink  = "@xmine"
  val SellLink  = "@xsell"
  val ShelfLink = "@xshelf"
  val AllLink   = "@xshelfall"
  val FindLink  = "@xfind"
  val ClearLink = "@xclear"
  val SortLink  = "@xsort"

  /** 一行最多列几个分类链接（对话框 416 宽） */
  private val ShelvesPerLine = 6

  /** 价钱给人看：整万写「12 万」，其余写数 */
  def money(n: Long): String = TrialInfo.wan(n)

  private def nav: String = s"<购买/$BuyLink>   <我的挂单/$MineLink>   <挂单出售/$SellLink>   <离开/@exit>"

  /** 手续费、挂单时长那一句（开场白的 {交易所规矩}，#1829） */
  def rulesText: String =
    s"成交扣 ${ExchangeRules.feePct}% 手续费，钱直接进你的金币；${ExchangeRules.lotText}没人买退回你的仓库。"

  /** 待领的金币（卖出了、身上放不下）：有才写 */
  private def owedText(v: Option[ExchangeView]): String =
    v.filter(_.owed > 0).fold("")(x => s"\\你有 ${x.owed} 金币待领，身上金币放得下时自动到账")

  /** 刚打开、离开别的页时的话：head 是名字和开场白（npcs.tsv，#1829） */
  def talk(head: String, v: Option[ExchangeView]): String =
    s"$head${owedText(v)}\\ \\$nav"

  /** 「购买」页：分类、搜索、排序和数目 */
  def browse(name: String, v: Option[ExchangeView], f: LotFilter, shown: Int): String =
    val shelves = (s"<全部/$AllLink>" +: Shelf.values.toList.map(s => s"<${s.label}/$ShelfLink${s.ordinal}>"))
      .grouped(ShelvesPerLine).map(_.mkString("  ")).mkString("\\")
    val find  = if f.query.trim.isEmpty then s"<搜索名字/$FindLink>" else s"<搜索：${f.query.trim}/$FindLink>  <清除/$ClearLink>"
    val total = v.fold("正在取在卖的东西…")(x => s"共 ${x.lots.size} 件在卖，符合的 $shown 件")
    s"$name：$total${owedText(v)}\\$shelves\\$find   排序：<${f.sort.label}/$SortLink>\\$nav"

  /** 「我的挂单」页 */
  def mine(name: String, v: Option[ExchangeView], me: String): String =
    val n = v.fold(0)(_.lots.count(_.seller == me))
    s"$name：你挂着 $n 单（最多 ${ExchangeRules.maxLots} 单）。\\在下面的列表里点一单可以撤回（回包裹）。${owedText(v)}\\$rulesText\\ \\$nav"

  /** 「挂单出售」页 */
  def sell(name: String, touch: Boolean): String =
    val how = if touch then "点包裹里的物品，选「挂到交易所」" else "把包裹里的物品放进下面的框，点 OK"
    s"$name：$how，\\再输入总价（金币，可以写「12万」）。\\$rulesText\\一人最多同时挂 ${ExchangeRules.maxLots} 单。\\ \\$nav"

  /** 链接命令是哪个分类（全部 = Some(None)），不是分类链接为空 */
  def shelfOf(cmd: String): Option[Option[Shelf]] =
    if cmd == AllLink then Some(None)
    else if cmd.startsWith(ShelfLink) then cmd.stripPrefix(ShelfLink).toIntOption.flatMap(Shelf.values.lift).map(Some(_))
    else None

  /** 玩家输的价钱：数字，可带「万」；逗号、空格不算 */
  def parsePrice(raw: String): Option[Int] =
    val s = raw.trim.replace(",", "").replace("，", "").replace(" ", "")
    val (digits, scale) = if s.endsWith("万") then (s.dropRight(1), 10_000L) else (s, 1L)
    digits.toLongOption.map(_ * scale).filter(n => n > 0 && n <= Int.MaxValue).map(_.toInt)

  /** 挂单确认框 */
  def listLines(it: ItemInstance, count: Int, price: Int): List[Line] =
    val what = ExchangeRules.label(it.copy(count = count))
    List(
      Line(s"挂卖 $what", Tint.Title),
      Line(s"标价 ${money(price.toLong)} 金币（买家付这么多）", Tint.Gold),
      Line(s"卖出后扣手续费 ${ExchangeRules.fee(price, ExchangeRules.feePct)}（${ExchangeRules.feePct}%），你得 ${ExchangeRules.net(price, ExchangeRules.feePct)} 金币", Tint.Plain),
      Line(s"${ExchangeRules.lotText}没人买退回仓库，可在「我的挂单」随时撤回", Tint.Dim)
    )

  /** 购买确认框：物品说明之后加卖家、标价 */
  def buyLines(item: List[Line], lot: LotView, gold: Gold): List[Line] =
    item ++ Option.when(lot.item.count > 1)(Line(s"一共 ${lot.item.count} 个", Tint.Plain)).toList ++ List(
      Line(s"卖家 ${lot.seller}", Tint.Plain),
      Line(s"标价 ${money(lot.price.toLong)} 金币（你有 ${gold.value}）", if gold.value >= lot.price then Tint.Gold else Tint.Bad)
    )

  /** 列表里剩多久 */
  def leftText(lot: LotView, now: Millis): String = ExchangeRules.leftText(lot.until.value - now.value)
