package mir.tuning

import mir.core.ItemName
import mir.data.Catalog

/**
 * 物品价钱表 item-prices.tsv（#1518）：物品名（game.json 里的名字）→ 本服的表价，盖掉 1.76 物品表的 Price；没写的照物品表。
 * 表价是买价；卖给商店得一半、修理费按它折算（`mir.rules.Pricing.price` 是唯一读它的地方）。
 */
final case class ItemPriceTable(prices: Map[ItemName, Int]):
  def apply(n: ItemName): Option[Int] = prices.get(n)

object ItemPriceTable:
  val File = "item-prices.tsv"
  private val NameCol  = "物品"
  private val PriceCol = "价钱"
  /** 价钱上限：卖 n 个时按 Long 乘，单价留在 Int 里还有很大余量 */
  val MaxPrice = 100_000_000

  def decode(s: Sheet): Either[List[String], ItemPriceTable] =
    val r = Reader()
    if s.dataColumns != Vector(NameCol, PriceCol) then
      r.fail(s"$File：列名要是「$NameCol、$PriceCol」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    s.rows.groupBy(_(NameCol)).collect { case (k, rows) if rows.size > 1 => r.fail(s"$File：物品 $k 写了 ${rows.size} 行（第 ${rows.map(_.line).mkString("、")} 行）") }
    val prices = s.rows.flatMap { row =>
      if row(NameCol).isEmpty then r.fail(s"$File 第 ${row.line} 行：物品名是空的")
      Sheet.int(row, File, PriceCol, 0, MaxPrice).fold(e => { r.fail(e); None }, v => Some(ItemName(row(NameCol)) -> v.toInt))
    }.toMap
    r.result(ItemPriceTable(prices))

  def check(t: ItemPriceTable, catalog: Catalog): List[String] =
    t.prices.keys.toList.sortBy(_.value).collect { case n if catalog.item(n).isEmpty => s"$File：游戏数据里没有物品「${n.value}」" }
