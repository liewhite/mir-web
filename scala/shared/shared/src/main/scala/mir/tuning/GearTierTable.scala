package mir.tuning

import mir.core.ItemName
import mir.data.ItemKind
import mir.model.GearTier

/** 装备档位表 gear-tiers.tsv：装备名（game.json 里的物品名）→ 档位；没写的装备不入档。 */
final case class GearTierTable(tiers: Map[ItemName, GearTier]):
  def apply(n: ItemName): Option[GearTier] = tiers.get(n)

object GearTierTable extends TableOf[GearTierTable]:
  val File = "gear-tiers.tsv"

  override def verify(t: Tables, catalog: mir.data.Catalog): List[String] = check(t.gearTiers, t.items)
  private val NameCol = "装备"
  private val TierCol = "档位"

  def decode(s: Sheet): Either[List[String], GearTierTable] =
    val r = Reader()
    if s.dataColumns != Vector(NameCol, TierCol) then
      r.fail(s"$File：列名要是「$NameCol、$TierCol」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    s.rows.groupBy(_(NameCol)).collect { case (k, rows) if rows.size > 1 => r.fail(s"$File：装备 $k 写了 ${rows.size} 行（第 ${rows.map(_.line).mkString("、")} 行）") }
    val tiers = s.rows.flatMap { row =>
      if row(NameCol).isEmpty then r.fail(s"$File 第 ${row.line} 行：装备名是空的")
      GearTier.values.find(_.label == row(TierCol)) match
        case None =>
          r.fail(s"$File 第 ${row.line} 行：不认识的档位「${row(TierCol)}」（只有${GearTier.values.map(_.label).mkString("、")}）")
          None
        case Some(t) => Some(ItemName(row(NameCol)) -> t)
    }.toMap
    r.result(GearTierTable(tiers))

  def check(t: GearTierTable, items: ItemTable): List[String] =
    t.tiers.keys.toList.sortBy(_.value).flatMap { n =>
      items.item(n) match
        case None => Some(s"$File：物品表 ${ItemTable.File} 里没有物品「${n.value}」")
        case Some(d) =>
          d.kind match
            case ItemKind.Equip(_, _) => None
            case _                 => Some(s"$File：「${n.value}」不是装备，不能入档")
    }
