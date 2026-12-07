package mir.tuning

import mir.core.{Gold, ItemName}
import mir.data.{ItemKind, dressSex}
import mir.model.Sex

/** 一对能互换的男女款衣服和换一次的金币（dress-swap.tsv 的一行，#1703） */
final case class DressPair(male: ItemName, female: ItemName, gold: Gold)

/**
 * 裁缝铺衣服换性别表 dress-swap.tsv（#1703，用户 12-07 定）：一行一对男女款，男换女、女换男都收这一行的金币；没写的衣服不能换。
 * 规则见 mir.rules.DressSwap；哪些商店算裁缝铺在 economy.tsv 的 dressSwapShopModes。
 */
final case class DressSwapTable(pairs: Vector[DressPair]):
  private val byName: Map[ItemName, (ItemName, Gold)] =
    pairs.flatMap(p => Vector(p.male -> (p.female, p.gold), p.female -> (p.male, p.gold))).toMap

  /** 这件衣服换成的异性款和金币；不能换的为空 */
  def apply(n: ItemName): Option[(ItemName, Gold)] = byName.get(n)

object DressSwapTable extends TableOf[DressSwapTable]:
  val File = "dress-swap.tsv"
  private val MaleCol   = "男款"
  private val FemaleCol = "女款"
  private val GoldCol   = "金币"
  private val Columns   = Vector(MaleCol, FemaleCol, GoldCol)
  private val MaxGold   = 2_000_000_000L

  def decode(s: Sheet): Either[List[String], DressSwapTable] =
    val r = Reader()
    if s.dataColumns != Columns then
      r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    val pairs = s.rows.map { row =>
      List(MaleCol, FemaleCol).filter(row(_).isEmpty).foreach(c => r.fail(s"$File 第 ${row.line} 行：「$c」是空的"))
      DressPair(ItemName(row(MaleCol)), ItemName(row(FemaleCol)), Gold(r.take(Sheet.int(row, File, GoldCol, 1, MaxGold), 1L).toInt))
    }
    s.rows.flatMap(row => List(row(MaleCol), row(FemaleCol)).filter(_.nonEmpty).map(_ -> row.line)).groupMap(_._1)(_._2).toList.sortBy(_._1).collect {
      case (n, lines) if lines.size > 1 => r.fail(s"$File：「$n」写了 ${lines.size} 次（第 ${lines.distinct.mkString("、")} 行），一件衣服只能有一个异性款")
    }
    r.result(DressSwapTable(pairs))

  /** 两件都在物品表里、都是衣服，男款是男装、女款是女装（看物品表「原版类型」） */
  override def verify(t: Tables, catalog: mir.data.Catalog): List[String] =
    t(DressSwapTable).pairs.toList.flatMap { p =>
      List(p.male -> Sex.Male, p.female -> Sex.Female).flatMap { (n, sex) =>
        t.items.item(n) match
          case None => Some(s"$File：物品表 ${ItemTable.File} 里没有「${n.value}」")
          case Some(d) =>
            val dress = d.kind match
              case ItemKind.Equip(slots, _) => slots.contains(mir.model.EquipSlot.Dress)
              case _                        => false
            if !dress then Some(s"$File：「${n.value}」不是衣服")
            else Option.unless(dressSex(d).contains(sex))(s"$File：「${n.value}」在物品表里不是${sex.label}装（看「原版类型」列）")
      }
    }
