package mir.tuning

import mir.core.ItemName

/** 一项兑换：在哪个 NPC 那里、交几个什么、换一件什么（barter.tsv 的一行，#1759） */
final case class BarterOffer(npc: String, give: ItemName, count: Int, get: ItemName):
  /** NPC 对话框里那一项的字 */
  def label: String = s"用 $count 个${give.value}换${get.value}"

/**
 * 物品兑换表 barter.tsv（#1759，官服火龙神殿：龙魂攒 7 颗找火龙将军换龙炎之刃）：一行一项，在写的 NPC 那里交包裹里的物品换一件别的。
 * 规则见 mir.rules.Barter；NPC 按 NPC 表 npcs.tsv 里的名字认，同一个 NPC 可以有几项（对话框里按表的先后列）。
 */
final case class BarterTable(offers: Vector[BarterOffer]):
  /** 这个 NPC 那里能换的（按表的先后） */
  def at(npc: String): Vector[BarterOffer] = offers.filter(_.npc == npc)
  /** 这个 NPC 那里交 give 换 get 的那一项 */
  def find(npc: String, give: ItemName, get: ItemName): Option[BarterOffer] = at(npc).find(o => o.give == give && o.get == get)

object BarterTable extends TableOf[BarterTable]:
  val File = "barter.tsv"
  private val NpcCol   = "NPC"
  private val GiveCol  = "交"
  private val CountCol = "个数"
  private val GetCol   = "换"
  private val Columns  = Vector(NpcCol, GiveCol, CountCol, GetCol)
  private val MaxCount = 10_000L

  def decode(s: Sheet): Either[List[String], BarterTable] =
    val r = Reader()
    if s.dataColumns != Columns then
      r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    val offers = s.rows.map { row =>
      List(NpcCol, GiveCol, GetCol).filter(row(_).isEmpty).foreach(c => r.fail(s"$File 第 ${row.line} 行：「$c」是空的"))
      BarterOffer(row(NpcCol), ItemName(row(GiveCol)), r.take(Sheet.int(row, File, CountCol, 1, MaxCount), 1L).toInt, ItemName(row(GetCol)))
    }
    offers.groupBy(o => (o.npc, o.give, o.get)).collect { case ((n, g, w), xs) if xs.size > 1 =>
      r.fail(s"$File：$n 那里用${g.value}换${w.value}写了 ${xs.size} 行")
    }
    r.result(BarterTable(offers))

  /** NPC 在游戏数据里有，交的、换的都在物品表里 */
  override def verify(t: Tables, catalog: mir.data.Catalog): List[String] =
    t(BarterTable).offers.toList.flatMap { o =>
      Option.unless(t.npcs.rows.exists(_.name == o.npc))(s"$File：NPC 表 ${NpcTable.File} 里没有「${o.npc}」") ++
        List(o.give, o.get).filter(t.items.item(_).isEmpty).map(n => s"$File：物品表 ${ItemTable.File} 里没有「${n.value}」")
    }
