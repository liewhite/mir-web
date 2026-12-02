package mir.tuning

import mir.core.ItemName

/** 挖到的矿石怎么处理（#1559）：Keep 进包裹；Cash 不进包裹，当场按商店收购价换成金币 */
enum MineHaul(val label: String):
  case Keep extends MineHaul("进包裹")
  case Cash extends MineHaul("换金币")

/**
 * 一种矿石（mine-ores.tsv 的一行）：出它的掷骰段 band（掷 Random(economy.tsv 的 mineOreRoll) 落在 [从, 到] 里；None = 落在别的段外都出它），
 * 挖到后怎么处理。
 */
final case class MineOre(line: Int, item: ItemName, band: Option[(Int, Int)], haul: MineHaul):
  def covers(n: Int): Boolean = band.exists((from, to) => n >= from && n <= to)

/**
 * 挖矿出的矿石 mine-ores.tsv（#1580，#1572 第 6 批；原 mir.rules.Mining.Ore 里写死的矿石名、哪种进包裹，和 economy.tsv 的 mine*From/To）：
 * 一行一种，按表里的先后找掷骰落在哪段；段空着的那行（正好一行）是「其余」。
 */
final case class MineOreTable(rows: Vector[MineOre]):
  /** 掷出 n 时出哪种（解码时已保证有一行「其余」） */
  def at(n: Int): MineOre = rows.find(_.covers(n)).getOrElse(rest)
  def rest: MineOre = rows.find(_.band.isEmpty).get
  def kept: Vector[MineOre] = rows.filter(_.haul == MineHaul.Keep)
  def of(item: ItemName): Option[MineOre] = rows.find(_.item == item)

object MineOreTable extends TableOf[MineOreTable]:
  val File = "mine-ores.tsv"

  override def verify(t: Tables, catalog: mir.data.Catalog): List[String] = check(t.mineOres, t.economy, t.items)
  private val OreCol  = "矿石"
  private val FromCol = "掷骰从"
  private val ToCol   = "掷骰到"
  private val HaulCol = "挖到后"
  val Columns: Vector[String] = Vector(OreCol, FromCol, ToCol, HaulCol)

  def decode(s: Sheet): Either[List[String], MineOreTable] =
    val r = Reader()
    if s.dataColumns != Columns then
      r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    val rows = s.rows.flatMap { row =>
      val item = Option.when(row(OreCol).nonEmpty)(ItemName(row(OreCol)))
      if item.isEmpty then r.fail(s"$File 第 ${row.line} 行「$OreCol」：没写矿石")
      val haul = MineHaul.values.find(_.label == row(HaulCol))
      if haul.isEmpty then r.fail(s"$File 第 ${row.line} 行「$HaulCol」：「${row(HaulCol)}」要是 ${MineHaul.values.map(_.label).mkString("、")} 之一")
      val band = (row(FromCol), row(ToCol)) match
        case ("", "") => Some(None)
        case _ =>
          val from = r.take(Sheet.int(row, File, FromCol, 0, 100_000).map(_.toInt), -1)
          val to   = r.take(Sheet.int(row, File, ToCol, 0, 100_000).map(_.toInt), -1)
          if from > to then r.fail(s"$File 第 ${row.line} 行：掷骰从 $from 大于掷骰到 $to")
          Option.when(from >= 0 && to >= 0)(Some((from, to)))
      for i <- item; h <- haul; b <- band yield MineOre(row.line, i, b, h)
    }
    rows.groupBy(_.item).collect { case (i, rs) if rs.size > 1 => r.fail(s"$File：${i.value} 写了 ${rs.size} 行（第 ${rs.map(_.line).mkString("、")} 行）") }
    val rest = rows.filter(_.band.isEmpty)
    if rest.size != 1 then r.fail(s"$File：掷骰段空着的「其余」那行要正好一行，现在 ${rest.size} 行")
    rows.filter(_.band.nonEmpty).combinations(2).foreach {
      case Vector(a, b) =>
        val ((af, at), (bf, bt)) = (a.band.get, b.band.get)
        if af <= bt && bf <= at then r.fail(s"$File：${a.item.value}（$af～$at）和${b.item.value}（$bf～$bt）的掷骰段重叠")
      case _ => ()
    }
    r.result(MineOreTable(rows))

  /** 矿石在物品表里有；各段在掷骰范围内（economy.tsv 的 mineOreRoll） */
  def check(t: MineOreTable, economy: EconomyParams.Values, items: ItemTable): List[String] =
    val roll = economy(EconomyParams.mineOreRoll)
    t.rows.toList.flatMap { o =>
      Option.when(items.item(o.item).isEmpty)(s"$File 第 ${o.line} 行：物品表 ${ItemTable.File} 里没有「${o.item.value}」").toList ++
        o.band.collect { case (_, to) if to >= roll => s"$File 第 ${o.line} 行：${o.item.value}的段到 $to，掷骰只有 0～${roll - 1}（${EconomyParams.File} 的 mineOreRoll = $roll）" }
    }
