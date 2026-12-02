package mir.tuning

import scala.collection.immutable.VectorMap

import mir.core.{ItemName, MapId, MonsterName}
import mir.data.Catalog

/** 掉率：每掷一次掉的概率 num/den（0 ≤ num ≤ den，den ≥ 1）。表里写成 1/50、3/200，1 = 必掉，0 = 不掉。 */
final case class DropOdds(num: Int, den: Int):
  def chance: Double = num.toDouble / den
  /** 表里的写法 */
  def text: String = if num == 0 then "0" else if num == den then "1" else s"$num/$den"

object DropOdds:
  val Never: DropOdds  = DropOdds(0, 1)
  val Always: DropOdds = DropOdds(1, 1)
  /** 分母上限：Rng.random 收 Int */
  val MaxDen = 1_000_000_000
  private val Fraction = "([1-9][0-9]{0,9})/([1-9][0-9]{0,9})".r

  def parse(raw: String): Either[String, DropOdds] = raw match
    case "0" => Right(Never)
    case "1" => Right(Always)
    case Fraction(a, b) =>
      val (n, d) = (a.toLong, b.toLong)
      if d > MaxDen then Left(s"分母 $d 太大（最多 $MaxDen）")
      else if n > d then Left(s"$raw 大于 1")
      else Right(DropOdds(n.toInt, d.toInt))
    case _ => Left(s"「$raw」不是掉率（写成 1/50、3/200 这样的分数，或 1、0）")

/** 一行：掷中掉什么、几个（可叠的一叠、不可叠的这么多件；金币是基数），每只掷几次（各次独立）。 */
final case class DropLine(item: ItemName, odds: DropOdds, amount: Int, rolls: Int):
  def isGold: Boolean = item == DropLine.Gold

object DropLine:
  /** 物品列写「金币」就是金币 */
  val Gold: ItemName = ItemName("金币")

/**
 * 一种怪的爆率：elsewhere 是表里地图写 * 的行（没单写的图都用它），maps 是单写了某张图的行；都按物品名索引、保持表里的先后。
 * 某张图上每样物品先看这张图的行，没有再看 * 行。
 */
final case class MonsterDrops(elsewhere: VectorMap[ItemName, DropLine], maps: Map[MapId, VectorMap[ItemName, DropLine]]):
  def on(map: MapId): List[DropLine] =
    val here = maps.getOrElse(map, VectorMap.empty)
    (elsewhere.keys ++ here.keys.filterNot(elsewhere.contains)).toList.map(k => here.getOrElse(k, elsewhere(k)))

/**
 * 爆率表 drops.tsv（#1520，用户 12-01 定：全部用表，表里写多少就是多少）：怪名 × 地图 × 物品 → 实际掉率、数量、每只掷几次。
 * 代码不再乘倍数、不保底、不按刷新打折；打死一只最多掉几件仍按 rates.tsv 的 maxDropsPerKill（DropRules.cap）。
 * 表里一行的「地图」可以写几张图（#1536，空格分开），解码时展开成每张图一行；titles 是「图名」格子里写了的「图编号 → 图名」，只用来和游戏数据对。
 */
final case class DropTable(monsters: Map[MonsterName, MonsterDrops], titles: Set[(MapId, String)] = Set.empty):
  /** 这只怪在这张图上被打死时要掷的行；表里没有就是空 */
  def on(m: MonsterName, map: MapId): List[DropLine] = monsters.get(m).fold(Nil)(_.on(map))

object DropTable extends TableOf[DropTable]:
  val File = "drops.tsv"

  override def verify(t: Tables, catalog: mir.data.Catalog): List[String] = check(t.drops, t.spawns, t.monsters, t.items, catalog)
  private val MonsterCol = "怪名"
  private val MapCol     = "地图"
  private val TitleCol   = "图名"
  private val ItemCol    = "物品"
  private val OddsCol    = "掉率"
  private val AmountCol  = "数量"
  private val RollsCol   = "次数"
  private val Columns    = Vector(MonsterCol, MapCol, TitleCol, ItemCol, OddsCol, AmountCol, RollsCol)
  /** 地图列写它表示「没单写的图」 */
  val Elsewhere = "*"

  /** 一行管哪些图：* 或几张单写的图 */
  private enum Where:
    case Rest
    case Maps(ids: List[MapId])

  /** 展开后的一行（解码中间用）：map 为空是 * 行 */
  private final case class Row(monster: MonsterName, map: Option[MapId], line: DropLine, at: Int)

  /** 拆格子里空格分开的几项 */
  private def words(cell: String): List[String] = cell.split(" +").toList.filter(_.nonEmpty)

  /** 地图格：单独一个 *，或空格分开的几个图编号（不重复、不夹 *） */
  private def where(row: Sheet.Row): Either[String, Where] = words(row(MapCol)) match
    case Nil                => Left(s"$File 第 ${row.line} 行：「$MapCol」是空的")
    case List(Elsewhere)    => Right(Where.Rest)
    case ids if ids.contains(Elsewhere) => Left(s"$File 第 ${row.line} 行「$MapCol」：* 要单独写一行，不能和图编号写在一起")
    case ids if ids.distinct.size < ids.size => Left(s"$File 第 ${row.line} 行「$MapCol」：同一张图写了两次")
    case ids                => Right(Where.Maps(ids.map(MapId(_))))

  /** 图名格：空着不查；填了就要和地图格一一对应（* 行不填） */
  private def titles(row: Sheet.Row, w: Where): Either[String, List[(MapId, String)]] = (w, words(row(TitleCol))) match
    case (_, Nil)                                     => Right(Nil)
    case (Where.Maps(ids), ts) if ts.size == ids.size => Right(ids.zip(ts))
    case (Where.Maps(ids), ts) => Left(s"$File 第 ${row.line} 行「$TitleCol」：写了 ${ts.size} 个图名，地图有 ${ids.size} 张（要一一对应、空格分开）")
    case (Where.Rest, _)       => Left(s"$File 第 ${row.line} 行「$TitleCol」：地图写 * 的行不填图名")

  def decode(s: Sheet): Either[List[String], DropTable] =
    val r = Reader()
    if s.dataColumns != Columns then
      r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    val parsed = s.rows.flatMap { row =>
      List(MonsterCol, ItemCol).filter(row(_).isEmpty).foreach(c => r.fail(s"$File 第 ${row.line} 行：「$c」是空的"))
      val odds = DropOdds.parse(row(OddsCol)).left.map(e => s"$File 第 ${row.line} 行「$OddsCol」：$e")
      val parsedRow = for
        w <- where(row)
        t <- titles(row, w)
        o <- odds
        a <- Sheet.int(row, File, AmountCol, 1, 100_000_000)
        n <- Sheet.int(row, File, RollsCol, 1, 1_000)
      yield
        val line  = DropLine(ItemName(row(ItemCol)), o, a.toInt, n.toInt)
        val maps  = w match
          case Where.Rest      => List(None)
          case Where.Maps(ids) => ids.map(Some(_))
        (maps.map(Row(MonsterName(row(MonsterCol)), _, line, row.line)), t)
      parsedRow.fold(e => { r.fail(e); None }, Some(_))
    }
    val lines = parsed.flatMap(_._1)
    lines.groupBy(x => (x.monster, x.map, x.line.item)).collect {
      case ((m, map, item), xs) if xs.size > 1 =>
        r.fail(s"$File：${m.value} 在 ${map.fold(Elsewhere)(_.value)} 的 ${item.value} 写了 ${xs.size} 行（第 ${xs.map(_.at).mkString("、")} 行）")
    }
    val monsters = lines.groupBy(_.monster).map { (m, ls) =>
      def keyed(xs: Vector[Row]) = VectorMap.from(xs.map(x => x.line.item -> x.line))
      val (star, placed) = ls.partitionMap(x => x.map.map(_ -> x).toRight(x))
      m -> MonsterDrops(keyed(star), placed.groupMap(_._1)(_._2).view.mapValues(keyed).toMap)
    }
    r.result(DropTable(monsters, parsed.flatMap(_._2).toSet))

  /**
   * 和怪物表、游戏数据、刷怪表（spawns.tsv）对一遍：怪名在怪物表里有，物品在物品表里有，地图在游戏数据里有；单写了某张图的怪真刷在那张图上（图编号写错时那张图会悄悄退回 * 行）；
   * 表里有的怪，每个刷它的图都查得到行（没有 * 行的怪刷到新图上会悄悄什么都不掉）。
   */
  def check(t: DropTable, spawns: SpawnTable, monsterTable: MonsterTable, itemTable: ItemTable, catalog: Catalog): List[String] =
    val monsters = t.monsters.keys.filterNot(monsterTable.rows.contains).map(m => s"$File：怪物表 ${MonsterTable.File} 里没有怪「${m.value}」")
    val all      = t.monsters.values.toList
    val items = all.flatMap(d => d.elsewhere.keys ++ d.maps.values.flatMap(_.keys)).distinct
      .filterNot(i => i == DropLine.Gold || itemTable.item(i).isDefined).map(i => s"$File：物品表 ${ItemTable.File} 里没有物品「${i.value}」")
    val maps = all.flatMap(_.maps.keys).distinct.filterNot(catalog.map(_).isDefined).map(m => s"$File：游戏数据里没有地图「${m.value}」")
    val haunts = spawns.rows.map(s => (s.monster, s.map)).toSet
    val stray = for
      (m, d) <- t.monsters.toList
      map    <- d.maps.keys
      if catalog.map(map).isDefined && !haunts((m, map))
    yield s"$File：${m.value} 单写了地图 ${map.value}，但它不刷在那张图（图编号写错了？）"
    val bare = haunts.toList.collect {
      case (m, map) if t.monsters.contains(m) && t.on(m, map).isEmpty =>
        s"$File：${m.value} 刷在 ${map.value}，表里既没有这张图的行也没有 * 行，在那里打死什么都不掉"
    }
    (monsters.toList ++ items ++ maps ++ stray ++ bare ++ MapTitles.check(File, t.titles, catalog)).sorted
