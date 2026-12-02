package mir.tuning

import mir.core.{Cell, MapId, MonsterName}
import mir.data.Catalog

/** 刷怪点：在 map 图 (x, y) 周围 radius 格内保持 count 只，死了 minutes 分钟后补满。 */
final case class SpawnDef(map: MapId, x: Int, y: Int, monster: MonsterName, radius: Int, count: Int, minutes: Int):
  def at: Cell = Cell(x, y)

/**
 * 刷怪表 spawns.tsv（#1528，用户 12-01 定：刷怪和爆率一样用表）：一行一个刷怪点，按表里的先后。刷新分钟是实际的补怪间隔，代码不再封顶。
 * 同一张图同种怪同一中心可以有几行：按先后算第几个（mir.world.SpawnKey），停服快照、换表都按它认刷怪点。
 * titles 是表里填了的「图编号 → 图名」格子，只用来和游戏数据对（防图编号写错）。
 */
final case class SpawnTable(rows: Vector[SpawnDef], titles: Set[(MapId, String)] = Set.empty):
  private lazy val byMap: Map[MapId, Vector[SpawnDef]] = rows.groupBy(_.map)
  /** 这张图的刷怪点（按表里的先后） */
  def on(map: MapId): Vector[SpawnDef] = byMap.getOrElse(map, Vector.empty)

object SpawnTable extends TableOf[SpawnTable]:
  val File = "spawns.tsv"

  override def verify(t: Tables, catalog: mir.data.Catalog): List[String] = check(t.spawns, t.monsters, catalog)
  private val MapCol     = "地图"
  private val TitleCol   = "图名"
  private val MonsterCol = "怪名"
  private val XCol       = "X"
  private val YCol       = "Y"
  private val RadiusCol  = "范围"
  private val CountCol   = "数量"
  private val MinutesCol = "刷新分钟"
  private val Columns    = Vector(MapCol, TitleCol, MonsterCol, XCol, YCol, RadiusCol, CountCol, MinutesCol)

  def decode(s: Sheet): Either[List[String], SpawnTable] =
    val r = Reader()
    if s.dataColumns != Columns then
      r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    val rows = s.rows.flatMap { row =>
      List(MapCol, MonsterCol).filter(row(_).isEmpty).foreach(c => r.fail(s"$File 第 ${row.line} 行：「$c」是空的"))
      val spot = for
        x <- Sheet.int(row, File, XCol, 0, 10_000)
        y <- Sheet.int(row, File, YCol, 0, 10_000)
        a <- Sheet.int(row, File, RadiusCol, 0, 1_000)
        n <- Sheet.int(row, File, CountCol, 1, 1_000)
        m <- Sheet.int(row, File, MinutesCol, 1, 1_440)
      yield SpawnDef(MapId(row(MapCol)), x.toInt, y.toInt, MonsterName(row(MonsterCol)), a.toInt, n.toInt, m.toInt)
      spot.fold(e => { r.fail(e); None }, Some(_))
    }
    val titles = s.rows.collect { case row if row(TitleCol).nonEmpty => MapId(row(MapCol)) -> row(TitleCol) }.toSet
    r.result(SpawnTable(rows, titles))

  /** 和游戏数据、怪物表对一遍：图在游戏数据里有、怪在怪物表里有，填了的图名和那张图的名字一样。 */
  def check(t: SpawnTable, monsterTable: MonsterTable, catalog: Catalog): List[String] =
    val maps     = t.rows.map(_.map).distinct.filterNot(catalog.map(_).isDefined).map(m => s"$File：游戏数据里没有地图「${m.value}」")
    val monsters = t.rows.map(_.monster).distinct.filterNot(monsterTable.rows.contains).map(m => s"$File：怪物表 ${MonsterTable.File} 里没有怪「${m.value}」")
    (maps ++ monsters ++ MapTitles.check(File, t.titles, catalog)).toList.sorted
