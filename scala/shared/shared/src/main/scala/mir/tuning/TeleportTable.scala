package mir.tuning

import mir.core.{Cell, MapId, TeleportRef}
import mir.data.Catalog

/** 传送菜单的一个目的地：group 是第一层按钮（城市、各地区），name 是第二层。 */
final case class TeleportDef(group: String, name: String, map: MapId, x: Int, y: Int):
  def at: Cell         = Cell(x, y)
  def ref: TeleportRef = TeleportRef(group, name)

/**
 * 传送菜单表 teleports.tsv（#1532，用户 12-01 定：传送菜单也用表，mir176 照用户的规矩手动编辑）：一行一个目的地，按表里的先后列，
 * 分组按第一次出现的先后排。落在城里的那几行不写坐标，落点就是地图表里这座城的那一点（#1545，用户 12-02 定每座城只留一个点）。titles 是表里填了的「图编号 → 图名」格子，只用来和游戏数据对（防图编号写错）。
 */
final case class TeleportTable(rows: Vector[TeleportDef], titles: Set[(MapId, String)] = Set.empty):
  private lazy val byRef: Map[TeleportRef, TeleportDef] = rows.map(t => t.ref -> t).toMap
  def apply(r: TeleportRef): Option[TeleportDef] = byRef.get(r)
  /** 分组，按第一次出现的先后 */
  def groups: Vector[String] = rows.map(_.group).distinct
  /** 落在这张图上的目的地 */
  def on(map: MapId): Vector[TeleportDef] = rows.filter(_.map == map)

object TeleportTable extends TableDef:
  type Out = TeleportTable
  val File = "teleports.tsv"

  /** 城市行落在地图表的城上：地图表解不开时只报地图表的错 */
  def read(s: Sheet, earlier: Tables.Earlier): Either[List[String], TeleportTable] =
    earlier(MapTable).toRight(Nil).flatMap(decode(s, _))

  override def verify(t: Tables, catalog: mir.data.Catalog): List[String] = check(t.teleports, catalog)

  private val GroupCol  = "分组"
  private val NameCol   = "名字"
  private val MapCol    = "地图"
  private val TitleCol  = "图名"
  private val XCol      = "X"
  private val YCol      = "Y"
  private val Columns   = Vector(GroupCol, NameCol, MapCol, TitleCol, XCol, YCol)

  /** maps：地图表，城的落点从它的「城」列取 */
  def decode(s: Sheet, maps: MapTable): Either[List[String], TeleportTable] =
    val r = Reader()
    if s.dataColumns != Columns then
      r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    val rows = s.rows.flatMap { row =>
      val empty = List(GroupCol, NameCol, MapCol).filter(row(_).isEmpty)
      empty.foreach(c => r.fail(s"$File 第 ${row.line} 行：「$c」是空的"))
      val map = MapId(row(MapCol))
      val at: Either[String, Cell] = (maps.town(map), row(XCol).isEmpty && row(YCol).isEmpty) match
        case (Some(town), true) => Right(town)
        case (Some(_), false) =>
          Left(s"$File 第 ${row.line} 行：图「${map.value}」是城，落点就是地图表 ${MapTable.File} 里「城」那一点，「$XCol」「$YCol」不写")
        case (None, _) =>
          for
            x <- Sheet.int(row, File, XCol, 0, 10_000)
            y <- Sheet.int(row, File, YCol, 0, 10_000)
          yield Cell(x.toInt, y.toInt)
      val dest = at.map(c => TeleportDef(row(GroupCol), row(NameCol), map, c.x, c.y))
      dest.fold(e => { r.fail(e); None }, d => Option.when(empty.isEmpty)(d))
    }
    rows.groupBy(_.ref).collect { case (k, ds) if ds.size > 1 => r.fail(s"$File：分组「${k.group}」里「${k.name}」写了 ${ds.size} 行（同组不能重名）") }
    if s.rows.isEmpty then r.fail(s"$File：至少要写一行")
    val titles = s.rows.collect { case row if row(TitleCol).nonEmpty => MapId(row(MapCol)) -> row(TitleCol) }.toSet
    r.result(TeleportTable(rows, titles))

  /**
   * 和游戏数据对一遍：图在游戏数据里有、落点在图内、填了的图名对得上。
   * 不传 boss 层（用户 11-25 #1315）是编辑规矩，写在表头、由编辑的人守，代码不查（用户 12-01 #1536 定）。
   * 落点能不能走要地形，在服务端换表时另查（mir.server.game.GameServer），内置表由 TeleportTableSpec 对着地图文件查。
   */
  def check(t: TeleportTable, catalog: Catalog): List[String] =
    val places = t.rows.flatMap { d =>
      catalog.map(d.map) match
        case None => Some(s"$File：「${d.group} · ${d.name}」的地图「${d.map.value}」游戏数据里没有")
        case Some(m) if d.x >= m.width || d.y >= m.height =>
          Some(s"$File：「${d.group} · ${d.name}」的落点 (${d.x},${d.y}) 在图 ${d.map.value} 外（图是 ${m.width}×${m.height}）")
        case Some(_) => None
    }
    (places ++ MapTitles.check(File, t.titles, catalog)).toList.distinct.sorted
