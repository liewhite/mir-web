package mir.tuning

import mir.core.{Cell, MapId, TeleportRef}
import mir.data.Catalog
import mir.model.MonsterRank

/** 传送菜单的一个目的地：group 是第一层按钮（城市、各地区），name 是第二层；bossOk = 这张图刷 boss 也照列（表里明写的例外）。 */
final case class TeleportDef(group: String, name: String, map: MapId, x: Int, y: Int, bossOk: Boolean = false):
  def at: Cell         = Cell(x, y)
  def ref: TeleportRef = TeleportRef(group, name)

/**
 * 传送菜单表 teleports.tsv（#1532，用户 12-01 定：传送菜单也用表，mir176 照用户的规矩手动编辑）：一行一个目的地，按表里的先后列，
 * 分组按第一次出现的先后排。titles 是表里填了的「图编号 → 图名」格子，只用来和游戏数据对（防图编号写错）。
 */
final case class TeleportTable(rows: Vector[TeleportDef], titles: Set[(MapId, String)] = Set.empty):
  private lazy val byRef: Map[TeleportRef, TeleportDef] = rows.map(t => t.ref -> t).toMap
  def apply(r: TeleportRef): Option[TeleportDef] = byRef.get(r)
  /** 分组，按第一次出现的先后 */
  def groups: Vector[String] = rows.map(_.group).distinct
  /** 落在这张图上的目的地 */
  def on(map: MapId): Vector[TeleportDef] = rows.filter(_.map == map)

object TeleportTable:
  val File = "teleports.tsv"
  private val GroupCol  = "分组"
  private val NameCol   = "名字"
  private val MapCol    = "地图"
  private val TitleCol  = "图名"
  private val XCol      = "X"
  private val YCol      = "Y"
  private val BossOkCol = "有boss照列"
  private val Columns   = Vector(GroupCol, NameCol, MapCol, TitleCol, XCol, YCol, BossOkCol)

  def decode(s: Sheet): Either[List[String], TeleportTable] =
    val r = Reader()
    if s.dataColumns != Columns then
      r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    val rows = s.rows.flatMap { row =>
      val empty = List(GroupCol, NameCol, MapCol).filter(row(_).isEmpty)
      empty.foreach(c => r.fail(s"$File 第 ${row.line} 行：「$c」是空的"))
      val bossOk = row(BossOkCol) match
        case ""   => Right(false)
        case "是" => Right(true)
        case v    => Left(s"$File 第 ${row.line} 行「$BossOkCol」：要么空着、要么写「是」，现在是「$v」")
      val dest = for
        x <- Sheet.int(row, File, XCol, 0, 10_000)
        y <- Sheet.int(row, File, YCol, 0, 10_000)
        b <- bossOk
      yield TeleportDef(row(GroupCol), row(NameCol), MapId(row(MapCol)), x.toInt, y.toInt, b)
      dest.fold(e => { r.fail(e); None }, d => Option.when(empty.isEmpty)(d))
    }
    rows.groupBy(_.ref).collect { case (k, ds) if ds.size > 1 => r.fail(s"$File：分组「${k.group}」里「${k.name}」写了 ${ds.size} 行（同组不能重名）") }
    if s.rows.isEmpty then r.fail(s"$File：至少要写一行")
    val titles = s.rows.collect { case row if row(TitleCol).nonEmpty => MapId(row(MapCol)) -> row(TitleCol) }.toSet
    r.result(TeleportTable(rows, titles))

  /**
   * 和游戏数据、刷怪表对一遍：图在游戏数据里有、落点在图内、填了的图名对得上；
   * 传送菜单不传 boss 层（用户 11-25 #1315）：目的地的图在刷怪表里刷 boss（档位按 ranks）而这行没写「有boss照列」的整份不要。
   * 落点能不能走要地形，在服务端换表时另查（mir.server.game.GameServer），内置表由 TeleportTableSpec 对着地图文件查。
   */
  def check(t: TeleportTable, spawns: SpawnTable, ranks: MonsterRanks, catalog: Catalog): List[String] =
    val places = t.rows.flatMap { d =>
      catalog.map(d.map) match
        case None => Some(s"$File：「${d.group} · ${d.name}」的地图「${d.map.value}」游戏数据里没有")
        case Some(m) if d.x >= m.width || d.y >= m.height =>
          Some(s"$File：「${d.group} · ${d.name}」的落点 (${d.x},${d.y}) 在图 ${d.map.value} 外（图是 ${m.width}×${m.height}）")
        case Some(_) => None
    }
    val titles = t.titles.toList.flatMap { (id, title) =>
      catalog.map(id).filter(_.title != title).map(m => s"$File：地图 ${id.value} 叫「${m.title}」，表里写的是「$title」（图编号写错了？）")
    }
    val bosses = t.rows.filterNot(_.bossOk).flatMap { d =>
      spawns.on(d.map).map(_.monster).distinct.filter(ranks(_) == MonsterRank.Boss).map { b =>
        s"$File：「${d.group} · ${d.name}」去的图 ${d.map.value} 刷 boss「${b.value}」（${SpawnTable.File}），传送菜单不传 boss 层：删掉这行，或确是例外就在「$BossOkCol」写「是」、备注写来历"
      }
    }
    (places ++ titles ++ bosses).toList.distinct.sorted
