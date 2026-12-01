package mir.tuning

import mir.core.{Cell, MapId}
import mir.data.Catalog

/** 一张图的安全区（原版 InSafeZone）：安全区里不能打人、也不能被人打。 */
enum SafeArea:
  /** 整张图（本服：城里的店铺、客栈、仓库、房屋，#1230） */
  case Whole
  /** 这些点（原版出生点）横竖 mir.rules.SafeZone.Radius 格内 */
  case Around(points: List[Cell])

/** 攻沙巴克的两张战场图（#1441） */
enum SiegeGround:
  case City, Palace

/** 地图表的一行：本服给这张图定的规矩，空的那项就是没有。 */
final case class MapRow(
    map: MapId,
    title: String,
    safe: Option[SafeArea],
    siege: Option[SiegeGround],
    /** 试炼房打完送回这张图的这一格 */
    trialExit: Option[Cell],
    /** 怪物图鉴的栏目名（mir.rules.Bestiary.Shelves） */
    shelf: Option[String]
)

/**
 * 地图表 maps.tsv（#1544，用户 12-01 定「地图属性进一张表」）：游戏数据里的每张图一行，按从比奇走过去的先后排。
 * 只放本服的地图规矩（安全区、攻沙巴克战场、试炼出口、图鉴栏目）；原版数据表带的标记（竞技 FIGHT、不能用药等）仍在 game.json 的 MapDef.flags。
 * 攻沙巴克的城区、皇宫和试炼出口各正好一张图，解码时就挑出来（siegeCity、siegePalace、trialExit），用的地方不用再判断有没有。
 */
final case class MapTable(rows: Vector[MapRow], siegeCity: MapId, siegePalace: MapId, trialExitMap: MapId, trialExitAt: Cell):
  private lazy val byMap: Map[MapId, MapRow] = rows.map(r => r.map -> r).toMap
  def apply(m: MapId): Option[MapRow] = byMap.get(m)
  def safeArea(m: MapId): Option[SafeArea] = byMap.get(m).flatMap(_.safe)
  /** 攻沙巴克的两张图：参战的真人到了别的图就算出局 */
  def battlefield: Set[MapId] = Set(siegeCity, siegePalace)
  /** 图鉴这一栏的图，按表里的先后 */
  def shelf(label: String): List[MapId] = rows.iterator.filter(_.shelf.contains(label)).map(_.map).toList

object MapTable:
  val File = "maps.tsv"
  private val MapCol    = "编号"
  private val TitleCol  = "图名"
  private val SafeCol   = "安全区"
  private val SiegeCol  = "攻沙"
  private val TrialCol  = "试炼出口"
  private val ShelfCol  = "图鉴"
  private val Columns   = Vector(MapCol, TitleCol, SafeCol, SiegeCol, TrialCol, ShelfCol)
  private val WholeText = "整张"
  private val SiegeText = Map("城区" -> SiegeGround.City, "皇宫" -> SiegeGround.Palace)
  private val CellText  = "(0|[1-9][0-9]{0,3}),(0|[1-9][0-9]{0,3})".r

  private def cell(row: Sheet.Row, col: String, raw: String): Either[String, Cell] = raw match
    case CellText(x, y) => Right(Cell(x.toInt, y.toInt))
    case _              => Left(s"$File 第 ${row.line} 行「$col」：「$raw」不是「X,Y」坐标（半角数字和逗号）")

  private def safeArea(row: Sheet.Row): Either[String, Option[SafeArea]] = row(SafeCol) match
    case ""        => Right(None)
    case WholeText => Right(Some(SafeArea.Whole))
    case raw =>
      raw.split("\\s+").toList.foldLeft[Either[String, List[Cell]]](Right(Nil)) { (acc, t) =>
        acc.flatMap(cs => cell(row, SafeCol, t).map(cs :+ _))
      }.map(cs => Some(SafeArea.Around(cs)))

  private def siege(row: Sheet.Row): Either[String, Option[SiegeGround]] = row(SiegeCol) match
    case ""  => Right(None)
    case raw => SiegeText.get(raw).map(Some(_)).toRight(s"$File 第 ${row.line} 行「$SiegeCol」：「$raw」要是「${SiegeText.keys.mkString("」或「")}」或空")

  def decode(s: Sheet): Either[List[String], MapTable] =
    val r = Reader()
    if s.dataColumns != Columns then
      r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    val rows = s.rows.flatMap { row =>
      val empty = List(MapCol, TitleCol).filter(row(_).isEmpty)
      empty.foreach(c => r.fail(s"$File 第 ${row.line} 行：「$c」是空的"))
      val parsed = for
        safe  <- safeArea(row)
        side  <- siege(row)
        trial <- Option.when(row(TrialCol).nonEmpty)(cell(row, TrialCol, row(TrialCol))).fold(Right(None))(_.map(Some(_)))
      yield MapRow(MapId(row(MapCol)), row(TitleCol), safe, side, trial, Option.when(row(ShelfCol).nonEmpty)(row(ShelfCol)))
      parsed.fold(e => { r.fail(e); None }, d => Option.when(empty.isEmpty)(d))
    }
    rows.groupBy(_.map).collect { case (m, rs) if rs.size > 1 => r.fail(s"$File：图「${m.value}」写了 ${rs.size} 行") }
    def single[A](what: String)(pick: MapRow => Option[A]): Option[(MapId, A)] =
      rows.flatMap(row => pick(row).map(row.map -> _)) match
        case Vector(one) => Some(one)
        case many =>
          r.fail(s"$File：${what}要正好一张图，现在是 ${many.size} 张${if many.isEmpty then "" else many.map(_._1.value).mkString("（", "、", "）")}")
          None
    val city   = single("攻沙「城区」")(_.siege.filter(_ == SiegeGround.City))
    val palace = single("攻沙「皇宫」")(_.siege.filter(_ == SiegeGround.Palace))
    val exit   = single("试炼出口")(_.trialExit)
    r.result(MapTable(rows, city.get._1, palace.get._1, exit.get._1, exit.get._2))

  /**
   * 和游戏数据对一遍：游戏数据里的图每张正好一行、表里没有多写的图，图名对得上，坐标在图内；
   * 图鉴的栏目名都是 Bestiary.Shelves 里的，每栏至少一张图。
   */
  def check(t: MapTable, catalog: Catalog): List[String] =
    val listed  = t.rows.map(_.map).toSet
    val missing = catalog.data.maps.filterNot(m => listed(m.id)).map(m => s"$File：游戏数据里的图「${m.id.value} ${m.title}」没写")
    val extra   = t.rows.filter(r => catalog.map(r.map).isEmpty).map(r => s"$File：游戏数据里没有地图「${r.map.value}」")
    val titles  = MapTitles.check(File, t.rows.map(r => r.map -> r.title).toSet, catalog)
    val outside = t.rows.flatMap { r =>
      val cells = r.safe.collect { case SafeArea.Around(ps) => ps }.getOrElse(Nil) ++ r.trialExit
      catalog.map(r.map).toList.flatMap(m =>
        cells.filter(c => c.x >= m.width || c.y >= m.height).map(c => s"$File：图「${r.map.value}」的坐标 (${c.x},${c.y}) 在图外（图是 ${m.width}×${m.height}）"))
    }
    val labels  = mir.rules.Bestiary.Shelves.map(_.label)
    val unknown = t.rows.flatMap(_.shelf).distinct.filterNot(labels.contains).map(l => s"$File：图鉴没有「$l」这一栏（栏目在 Bestiary.Shelves）")
    val bare    = labels.filter(t.shelf(_).isEmpty).map(l => s"$File：图鉴「$l」这一栏一张图都没写")
    (missing ++ extra ++ titles ++ outside ++ unknown ++ bare).toList.distinct.sorted
