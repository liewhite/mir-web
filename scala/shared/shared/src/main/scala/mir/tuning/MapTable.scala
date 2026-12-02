package mir.tuning

import mir.core.{Cell, MapId}
import mir.data.Catalog

/** 一张图的安全区（原版 InSafeZone）：安全区里不能打人、也不能被人打。 */
enum SafeArea:
  /** 整张图（本服：城里的店铺、客栈、仓库、房屋，#1230） */
  case Whole
  /** 这些点（城的那一点和另写的原版出生点）横竖 mir.rules.SafeZone.Radius 格内 */
  case Around(points: List[Cell])

/** 走路跑步的脚步声用哪一套（#1577 进表；搬表前代码按图编号 D 开头认洞穴） */
enum Footing(val label: String):
  case Ground extends Footing("")
  case Cave   extends Footing("洞穴")

/** 攻沙巴克的两张战场图（#1441） */
enum SiegeGround:
  case City, Palace

/** 地图表的一行：本服给这张图定的规矩，空的那项就是没有。 */
final case class MapRow(
    map: MapId,
    title: String,
    /** 安全区：城的那一点自动算进去（#1545），不用在安全区列重写 */
    safe: Option[SafeArea],
    /**
     * 城（#1545，用户 12-02 定「每座城只留一个点」）：这张图是城时的那一点。传送菜单的城市行落在这里（菜单那行不写坐标），
     * 安全区以它为中心；带「出生」的那座城还是新角色出生、回城卷、死后回城复活的地方。
     */
    town: Option[Cell],
    siege: Option[SiegeGround],
    /** 试炼房打完送回这张图的这一格 */
    trialExit: Option[Cell],
    /** 怪物图鉴的栏目名（图鉴栏目表 bestiary.tsv） */
    shelf: Option[String],
    /** 脚步声 */
    footing: Footing = Footing.Ground
)

/**
 * 地图表 maps.tsv（#1544，用户 12-01 定「地图属性进一张表」）：游戏数据里的每张图一行，按从比奇走过去的先后排。
 * 只放本服的地图规矩（安全区、攻沙巴克战场、试炼出口、图鉴栏目）；原版数据表带的标记（竞技 FIGHT、不能用药等）仍在 game.json 的 MapDef.flags。
 * 攻沙巴克的城区、皇宫、试炼出口和出生的城各正好一张图，解码时就挑出来（siegeCity、siegePalace、trialExit、home），用的地方不用再判断有没有。
 */
final case class MapTable(rows: Vector[MapRow], siegeCity: MapId, siegePalace: MapId, trialExitMap: MapId, trialExitAt: Cell, homeMap: MapId, homeAt: Cell):
  private lazy val byMap: Map[MapId, MapRow] = rows.map(r => r.map -> r).toMap
  def apply(m: MapId): Option[MapRow] = byMap.get(m)
  def safeArea(m: MapId): Option[SafeArea] = byMap.get(m).flatMap(_.safe)
  /** 这张图的脚步声（表里没有的图按地面） */
  def footing(m: MapId): Footing = byMap.get(m).fold(Footing.Ground)(_.footing)
  /** 这张图是城时的那一点（传送菜单的城市行落在这里） */
  def town(m: MapId): Option[Cell] = byMap.get(m).flatMap(_.town)
  /** 攻沙巴克的两张图：参战的真人到了别的图就算出局 */
  def battlefield: Set[MapId] = Set(siegeCity, siegePalace)
  /** 图鉴这一栏的图，按表里的先后 */
  def shelf(label: String): List[MapId] = rows.iterator.filter(_.shelf.contains(label)).map(_.map).toList

object MapTable extends TableOf[MapTable]:
  val File = "maps.tsv"

  override def verify(t: Tables, catalog: mir.data.Catalog): List[String] = check(t.maps, t.bestiary, catalog)
  private val MapCol    = "编号"
  private val TitleCol  = "图名"
  private val SafeCol   = "安全区"
  private val TownCol   = "城"
  private val HomeCol   = "出生"
  private val SiegeCol  = "攻沙"
  private val TrialCol  = "试炼出口"
  private val ShelfCol  = "图鉴"
  private val FootCol   = "脚步声"
  private val Columns   = Vector(MapCol, TitleCol, SafeCol, TownCol, HomeCol, SiegeCol, TrialCol, ShelfCol, FootCol)
  private val WholeText = "整张"
  private val HomeText  = "是"
  private val SiegeText = Map("城区" -> SiegeGround.City, "皇宫" -> SiegeGround.Palace)
  private val CellText  = "(0|[1-9][0-9]{0,3}),(0|[1-9][0-9]{0,3})".r

  private def cell(row: Sheet.Row, col: String, raw: String): Either[String, Cell] = raw match
    case CellText(x, y) => Right(Cell(x.toInt, y.toInt))
    case _              => Left(s"$File 第 ${row.line} 行「$col」：「$raw」不是「X,Y」坐标（半角数字和逗号）")

  /** 安全区列加上城的那一点：都空 = 没有安全区；「整张」的图不能是城（城的那一点就没意义了） */
  private def safeArea(row: Sheet.Row, town: Option[Cell]): Either[String, Option[SafeArea]] = (row(SafeCol), town) match
    case ("", None)        => Right(None)
    case (WholeText, None) => Right(Some(SafeArea.Whole))
    case (WholeText, Some(_)) => Left(s"$File 第 ${row.line} 行：安全区「$WholeText」的图不能写「$TownCol」")
    case (raw, _) =>
      raw.split("\\s+").toList.filter(_.nonEmpty).foldLeft[Either[String, List[Cell]]](Right(Nil)) { (acc, t) =>
        acc.flatMap(cs => cell(row, SafeCol, t).map(cs :+ _))
      }.map(cs => Some(SafeArea.Around(town.toList ++ cs)))

  private def optCell(row: Sheet.Row, col: String): Either[String, Option[Cell]] =
    Option.when(row(col).nonEmpty)(cell(row, col, row(col))).fold(Right(None))(_.map(Some(_)))

  private def home(row: Sheet.Row): Either[String, Boolean] = row(HomeCol) match
    case ""       => Right(false)
    case HomeText => Right(true)
    case raw      => Left(s"$File 第 ${row.line} 行「$HomeCol」：「$raw」要是「$HomeText」或空")

  private def siege(row: Sheet.Row): Either[String, Option[SiegeGround]] = row(SiegeCol) match
    case ""  => Right(None)
    case raw => SiegeText.get(raw).map(Some(_)).toRight(s"$File 第 ${row.line} 行「$SiegeCol」：「$raw」要是「${SiegeText.keys.mkString("」或「")}」或空")

  private def footing(row: Sheet.Row): Either[String, Footing] =
    Footing.values.find(_.label == row(FootCol))
      .toRight(s"$File 第 ${row.line} 行「$FootCol」：「${row(FootCol)}」要是${Footing.values.filter(_.label.nonEmpty).map(f => s"「${f.label}」").mkString("或")}或空（地面）")

  def decode(s: Sheet): Either[List[String], MapTable] =
    val r = Reader()
    if s.dataColumns != Columns then
      r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    val parsed = s.rows.flatMap { row =>
      val empty = List(MapCol, TitleCol).filter(row(_).isEmpty)
      empty.foreach(c => r.fail(s"$File 第 ${row.line} 行：「$c」是空的"))
      val cols = for
        town  <- optCell(row, TownCol)
        safe  <- safeArea(row, town)
        born  <- home(row)
        _     <- Either.cond(!born || town.nonEmpty, (), s"$File 第 ${row.line} 行：「$HomeCol」的图要写「$TownCol」（出生在城的那一点）")
        side  <- siege(row)
        trial <- optCell(row, TrialCol)
        foot  <- footing(row)
      yield (MapRow(MapId(row(MapCol)), row(TitleCol), safe, town, side, trial, Option.when(row(ShelfCol).nonEmpty)(row(ShelfCol)), foot), born)
      cols.fold(e => { r.fail(e); None }, d => Option.when(empty.isEmpty)(d))
    }
    val born = parsed.collect { case (row, true) => row }
    val rows = parsed.map(_._1)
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
    val start  = born match
      case Vector(one) => one.town.map(one.map -> _)
      case many =>
        r.fail(s"$File：「$HomeCol」要正好一张图，现在是 ${many.size} 张${if many.isEmpty then "" else many.map(_.map.value).mkString("（", "、", "）")}")
        None
    r.result(MapTable(rows, city.get._1, palace.get._1, exit.get._1, exit.get._2, start.get._1, start.get._2))

  /**
   * 和游戏数据对一遍：游戏数据里的图每张正好一行、表里没有多写的图，图名对得上，坐标在图内（城的那一点能不能走要地形，服务端换表时另查）；
   * 图鉴的栏目名都是图鉴栏目表 bestiary.tsv 里的，每栏至少一张图。
   */
  def check(t: MapTable, shelves: BestiaryTable, catalog: Catalog): List[String] =
    val listed  = t.rows.map(_.map).toSet
    val missing = catalog.data.maps.filterNot(m => listed(m.id)).map(m => s"$File：游戏数据里的图「${m.id.value} ${m.title}」没写")
    val extra   = t.rows.filter(r => catalog.map(r.map).isEmpty).map(r => s"$File：游戏数据里没有地图「${r.map.value}」")
    val titles  = MapTitles.check(File, t.rows.map(r => r.map -> r.title).toSet, catalog)
    val outside = t.rows.flatMap { r =>
      val cells = r.safe.collect { case SafeArea.Around(ps) => ps }.getOrElse(Nil) ++ r.trialExit ++ r.town
      catalog.map(r.map).toList.flatMap(m =>
        cells.filter(c => c.x >= m.width || c.y >= m.height).map(c => s"$File：图「${r.map.value}」的坐标 (${c.x},${c.y}) 在图外（图是 ${m.width}×${m.height}）"))
    }
    val labels  = shelves.labels
    val unknown = t.rows.flatMap(_.shelf).distinct.filterNot(labels.contains).map(l => s"$File：图鉴没有「$l」这一栏（栏目在 ${BestiaryTable.File}）")
    val bare    = labels.filter(t.shelf(_).isEmpty).map(l => s"$File：图鉴「$l」这一栏一张图都没写")
    (missing ++ extra ++ titles ++ outside ++ unknown ++ bare).toList.distinct.sorted
