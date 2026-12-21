package mir.tuning

import mir.core.{MapId, MerchantRef}
import mir.data.{Catalog, Greeting, MerchantDef, MerchantService, NpcLook, TalkSlot}

/**
 * NPC 表 npcs.tsv（#1829，用户 12-09 定：NPC 的位置、外观、开场白进表，按钮和功能照旧写在代码里）：一行一个 NPC，按表里的先后。
 * NPC 按「地图 + 名字」认（MerchantRef），同一张图上不许重名；头顶、对话框、地图上写「显示名」（空 = 名字，#1832）。
 * 商店卖的货仍在游戏数据里（ShopGoods），按 ref 对上。
 * titles 是表里填了的「图编号 → 图名」格子，只用来和游戏数据对（防图编号写错）。
 */
final case class NpcTable(rows: Vector[MerchantDef], titles: Set[(MapId, String)] = Set.empty):
  private lazy val byRef: Map[MerchantRef, MerchantDef]   = rows.map(d => d.ref -> d).toMap
  private lazy val byMap: Map[MapId, Vector[MerchantDef]] = rows.groupBy(_.map)
  def apply(r: MerchantRef): Option[MerchantDef] = byRef.get(r)
  /** 这张图上的 NPC（按表里的先后） */
  def on(map: MapId): Vector[MerchantDef] = byMap.getOrElse(map, Vector.empty)

object NpcTable extends TableOf[NpcTable]:
  val File = "npcs.tsv"

  private val MapCol     = "地图"
  private val TitleCol   = "图名"
  private val XCol       = "X"
  private val YCol       = "Y"
  private val NameCol    = "名字"
  private val ShownCol   = "显示名"
  private val LookCol    = "外观"
  private val ServiceCol = "功能"
  private val ModesCol   = "收购种类"
  private val GreetCol   = "开场白"
  private val Columns    = Vector(MapCol, TitleCol, XCol, YCol, NameCol, ShownCol, LookCol, ServiceCol, ModesCol, GreetCol)
  private val MaxMode    = 1_000L

  def decode(s: Sheet): Either[List[String], NpcTable] =
    val r = Reader()
    if s.dataColumns != Columns then
      r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    val rows = s.rows.flatMap { row =>
      val at = s"$File 第 ${row.line} 行"
      val empty = List(MapCol, NameCol, ServiceCol, GreetCol).filter(row(_).isEmpty)
      empty.foreach(c => r.fail(s"$at：「$c」是空的"))
      val service = MerchantService.values.find(_.label == row(ServiceCol))
        .toRight(s"$at：功能「${row(ServiceCol)}」不认得（只能写 ${MerchantService.values.map(_.label).mkString("、")}）")
      val modes = row(ModesCol).split(" ").toList.filter(_.nonEmpty).map(m =>
        Sheet.intText(m).filter(n => n >= 0 && n <= MaxMode).map(_.toInt).toRight(s"$at：「$ModesCol」里的「$m」不是 0～$MaxMode 的整数")
      )
      val npc = for
        x   <- Sheet.int(row, File, XCol, 0, 10_000)
        y   <- Sheet.int(row, File, YCol, 0, 10_000)
        lk  <- Sheet.int(row, File, LookCol, 0, NpcLook.MaxAppearance)
        _   <- Either.cond(NpcLook.usable(lk.toInt), (), s"$at：「$LookCol」${lk} 号在 npc 图库里没有画（${NpcLook.Blank.toList.sorted.mkString("、")} 号是空的），换一个")
        sv  <- service
        ms  <- modes.collectFirst { case Left(e) => e }.toLeft(modes.collect { case Right(n) => n })
        _   <- Either.cond(ms.isEmpty || sv == MerchantService.Shop, (), s"$at：只有商店写「$ModesCol」，${sv.label}不收东西")
        _   <- Either.cond(ms.distinct.size == ms.size, (), s"$at：「$ModesCol」有重复的")
        g   <- Greeting.parse(row(GreetCol), sv).left.map(_.map(e => s"$at：开场白$e").mkString("；"))
      yield MerchantDef(MapId(row(MapCol)), x.toInt, y.toInt, row(NameCol), Option(row(ShownCol)).filter(_.nonEmpty), lk.toInt, sv, ms, g)
      npc.fold(e => { r.fail(e); None }, d => Option.when(empty.isEmpty)(d))
    }
    rows.groupBy(_.ref).collect { case (k, ds) if ds.size > 1 => r.fail(s"$File：图「${k.map.value}」上「${k.name}」写了 ${ds.size} 行（同一张图上不能重名）") }
    rows.groupBy(d => (d.map, d.at)).collect { case ((m, c), ds) if ds.size > 1 =>
      r.fail(s"$File：图「${m.value}」(${c.x},${c.y}) 站了 ${ds.size} 个 NPC（${ds.map(_.name).mkString("、")}），一格只能站一个")
    }
    val titles = s.rows.collect { case row if row(TitleCol).nonEmpty => MapId(row(MapCol)) -> row(TitleCol) }.toSet
    r.result(NpcTable(rows, titles))

  /**
   * 和游戏数据对一遍：图在游戏数据里有、站的格子在图内且不是门（踩上去就传走，点不到 NPC）、填了的图名对得上；游戏数据里的每份货单都有对得上的商店（改了卖货商店的图或名字就对不上）。
   * 格子能不能走要地形，在服务端换表时另查（mir.server.game.GameServer），内置表由 GameServerSpec 对着地图文件查。
   */
  override def verify(t: Tables, catalog: Catalog): List[String] =
    val npcs = t(NpcTable)
    val gates = catalog.data.routes.map(g => (g.from, mir.core.Cell(g.x, g.y))).toSet
    val places = npcs.rows.flatMap { d =>
      catalog.map(d.map) match
        case None => Some(s"$File：「${d.name}」的地图「${d.map.value}」游戏数据里没有")
        case Some(m) if d.x >= m.width || d.y >= m.height =>
          Some(s"$File：「${d.name}」站的 (${d.x},${d.y}) 在图 ${d.map.value} 外（图是 ${m.width}×${m.height}）")
        case Some(_) if gates((d.map, d.at)) => Some(s"$File：「${d.name}」站的 (${d.x},${d.y}) 是图 ${d.map.value} 的门")
        case Some(_) => None
    }
    val goods = catalog.data.shops.flatMap { g =>
      npcs(g.ref) match
        case Some(d) if d.service == MerchantService.Shop => None
        case Some(d) => Some(s"$File：图「${g.map.value}」上的「${g.npc}」在游戏数据里有货单，表里的功能却是${d.service.label}")
        case None    => Some(s"$File：游戏数据里有图「${g.map.value}」上「${g.npc}」的货单，表里没有这个 NPC（改了卖货商店的地图或名字？）")
    }
    (places ++ goods ++ talkTooLong(t) ++ MapTitles.check(File, npcs.titles, catalog)).toList.distinct.sorted

  /**
   * 开场白连「名字：」的行数不超过这种功能的 MerchantService.greetingLines（对话框要给按钮留地方，#1832）。
   * 占位换几行看别的表：{场所介绍} 按 manor.tsv 里这个 NPC 那一列的介绍，{场所规矩} 有限制时另起一行（按 1 行算）。
   */
  private def talkTooLong(t: Tables): Vector[String] =
    t(this).rows.flatMap { d =>
      val lines = talkLines(t, d)
      Option.when(lines > d.service.greetingLines)(
        s"$File：「${d.name}」（图 ${d.map.value}）的开场白连「名字：」占 $lines 行，${d.service.label}的对话框还要放按钮，开场白最多 ${d.service.greetingLines} 行（「\\」换一行）"
      )
    }

  /** 这个 NPC 的开场白连「名字：」最多占几行（占位按 t 里别的表算） */
  def talkLines(t: Tables, d: MerchantDef): Int =
    val intro = ManorParams.venues(t(ManorParams)).collectFirst { case (_, v) if v(ManorParams.npc) == d.name => Greeting.breaksIn(v(ManorParams.intro)) }
    d.greeting.maxLines {
      case TalkSlot.VenueIntro => intro.getOrElse(0)
      case TalkSlot.VenueRules => 1
      case _                   => 0
    }

  /** 站的格子（服务端换表时查能不能走） */
  def landings(t: Tables): List[(String, MapId, mir.core.Cell)] =
    t(this).rows.toList.map(d => (s"$File：「${d.name}」站的格子", d.map, d.at))
