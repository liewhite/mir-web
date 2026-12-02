package mir.tuning

import mir.core.MapId
import mir.data.Catalog
import mir.model.KillerKind
import mir.model.DeathDrop

/**
 * 死亡掉落表 death-drop.tsv（#1573；#1578 用户 12-02 定改成「地图 × 凶手」、带一个默认值）：玩家死了身上东西掉多少。
 * 一行管几张图（或 *）× 几类凶手（或 *），给包裹%、身上%（每件独立判，最多两位小数，存万分之几）。
 * 查的先后：这张图 + 这类凶手 → 这张图 + 凶手 * → 地图 * + 这类凶手 → 默认（地图 *、凶手 *，必须正好一行）。
 * 攻沙巴克参战时死了不掉是场合，Justice.died 判，不在这张表；金币不掉；人机自己死了的掉落在 bots.tsv。
 * titles 是「图名」格子里写了的「图编号 → 图名」，只用来和游戏数据对。
 */
final case class DeathDropTable(
    fallback: DeathDrop,
    rules: Map[(Option[MapId], Option[KillerKind]), DeathDrop],
    titles: Set[(MapId, String)] = Set.empty
):
  /** 玩家死在 map 上、被 k 这一类凶手杀死掉什么 */
  def apply(map: MapId, k: KillerKind): DeathDrop =
    List((Some(map), Some(k)), (Some(map), None), (None, Some(k))).collectFirst(Function.unlift(rules.get)).getOrElse(fallback)

  /** 没单写的图上被 k 杀死掉什么（说明文字用） */
  def elsewhere(k: KillerKind): DeathDrop = rules.getOrElse((None, Some(k)), fallback)

  /** 地图 → 图名（表里写了图名的；说明文字用） */
  def title(m: MapId): String = titles.collectFirst { case (`m`, t) => t }.getOrElse(m.value)

  /** 默认之外单写的地图（说明文字用）：地图 → 单写的凶手类别（None = 凶手 *）和掉法 */
  def special: Map[MapId, Map[Option[KillerKind], DeathDrop]] =
    rules.toList.collect { case ((Some(m), k), d) => (m, k, d) }.groupBy(_._1).view.mapValues(_.map(x => x._2 -> x._3).toMap).toMap

object DeathDropTable extends TableOf[DeathDropTable]:
  val File = "death-drop.tsv"

  override def verify(t: Tables, catalog: mir.data.Catalog): List[String] = check(t.deathDrops, t.maps, catalog)
  private val MapCol    = "地图"
  private val TitleCol  = "图名"
  private val KillerCol = "凶手"
  private val BagCol    = "包裹%"
  private val WornCol   = "身上%"
  private val Columns   = Vector(MapCol, TitleCol, KillerCol, BagCol, WornCol)
  /** 地图列、凶手列写它表示「全部（没单写的）」 */
  val Any = "*"

  private def words(cell: String): List[String] = cell.split("\\s+").toList.filter(_.nonEmpty)

  /** 格子：单独一个 *（None），或空格分开、不重复、不夹 * 的几项 */
  private def keys[A](row: Sheet.Row, col: String)(read: String => Either[String, A]): Either[String, List[Option[A]]] = words(row(col)) match
    case Nil                                => Left(s"$File 第 ${row.line} 行：「$col」是空的")
    case List(Any)                          => Right(List(None))
    case ws if ws.contains(Any)             => Left(s"$File 第 ${row.line} 行「$col」：* 要单独写，不能和别的写在一起")
    case ws if ws.distinct.size < ws.size   => Left(s"$File 第 ${row.line} 行「$col」：同一项写了两次")
    case ws => ws.foldLeft[Either[String, List[Option[A]]]](Right(Nil))((acc, w) => acc.flatMap(xs => read(w).map(a => xs :+ Some(a))))

  private val byLabel = KillerKind.values.map(k => k.label -> k).toMap
  private def killer(row: Sheet.Row)(w: String): Either[String, KillerKind] =
    byLabel.get(w).toRight(s"$File 第 ${row.line} 行「$KillerCol」：「$w」要是 * 或 ${KillerKind.values.map(_.label).mkString("、")}")

  /** 图名格：空着不查；填了就要和地图格一一对应（* 行不填） */
  private def titles(row: Sheet.Row, maps: List[Option[MapId]]): Either[String, List[(MapId, String)]] = (maps.flatten, words(row(TitleCol))) match
    case (_, Nil)                                    => Right(Nil)
    case (Nil, _)                                    => Left(s"$File 第 ${row.line} 行「$TitleCol」：地图写 * 的行不填图名")
    case (ids, ts) if ts.size == ids.size            => Right(ids.zip(ts))
    case (ids, ts) => Left(s"$File 第 ${row.line} 行「$TitleCol」：写了 ${ts.size} 个图名，地图有 ${ids.size} 张（要一一对应、空格分开）")

  def decode(s: Sheet): Either[List[String], DeathDropTable] =
    val r = Reader()
    if s.dataColumns != Columns then
      r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    val parsed = s.rows.flatMap { row =>
      val got = for
        maps  <- keys(row, MapCol)(w => Right(MapId(w)))
        names <- titles(row, maps)
        kinds <- keys(row, KillerCol)(killer(row))
        bag   <- Sheet.hundredths(row, File, BagCol, 0, 100)
        worn  <- Sheet.hundredths(row, File, WornCol, 0, 100)
      yield (for m <- maps; k <- kinds yield ((m, k), row.line, DeathDrop(bag, worn)), names)
      got.fold(e => { r.fail(e); Nil }, List(_))
    }
    val cells = parsed.flatMap(_._1)
    cells.groupBy(_._1).toList.collect { case ((m, k), xs) if xs.size > 1 =>
      r.fail(s"$File：地图 ${m.fold(Any)(_.value)} × 凶手 ${k.fold(Any)(_.label)} 写了 ${xs.size} 次（第 ${xs.map(_._2).distinct.mkString("、")} 行）")
    }
    val default = cells.collect { case ((None, None), _, d) => d }
    // 默认值写了两行已在上面按重复报了
    if default.isEmpty then r.fail(s"$File：要有一行默认值（地图 *、凶手 *），现在没有")
    r.result(DeathDropTable(
      default.head,
      cells.collect { case (key, _, d) if key != (None, None) => key -> d }.toMap,
      parsed.flatMap(_._2).toSet
    ))

  /**
   * 和游戏数据对：写的图在游戏数据里有、图名对得上；试炼房（TRIAL）和竞技场（FIGHT 且地图表里不是整张安全区，能打人的）
   * 每类凶手都要单写到这张图（#1581：这两类图死了掉不掉是特意定的，不许悄悄落到默认值上，如新加一间试炼房忘了写）。
   */
  def check(t: DeathDropTable, maps: MapTable, catalog: Catalog): List[String] =
    val unknown = t.rules.keys.flatMap(_._1).toList.distinct.filter(m => catalog.map(m).isEmpty).map(m => s"$File：游戏数据里没有地图「${m.value}」")
    val special = catalog.data.maps.filter(d =>
      d.has(mir.data.MapFlag.Trial) || (d.has(mir.data.MapFlag.Fight) && !maps.safeArea(d.id).contains(SafeArea.Whole))
    )
    val unwritten = special.toList.flatMap { d =>
      val left = KillerKind.values.toList.filterNot(k => t.rules.contains((Some(d.id), None)) || t.rules.contains((Some(d.id), Some(k))))
      Option.when(left.nonEmpty)(
        s"$File：「${d.title}」（${d.id.value}）是试炼房或竞技场，要单写一行（凶手写 * 或把 ${left.map(_.label).mkString("、")} 都写上）"
      )
    }
    (unknown ++ MapTitles.check(File, t.titles, catalog) ++ unwritten).sorted
