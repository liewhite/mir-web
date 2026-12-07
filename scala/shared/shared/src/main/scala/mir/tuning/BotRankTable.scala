package mir.tuning

import mir.core.{Cell, Exp, MapId}
import mir.data.Catalog
import mir.model.Job

/**
 * 一组里的一个人：职业是 options 里的一个。只有一个就是定了的；几个（表里写「战士|法师|道士」）= 站点上每次刷出、补齐都重新随机挑
 * （#1722 强盗，用户 12-07 16:28 定职业随机）；试炼房、雇佣、悬赏由玩家挑（#1743）。
 */
final case class BotSeat(options: List[Job])

/** 走一步、跑一次（两格）的时长（毫秒）；人机档表里空着就照玩家（pace.tsv） */
final case class BotGait(walkMs: Int, runMs: Int)

/**
 * 一档人机（人机档表 bot-ranks.tsv 的一行，#1626 由 bots.tsv、manor-ranks.tsv 合并）：
 * - key 名号（站点表、爆率表、试炼房表按它认）；nameTemplate 头顶的名字，「{职业}」「{职}」换成职业名、职业的第一个字；
 * - seats 一组几个人、各什么职业（一个人可以是几个职业里随机挑，#1722；试炼房、雇佣、悬赏的档一个人三个职业任玩家挑，#1743）；level 等级，空 = 由场合定（试炼房和挑战者同级，用户 12-01 #1519）；
 * - exp 打死给的经验（实际拿到的，不乘倍率）；wornDropPerTenThousand 身上每件装备掉率（万分之几；另掉的在 bot-drops.tsv）；两格空着 = 不给
 *   （雇佣兵的档要空着：有主人的死了谁也不给，#1743）；
 * - outfit 穿哪套（bot-outfits.tsv 的套装）；supplies 带 bot-supplies.tsv 的哪一包（空 = 不带，#1743）；style 打法风格（bot-tactics.tsv 的哪一列，#1707）；
 *   camp 阵营（camps.tsv 的名字，#1743；有主人的不看它，跟主人站一边）；
 * - scalePct 画面放大（百分数）；gait 走跑快慢（空 = 照玩家）；watched 列进 boss 现状和死亡、补齐日志（#1620）；
 * - unpushable 野蛮冲撞、抗拒火环推不动（#1652，判断在 world.Shove）。
 */
final case class BotRank(
    key: String,
    nameTemplate: String,
    seats: List[BotSeat],
    level: Option[Int],
    exp: Option[Exp],
    wornDropPerTenThousand: Option[Int],
    outfit: String,
    supplies: Option[String],
    style: String,
    camp: String,
    scalePct: Int,
    gait: Option[BotGait],
    watched: Boolean,
    unpushable: Boolean
):
  /** 这一档可能出现的职业（按先后、不重复）：各位定了的和随机备选的 */
  def jobs: List[Job] = seats.flatMap(_.options).distinct

  /** 一个人、三个职业都能当（试炼房、雇佣、悬赏的档：职业由玩家挑，#1743） */
  def pickable: Boolean = seats match
    case List(BotSeat(opts)) => opts.toSet == Job.values.toSet
    case _                   => false

  /** 写没写死了给的东西（经验、身上装备掉率两格；#1743：雇佣兵的档要都空着，别的档都要写） */
  def spoils: Option[Boolean] = (exp, wornDropPerTenThousand) match
    case (Some(_), Some(_)) => Some(true)
    case (None, None)       => Some(false)
    case _                  => None

  /** 这一档的叫法（boss 现状里一组的标题）：名字里没有职业的就是名字（「卧龙庄主」），有的用名号（「星王长老」） */
  def title: String = if nameTemplate.contains(BotRank.JobWord) || nameTemplate.contains(BotRank.JobChar) then key else nameTemplate

  /** 这档里这个职业的人头顶的名字 */
  def nameOf(job: Job): String =
    nameTemplate.replace(BotRank.JobWord, job.label).replace(BotRank.JobChar, job.label.take(1))

object BotRank:
  /** 名字模板里换成职业名、职业第一个字的写法 */
  val JobWord = "{职业}"
  val JobChar = "{职}"
  /** 「一组」里一个人的几个备选职业用它隔开（每次刷出随机挑一个，#1722） */
  val Either = "|"

/** 人机档表 bot-ranks.tsv：一档一行（名号不重复）。 */
final case class BotRankTable(rows: Vector[BotRank]):
  def apply(key: String): Option[BotRank] = rows.find(_.key == key)

object BotRankTable extends TableOf[BotRankTable]:
  val File = "bot-ranks.tsv"
  private val KeyCol    = "名号"
  private val NameCol   = "名字"
  private val JobsCol   = "一组"
  private val LevelCol  = "等级"
  private val ExpCol    = "经验"
  private val DropCol   = "每件装备掉率%"
  private val OutfitCol = "套装"
  private val SupplyCol = "补给"
  private val StyleCol  = "风格"
  private val CampCol   = "阵营"
  private val ScaleCol  = "放大倍数"
  private val WalkCol   = "走一步毫秒"
  private val RunCol    = "跑一次毫秒"
  private val WatchCol  = "boss报告"
  private val FixedCol  = "推不动"
  private val Yes       = "是"
  val Columns: Vector[String] = Vector(
    KeyCol, NameCol, JobsCol, LevelCol, ExpCol, DropCol, OutfitCol, SupplyCol, StyleCol, CampCol, ScaleCol, WalkCol, RunCol, WatchCol, FixedCol
  )

  /** 一分钟的毫秒数（表里写分钟） */
  val MinuteMs: Long = 60_000L

  def decode(s: Sheet): Either[List[String], BotRankTable] =
    val r = Reader()
    if s.dataColumns != Columns then r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    s.rows.groupBy(_(KeyCol)).collect { case (k, rows) if rows.size > 1 => r.fail(s"$File：名号 $k 写了 ${rows.size} 行（第 ${rows.map(_.line).mkString("、")} 行）") }
    def int(row: Sheet.Row, col: String, lo: Long, hi: Long): Long = r.take(Sheet.int(row, File, col, lo, hi), lo)
    def opt[A](row: Sheet.Row, col: String)(read: => A): Option[A] = Option.when(row(col).nonEmpty)(read)
    val rows = s.rows.map { row =>
      val at = s"$File 第 ${row.line} 行"
      List(KeyCol, NameCol, OutfitCol, CampCol).filter(row(_).isEmpty).foreach(c => r.fail(s"$at：「$c」不能空着"))
      List(WatchCol, FixedCol).filterNot(c => Set("", Yes)(row(c))).foreach(c => r.fail(s"$at：$c 要么空着、要么写「$Yes」，现在是「${row(c)}」"))
      val words = row(JobsCol).split("\\s+").toList.filter(_.nonEmpty)
      val seats = words.map { w =>
        val opts = w.split(java.util.regex.Pattern.quote(BotRank.Either), -1).toList.flatMap { o =>
          val j = Job.values.find(_.label == o)
          if j.isEmpty then r.fail(s"$at「$JobsCol」：不认识的职业「$o」（只有${Job.values.map(_.label).mkString("、")}，一个人一个词、空格分开，随机职业写「战士${BotRank.Either}法师」）")
          j
        }
        if opts.distinct.size != opts.size then r.fail(s"$at「$JobsCol」：「$w」里职业写重了")
        BotSeat(opts)
      }
      if words.isEmpty then r.fail(s"$at「$JobsCol」：至少写一个职业")
      val fixed = seats.collect { case BotSeat(List(j)) => j }
      if fixed.distinct.size != fixed.size then r.fail(s"$at「$JobsCol」：职业写重了")
      val gait = (row(WalkCol).isEmpty, row(RunCol).isEmpty) match
        case (true, true)   => None
        case (false, false) => Some(BotGait(int(row, WalkCol, 100, 5000).toInt, int(row, RunCol, 100, 5000).toInt))
        case _ =>
          r.fail(s"$at：「$WalkCol」「$RunCol」要么都写、要么都空着（照玩家）")
          None
      val rk = BotRank(
        key = row(KeyCol),
        nameTemplate = row(NameCol),
        seats = seats,
        level = opt(row, LevelCol)(int(row, LevelCol, 1, 1000).toInt),
        exp = opt(row, ExpCol)(Exp(int(row, ExpCol, 0, 2_000_000_000L))),
        wornDropPerTenThousand = opt(row, DropCol)(r.take(Sheet.hundredths(row, File, DropCol, 0, 100), 0)),
        outfit = row(OutfitCol),
        supplies = opt(row, SupplyCol)(row(SupplyCol)),
        style = Option(row(StyleCol)).filter(_.nonEmpty).getOrElse(BotParams.Standard),
        camp = row(CampCol),
        scalePct = r.take(Sheet.hundredths(row, File, ScaleCol, 0.5, 3), 1),
        gait = gait,
        watched = row(WatchCol) == Yes,
        unpushable = row(FixedCol) == Yes
      )
      if rk.spoils.isEmpty then r.fail(s"$at：「$ExpCol」「$DropCol」要么都写、要么都空着（雇佣兵）")
      rk
    }
    if rows.isEmpty then r.fail(s"$File：至少要写一行")
    r.result(BotRankTable(rows))

  /** 每档「一组」里的职业在它那套装备（bot-outfits.tsv）里都写了；「风格」是 bot-tactics.tsv 里有的一列（#1707）；「补给」是 bot-supplies.tsv 里有的一包、「阵营」是 camps.tsv 里有的（#1743） */
  override def verify(t: Tables, catalog: Catalog): List[String] =
    val outfits = t.botOutfits
    val styles  = t.botTactics.names
    val packs   = t.botSupplies.packs
    t(this).rows.toList.flatMap { rk =>
      rk.jobs.filterNot(outfits.jobs(rk.outfit)).map(j => s"$File：${rk.key}的套装「${rk.outfit}」在 ${BotOutfitTable.File} 里没有${j.label}的") ++
        Option.when(!styles.contains(rk.style))(s"$File：${rk.key}的风格「${rk.style}」${BotParams.File} 里没有这一列（有 ${styles.mkString("、")}）") ++
        rk.supplies.filterNot(packs.contains).map(p => s"$File：${rk.key}的补给「$p」${BotSupplyTable.File} 里没有这一包") ++
        Option.when(!t.camps.has(rk.camp))(s"$File：${rk.key}的阵营「${rk.camp}」${CampTable.File} 里没有")
    }

  /**
   * 引用一档的玩法对这档的要求（#1743），where 写在前面说是哪一格：
   *  - level：Some(true) 要写等级、Some(false) 要空着（试炼房和挑战者同级）；
   *  - pickable：一个人三个职业都能当（职业由玩家挑）；
   *  - spoils：死了给不给东西（true 经验和掉率要写，false 要空着——有主人的雇佣兵死了谁也不给）。
   */
  def demand(where: String, rk: BotRank, level: Boolean, pickable: Boolean, spoils: Boolean): List[String] =
    Option.when(rk.level.isDefined != level)(s"${where}在 $File 里等级要${if level then "写" else "空着（和挑战者同级）"}").toList ++
      Option.when(pickable && !rk.pickable)(s"${where}在 $File 的「$JobsCol」要写一个人「${Job.values.map(_.label).mkString(BotRank.Either)}」（职业由玩家挑）") ++
      Option.when(!rk.spoils.contains(spoils))(s"${where}在 $File 的「$ExpCol」「$DropCol」要${if spoils then "写（不给写 0）" else "空着（有主人的死了谁也不给）"}")

/**
 * 站点上的组刷在哪、没目标时怎么走（bot-spots.tsv 的 X、Y 和「路线」两格合起来）：
 *  - Hold：刷在 at 附近、守着它；
 *  - Patrol：刷在 at 附近，从 at 出发沿 route 各点来回走（#1626）；
 *  - Roam：游荡（#1722 强盗）：from 写了刷在它附近，空着（X、Y 都空）= 整张图随机落点（安全区外、离真人远，每次刷都重挑）；
 *    之后满图随便挑远处一格走过去，到了再挑。
 * 只有游荡能不写中心：守点、巡逻都围着中心。
 */
enum SpotBeat:
  case Hold(at: Cell)
  case Patrol(at: Cell, route: List[Cell])
  case Roam(from: Option[Cell])

  /** 刷在哪附近（空 = 整图随机落点） */
  def anchor: Option[Cell] = this match
    case Hold(at)      => Some(at)
    case Patrol(at, _) => Some(at)
    case Roam(from)    => from

  /** 表里写了的格子（中心和路线各点），人机要能走 */
  def cells: List[Cell] = this match
    case Patrol(at, route) => at :: route
    case _                 => anchor.toList

/**
 * 站点上一组的补齐（bot-spots.tsv「补齐分钟」「补齐浮动%」，#1743 由档表和打法表挪来）：从死第一个人起过 afterMs、而且没在打人时补回死了的人；
 * 补齐时刻在 afterMs 上下浮动 jitterPct %（死第一个人时掷，0 = 不浮动，#1722）。
 */
final case class BotRefill(afterMs: Long, jitterPct: Int)

/**
 * 人机站点（bot-spots.tsv 一行，#1626 由 manor-spots.tsv 改成各图通用）：哪张图、哪档、刷在哪怎么走（beat）、范围（警戒和地盘）、放几组、
 * 叫帮手的范围（help，#1743 由 bot-tactics.tsv 的 botHelpRange 挪来）、补齐（refill，空 = 不补）。
 */
final case class BotSpot(map: MapId, title: String, rank: String, beat: SpotBeat, range: Int, groups: Int, help: Int, refill: Option[BotRefill])

object BotSpot:
  /** 巡逻来回走的一圈：中心 → 路线各点 → 原路折回（不重复两头） */
  def loop(at: Cell, route: List[Cell]): Vector[Cell] =
    val there = (at :: route).toVector
    there ++ there.reverse.drop(1).dropRight(1)

/** bot-spots.tsv：一行一个站点。 */
final case class BotSpotTable(rows: Vector[BotSpot]):
  def on(m: MapId): Vector[BotSpot] = rows.filter(_.map == m)

object BotSpotTable extends TableOf[BotSpotTable]:
  val File = "bot-spots.tsv"
  private val MapCol   = "地图"
  private val TitleCol = "图名"
  private val RankCol  = "名号"
  private val XCol     = "X"
  private val YCol     = "Y"
  private val RangeCol = "范围"
  private val CountCol = "组数"
  private val RouteCol = "路线"
  private val HelpCol  = "叫帮手"
  private val RefillCol = "补齐分钟"
  private val JitterCol = "补齐浮动%"
  /** 「路线」写这个 = 游荡（#1722） */
  val RoamWord = "游荡"
  val Columns: Vector[String] = Vector(MapCol, TitleCol, RankCol, XCol, YCol, RangeCol, CountCol, RouteCol, HelpCol, RefillCol, JitterCol)

  def decode(s: Sheet): Either[List[String], BotSpotTable] =
    val r = Reader()
    if s.dataColumns != Columns then r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    def int(row: Sheet.Row, col: String, lo: Long, hi: Long): Int = r.take(Sheet.int(row, File, col, lo, hi), lo).toInt
    val rows = s.rows.map { row =>
      val at = s"$File 第 ${row.line} 行"
      List(MapCol, RankCol).filter(row(_).isEmpty).foreach(c => r.fail(s"$at：「$c」不能空着"))
      val center = (row(XCol).isEmpty, row(YCol).isEmpty) match
        case (true, true) => None
        case _            => Some(Cell(int(row, XCol, 0, 10_000), int(row, YCol, 0, 10_000)))
      val beat: Option[SpotBeat] = (row(RouteCol).trim, center) match
        case (RoamWord, from) => Some(SpotBeat.Roam(from))
        case (_, None) =>
          r.fail(s"$at：X、Y 空着（整图随机落点）只能配「路线」写「$RoamWord」")
          None
        case ("", Some(c)) => Some(SpotBeat.Hold(c))
        case (raw, Some(c)) =>
          val route = raw.split("\\s+").toList.flatMap(cell => r.take(KeyValueSchema.cellText(File, row, RouteCol, cell).map(Some(_)), None))
          Some(SpotBeat.Patrol(c, route))
      val refill = Option.when(row(RefillCol).nonEmpty)(
        BotRefill(int(row, RefillCol, 1, 100_000) * BotRankTable.MinuteMs, Option.when(row(JitterCol).nonEmpty)(int(row, JitterCol, 0, 100)).getOrElse(0))
      )
      if refill.isEmpty && row(JitterCol).nonEmpty then r.fail(s"$at：「$RefillCol」空着（不补）时「$JitterCol」也要空着")
      beat.map(b => row.line -> BotSpot(MapId(row(MapCol)), row(TitleCol), row(RankCol), b, int(row, RangeCol, 1, 100), int(row, CountCol, 1, 50), int(row, HelpCol, 0, 50), refill))
    }.flatten
    // 地图 + 名号 + 中心认一个站点（换表时按它对上在场的组；整图随机的中心算「空」）：两行一样会被当成同一个站点，组数要写在一行里（#1591）
    rows.groupBy((_, sp) => (sp.map, sp.rank, sp.beat.anchor)).collect {
      case ((m, k, at), xs) if xs.size > 1 =>
        r.fail(s"$File：${m.value} $k ${BotSpotTable.placeText(at)} 写了 ${xs.size} 行（第 ${xs.map(_._1).sorted.mkString("、")} 行），同一个站点放几组写在「$CountCol」列")
    }
    r.result(BotSpotTable(rows.map(_._2)))

  /** 一份表里人机要能走的格子（说明，图，格）：各站点的中心和路线（人机刷在中心一带、沿路线走）；地形由服务端换表时查 */
  def landings(t: Tables): List[(String, MapId, Cell)] =
    t(this).rows.toList.flatMap(sp => sp.beat.cells.map(c => (s"$File：${sp.title}${sp.rank}的站点", sp.map, c)))

  /** 站点中心的写法（报错、日志用）：「X,Y」或「整图随机」 */
  def placeText(at: Option[Cell]): String = at.fold("整图随机")(c => s"${c.x},${c.y}")

  /** 图在游戏数据里、图名对得上、坐标在图内；名号在 bot-ranks.tsv 里，而且写了等级（站点上的人机按表里的等级刷） */
  override def verify(t: Tables, catalog: Catalog): List[String] =
    val ranks = t(BotRankTable)
    val spots = t(this).rows
    val maps = spots.flatMap { sp =>
      catalog.map(sp.map) match
        case None => List(s"$File：游戏数据里没有地图「${sp.map.value}」")
        case Some(m) =>
          sp.beat.cells.filter(c => c.x >= m.width || c.y >= m.height)
            .map(c => s"$File：${sp.rank} ${c.x},${c.y} 超出 ${m.id.value}（${m.width}×${m.height}）")
    }
    val titles = MapTitles.check(File, spots.map(sp => sp.map -> sp.title).toSet, catalog)
    val known = spots.map(_.rank).distinct.flatMap { k =>
      ranks(k) match
        case None                       => List(s"$File：名号「$k」${BotRankTable.File} 里没有")
        case Some(rk)                   => BotRankTable.demand(s"$File：名号「$k」", rk, level = true, pickable = false, spoils = true)
    }
    (maps ++ titles ++ known).toList.distinct
