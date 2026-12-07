package mir.tuning

import mir.core.{Cell, Exp, MapId}
import mir.data.Catalog
import mir.model.Job

/** 人机什么时候喝药（bot-ranks.tsv「喝药」）：照 bot-tactics.tsv 的门槛（血少于一半等），或不满血、不满蓝就喝（卧龙山庄，用户 12-02 #1570） */
enum BotThirst(val label: String):
  case Tactics extends BotThirst("照打法表")
  case Full    extends BotThirst("不满就喝")

/** 包裹里带几个（不会掉）：药（sun 是太阳水，#1707），道士再带护身符和红绿药粉（次数）；是哪种物品在 bot-tactics.tsv 的 hpPotion 等 */
final case class BotSupplies(hpPotions: Int, mpPotions: Int, urgent: Int, sun: Int, talisman: Int, greyPowder: Int, yellowPowder: Int)

/** 走一步、跑一次（两格）的时长（毫秒）；人机档表里空着就照玩家（pace.tsv） */
final case class BotGait(walkMs: Int, runMs: Int)

/**
 * 一档人机（人机档表 bot-ranks.tsv 的一行，#1626 由 bots.tsv、manor-ranks.tsv 合并）：
 * - key 名号（站点表、爆率表、试炼房表按它认）；nameTemplate 头顶的名字，「{职业}」「{职}」换成职业名、职业的第一个字；
 * - jobs 一组几个人、各什么职业（试炼房的对手一档只一个职业，#1658）；level 等级，空 = 由场合定（试炼房和挑战者同级，用户 12-01 #1519）；
 * - exp 打死给的经验（实际拿到的，不乘倍率）；wornDropPerTenThousand 身上每件装备掉率（万分之几；另掉的在 bot-drops.tsv）；
 * - outfit 穿哪套（bot-outfits.tsv 的套装）；supplies 带的药符；thirst 喝药方式；style 打法风格（bot-tactics.tsv 的哪一列，#1707）；refillMs 站点上一组死了多久补齐（空 = 不补）；
 * - scalePct 画面放大（百分数）；gait 走跑快慢（空 = 照玩家）；watched 列进 boss 现状和死亡、补齐日志（#1620）；
 * - unpushable 野蛮冲撞、抗拒火环推不动（#1652，判断在 world.Shove）。
 */
final case class BotRank(
    key: String,
    nameTemplate: String,
    jobs: List[Job],
    level: Option[Int],
    exp: Exp,
    wornDropPerTenThousand: Int,
    outfit: String,
    supplies: BotSupplies,
    thirst: BotThirst,
    style: String,
    refillMs: Option[Long],
    scalePct: Int,
    gait: Option[BotGait],
    watched: Boolean,
    unpushable: Boolean
):
  /** 这一档的叫法（boss 现状里一组的标题）：名字里没有职业的就是名字（「卧龙庄主」），有的用名号（「星王长老」） */
  def title: String = if nameTemplate.contains(BotRank.JobWord) || nameTemplate.contains(BotRank.JobChar) then key else nameTemplate

  /** 这档里这个职业的人头顶的名字 */
  def nameOf(job: Job): String =
    nameTemplate.replace(BotRank.JobWord, job.label).replace(BotRank.JobChar, job.label.take(1))

object BotRank:
  /** 名字模板里换成职业名、职业第一个字的写法 */
  val JobWord = "{职业}"
  val JobChar = "{职}"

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
  private val HpCol     = "回血药"
  private val MpCol     = "回魔药"
  private val UrgentCol = "急救药"
  private val SunCol    = "太阳水"
  private val TalismanCol = "护身符"
  private val GreyCol   = "绿毒药粉"
  private val YellowCol = "红毒药粉"
  private val ThirstCol = "喝药"
  private val StyleCol  = "风格"
  private val RefillCol = "补齐分钟"
  private val ScaleCol  = "放大倍数"
  private val WalkCol   = "走一步毫秒"
  private val RunCol    = "跑一次毫秒"
  private val WatchCol  = "boss报告"
  private val FixedCol  = "推不动"
  private val Yes       = "是"
  val Columns: Vector[String] = Vector(
    KeyCol, NameCol, JobsCol, LevelCol, ExpCol, DropCol, OutfitCol, HpCol, MpCol, UrgentCol, SunCol, TalismanCol, GreyCol, YellowCol,
    ThirstCol, StyleCol, RefillCol, ScaleCol, WalkCol, RunCol, WatchCol, FixedCol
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
      List(KeyCol, NameCol, OutfitCol).filter(row(_).isEmpty).foreach(c => r.fail(s"$at：「$c」不能空着"))
      List(WatchCol, FixedCol).filterNot(c => Set("", Yes)(row(c))).foreach(c => r.fail(s"$at：$c 要么空着、要么写「$Yes」，现在是「${row(c)}」"))
      val words = row(JobsCol).split("\\s+").toList.filter(_.nonEmpty)
      val jobs  = words.flatMap { w =>
        val j = Job.values.find(_.label == w)
        if j.isEmpty then r.fail(s"$at「$JobsCol」：不认识的职业「$w」（只有${Job.values.map(_.label).mkString("、")}，空格分开）")
        j
      }
      if words.isEmpty then r.fail(s"$at「$JobsCol」：至少写一个职业")
      if jobs.distinct.size != jobs.size then r.fail(s"$at「$JobsCol」：职业写重了")
      val thirst = BotThirst.values.find(_.label == row(ThirstCol))
      if thirst.isEmpty then r.fail(s"$at「$ThirstCol」：要写${BotThirst.values.map(t => s"「${t.label}」").mkString("或")}，现在是「${row(ThirstCol)}」")
      val gait = (row(WalkCol).isEmpty, row(RunCol).isEmpty) match
        case (true, true)   => None
        case (false, false) => Some(BotGait(int(row, WalkCol, 100, 5000).toInt, int(row, RunCol, 100, 5000).toInt))
        case _ =>
          r.fail(s"$at：「$WalkCol」「$RunCol」要么都写、要么都空着（照玩家）")
          None
      BotRank(
        key = row(KeyCol),
        nameTemplate = row(NameCol),
        jobs = jobs,
        level = opt(row, LevelCol)(int(row, LevelCol, 1, 1000).toInt),
        exp = Exp(int(row, ExpCol, 0, 2_000_000_000L)),
        wornDropPerTenThousand = r.take(Sheet.hundredths(row, File, DropCol, 0, 100), 0),
        outfit = row(OutfitCol),
        supplies = BotSupplies(
          int(row, HpCol, 0, 100_000).toInt, int(row, MpCol, 0, 100_000).toInt, int(row, UrgentCol, 0, 100_000).toInt,
          opt(row, SunCol)(int(row, SunCol, 0, 100_000).toInt).getOrElse(0),
          int(row, TalismanCol, 0, 100_000).toInt, int(row, GreyCol, 0, 100_000).toInt, int(row, YellowCol, 0, 100_000).toInt
        ),
        thirst = thirst.getOrElse(BotThirst.Tactics),
        style = Option(row(StyleCol)).filter(_.nonEmpty).getOrElse(BotParams.Standard),
        refillMs = opt(row, RefillCol)(int(row, RefillCol, 1, 100_000) * MinuteMs),
        scalePct = r.take(Sheet.hundredths(row, File, ScaleCol, 0.5, 3), 1),
        gait = gait,
        watched = row(WatchCol) == Yes,
        unpushable = row(FixedCol) == Yes
      )
    }
    if rows.isEmpty then r.fail(s"$File：至少要写一行")
    r.result(BotRankTable(rows))

  /** 每档「一组」里的职业在它那套装备（bot-outfits.tsv）里都写了；「风格」是 bot-tactics.tsv 里有的一列（#1707） */
  override def verify(t: Tables, catalog: Catalog): List[String] =
    val outfits = t.botOutfits
    val styles  = t.botTactics.names
    t(this).rows.toList.flatMap { rk =>
      rk.jobs.filterNot(outfits.jobs(rk.outfit)).map(j => s"$File：${rk.key}的套装「${rk.outfit}」在 ${BotOutfitTable.File} 里没有${j.label}的") ++
        Option.when(!styles.contains(rk.style))(s"$File：${rk.key}的风格「${rk.style}」${BotParams.File} 里没有这一列（有 ${styles.mkString("、")}）")
    }

/**
 * 人机站点（bot-spots.tsv 一行，#1626 由 manor-spots.tsv 改成各图通用）：哪张图、哪档、中心、范围（警戒和地盘）、放几组；
 * route 是巡逻路线：空着就守着中心，写了就从中心出发沿这些点来回走、沿途打人。
 */
final case class BotSpot(map: MapId, title: String, rank: String, at: Cell, range: Int, groups: Int, route: List[Cell]):
  /** 来回走的一圈：中心 → 路线各点 → 原路折回（不重复两头）；守点的只有中心 */
  def loop: Vector[Cell] =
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
  val Columns: Vector[String] = Vector(MapCol, TitleCol, RankCol, XCol, YCol, RangeCol, CountCol, RouteCol)

  def decode(s: Sheet): Either[List[String], BotSpotTable] =
    val r = Reader()
    if s.dataColumns != Columns then r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    def int(row: Sheet.Row, col: String, lo: Long, hi: Long): Int = r.take(Sheet.int(row, File, col, lo, hi), lo).toInt
    val rows = s.rows.map { row =>
      List(MapCol, RankCol).filter(row(_).isEmpty).foreach(c => r.fail(s"$File 第 ${row.line} 行：「$c」不能空着"))
      val route = row(RouteCol).split("\\s+").toList.filter(_.nonEmpty).flatMap(raw => r.take(KeyValueSchema.cellText(File, row, RouteCol, raw).map(Some(_)), None))
      row.line -> BotSpot(
        MapId(row(MapCol)), row(TitleCol), row(RankCol), Cell(int(row, XCol, 0, 10_000), int(row, YCol, 0, 10_000)),
        int(row, RangeCol, 1, 100), int(row, CountCol, 1, 50), route
      )
    }
    // 地图 + 名号 + 坐标认一个站点（换表时按它对上在场的组）：两行一样会被当成同一个站点，组数要写在一行里（#1591）
    rows.groupBy((_, sp) => (sp.map, sp.rank, sp.at)).collect {
      case ((m, k, at), xs) if xs.size > 1 =>
        r.fail(s"$File：${m.value} $k ${at.x},${at.y} 写了 ${xs.size} 行（第 ${xs.map(_._1).sorted.mkString("、")} 行），同一个站点放几组写在「$CountCol」列")
    }
    r.result(BotSpotTable(rows.map(_._2)))

  /** 一份表里人机要能走的格子（说明，图，格）：各站点的中心和路线（人机刷在中心一带、沿路线走）；地形由服务端换表时查 */
  def landings(t: Tables): List[(String, MapId, Cell)] =
    t(this).rows.toList.flatMap(sp => (sp.at :: sp.route).map(c => (s"$File：${sp.title}${sp.rank}的站点", sp.map, c)))

  /** 图在游戏数据里、图名对得上、坐标在图内；名号在 bot-ranks.tsv 里，而且写了等级（站点上的人机按表里的等级刷） */
  override def verify(t: Tables, catalog: Catalog): List[String] =
    val ranks = t(BotRankTable)
    val spots = t(this).rows
    val maps = spots.flatMap { sp =>
      catalog.map(sp.map) match
        case None => List(s"$File：游戏数据里没有地图「${sp.map.value}」")
        case Some(m) =>
          (sp.at :: sp.route).filter(c => c.x >= m.width || c.y >= m.height)
            .map(c => s"$File：${sp.rank} ${c.x},${c.y} 超出 ${m.id.value}（${m.width}×${m.height}）")
    }
    val titles = MapTitles.check(File, spots.map(sp => sp.map -> sp.title).toSet, catalog)
    val known = spots.map(_.rank).distinct.flatMap { k =>
      ranks(k) match
        case None                       => List(s"$File：名号「$k」${BotRankTable.File} 里没有")
        case Some(rk) if rk.level.isEmpty => List(s"$File：${k}放在站点上要在 ${BotRankTable.File} 写等级")
        case _                          => Nil
    }
    (maps ++ titles ++ known).toList.distinct
