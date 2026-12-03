package mir.tuning

import mir.core.{Cell, Exp, ItemName, MapId}
import mir.data.{Catalog, DrugRule, ItemKind}
import mir.model.Job

/**
 * 卧龙山庄（#1570，用户 12-02 定，简化版：去掉挖尸体收费）的规矩：键值表 manor.tsv（读法见 KeyValueSchema）。
 * 开关和放行账号、哪张图、入口、门票、进门等级、图里的规矩（随机传送、诱惑宝宝、许喝的药）、人机带的药量、火龙珠是哪件物品。
 * 各档人机在 manor-ranks.tsv、穿什么在 manor-outfits.tsv、站哪在 manor-spots.tsv。规则在 mir.rules.ManorRules、mir.world.Manor。
 * 规则代码现查 `Tuning.current(ManorParams)(ManorParams.键)`，换表即生效。
 */
object ManorParams extends KeyValueSchema("manor.tsv"):
  /** 开着谁都能进（够等级、交门票）；关着只有 testers 里的账号能进 */
  val open      = flag("manorOpen")
  /** 关着时放行的账号（账号名，不是角色名） */
  val testers   = names("manorTesters", 0)
  val map       = word("manorMap")
  val entry     = cell("manorEntry")
  val fee       = long("manorFee", 0, 2_000_000_000L)
  val minLevel  = int("manorMinLevel", 1, 1000)
  /** 图里许不许随机传送（随机卷、卷包、挂机自动随机、瞬息移动） */
  val randomMove = flag("manorRandomMove")
  /** 诱惑来的宝宝许不许进：0 进图时寄存在身上（出来到下一张图放回），图里也不能放诱惑之光 */
  val tamedPets = flag("manorTamedPets")
  val drugs     = choice("manorDrugs", DrugRule.values.toSeq, _.label)
  /** 人机包裹里每种药、符、药粉带多少（喝不完，等于无限） */
  val supplyStock = int("manorSupplyStock", 1, 1_000_000)
  /** 一个人机挨打，身边这么多格内的人机一起记仇（#1591） */
  val helpRange = int("manorHelpRange", 1, 50)
  /** 火龙珠是哪件物品（要在物品表里、类别是「经验 N」） */
  val fireOrb   = word("manorFireOrb")

  def mapId(v: Values): MapId = MapId(v(map))

  /** 一份表里山庄要能走的格子（说明，图，格）：入口和各站点中心（人机刷在那一带、没目标回那里）；地形由服务端换表时查（#1591） */
  def landings(t: Tables): List[(String, MapId, Cell)] =
    val m = mapId(t(this))
    (s"$file：manorEntry", m, t(this)(entry)) ::
      t(ManorSpotTable).rows.toList.map(sp => (s"${ManorSpotTable.File}：${sp.rank}的站点", m, sp.at))

  override def verify(t: Tables, catalog: Catalog): List[String] =
    val v = t(this)
    val mapErrs = catalog.map(mapId(v)) match
      case None    => List(s"$file：manorMap「${v(map)}」游戏数据里没有这张图")
      case Some(m) => Option.when(v(entry).x >= m.width || v(entry).y >= m.height)(s"$file：manorEntry ${v(entry).x},${v(entry).y} 超出 ${m.id.value}（${m.width}×${m.height}）").toList
    val orbErrs = t.items.item(ItemName(v(fireOrb))) match
      case None                                    => List(s"$file：manorFireOrb「${v(fireOrb)}」物品表里没有")
      case Some(d) if !d.kind.isInstanceOf[ItemKind.ExpOrb] => List(s"$file：manorFireOrb「${v(fireOrb)}」类别要是「经验 N」")
      case Some(_)                                 => Nil
    mapErrs ++ orbErrs

  /**
   * 线上换表不许改 manorMap（#1591）：旧图上的人机组不会撤、新图会照站点再刷一份，站点坐标也是对着旧图挑的。
   * 要换图发版重启（开服按新表放）。
   */
  override def swapErrors(current: Tables, next: Tables): List[String] =
    val (was, now) = (current(this)(map), next(this)(map))
    Option.when(was != now)(s"$file：manorMap 不能不重启地换（「$was」改成「$now」）：旧图上的人机不会撤，要换图请发版").toList

/**
 * 卧龙山庄的一档人机（manor-ranks.tsv 一行）：key 名号（护卫、将军……，别的两张表按它认）；name 头顶的名字（一组几个职业的再加「【战】」这类）；
 * 等级、打死给的经验（实际拿到的，不再乘倍率）、身上每件装备掉率和火龙珠掉率（万分之几）、火龙珠必掉几颗、一组死了多久补齐（毫秒）、
 * 画面放大倍数和走跑快慢（用户 12-02 23:50：越往里越大越快，玩家遛不动）。
 */
final case class ManorRank(
    key: String,
    name: String,
    level: Int,
    exp: Exp,
    wornDropPerTenThousand: Int,
    orbPerTenThousand: Int,
    orbsSure: Int,
    refillMs: Long,
    /** 画面放大（百分数，100 = 原大）：只改客户端画法，不改占格 */
    scalePct: Int,
    /** 走一步、跑一次（两格）的时长（毫秒），玩家是 pace.tsv 的 walkMs、runMs */
    walkMs: Int,
    runMs: Int,
    /** 列进 boss 现状和死亡、补齐日志（#1620，只管看得到） */
    watched: Boolean
)

/** manor-ranks.tsv：一档一行（名号不重复）。 */
final case class ManorRankTable(rows: Vector[ManorRank]):
  def apply(key: String): Option[ManorRank] = rows.find(_.key == key)

object ManorRankTable extends TableOf[ManorRankTable]:
  val File = "manor-ranks.tsv"
  private val KeyCol    = "名号"
  private val NameCol   = "名字"
  private val LevelCol  = "等级"
  private val ExpCol    = "经验"
  private val DropCol   = "每件装备掉率%"
  private val OrbCol    = "火龙珠掉率%"
  private val SureCol   = "火龙珠必掉"
  private val RefillCol = "补齐分钟"
  private val ScaleCol  = "放大倍数"
  private val WalkCol   = "走一步毫秒"
  private val RunCol    = "跑一次毫秒"
  private val WatchCol  = "boss报告"
  private val Yes       = "是"
  val Columns: Vector[String] = Vector(KeyCol, NameCol, LevelCol, ExpCol, DropCol, OrbCol, SureCol, RefillCol, ScaleCol, WalkCol, RunCol, WatchCol)

  def decode(s: Sheet): Either[List[String], ManorRankTable] =
    val r = Reader()
    if s.dataColumns != Columns then r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    s.rows.groupBy(_(KeyCol)).collect { case (k, rows) if rows.size > 1 => r.fail(s"$File：名号 $k 写了 ${rows.size} 行（第 ${rows.map(_.line).mkString("、")} 行）") }
    def int(row: Sheet.Row, col: String, lo: Long, hi: Long): Long = r.take(Sheet.int(row, File, col, lo, hi), lo)
    val rows = s.rows.map { row =>
      if row(KeyCol).isEmpty || row(NameCol).isEmpty then r.fail(s"$File 第 ${row.line} 行：名号、名字不能空着")
      if !Set("", Yes)(row(WatchCol)) then r.fail(s"$File 第 ${row.line} 行：$WatchCol 要么空着、要么写「$Yes」，现在是「${row(WatchCol)}」")
      ManorRank(
        key = row(KeyCol),
        name = row(NameCol),
        level = int(row, LevelCol, 1, 1000).toInt,
        exp = Exp(int(row, ExpCol, 0, 2_000_000_000L)),
        wornDropPerTenThousand = r.take(Sheet.hundredths(row, File, DropCol, 0, 100), 0),
        orbPerTenThousand = r.take(Sheet.hundredths(row, File, OrbCol, 0, 100), 0),
        orbsSure = int(row, SureCol, 0, 100).toInt,
        refillMs = int(row, RefillCol, 1, 100_000) * ManorRankTable.MinuteMs,
        scalePct = r.take(Sheet.hundredths(row, File, ScaleCol, 0.5, 3), 1),
        walkMs = int(row, WalkCol, 100, 5000).toInt,
        runMs = int(row, RunCol, 100, 5000).toInt,
        watched = row(WatchCol) == Yes
      )
    }
    if rows.isEmpty then r.fail(s"$File：至少要写一行")
    r.result(ManorRankTable(rows))

  /** 一分钟的毫秒数（表里写分钟） */
  val MinuteMs: Long = 60_000L

/** manor-outfits.tsv：名号 × 职业 → 穿什么（列同 bot-outfits.tsv）。一档写了哪几个职业，一组就是这几个人（按战法道排）。 */
final case class ManorOutfitTable(rows: Map[(String, Job), BotOutfit]):
  /** 这一档一组有哪几个职业（战、法、道的顺序） */
  def jobs(rank: String): List[Job] = Job.values.toList.filter(j => rows.contains((rank, j)))
  def apply(rank: String, job: Job): Option[BotOutfit] = rows.get((rank, job))

object ManorOutfitTable extends TableOf[ManorOutfitTable]:
  val File = "manor-outfits.tsv"
  private val RankCol = "名号"
  private val JobCol  = "职业"
  val Columns: Vector[String] = Vector(RankCol, JobCol) ++ BotOutfit.Columns

  def decode(s: Sheet): Either[List[String], ManorOutfitTable] =
    val r = Reader()
    if s.dataColumns != Columns then r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    val rows = s.rows.flatMap { row =>
      val job = Job.values.find(_.label == row(JobCol))
      if job.isEmpty then r.fail(s"$File 第 ${row.line} 行：不认识的职业「${row(JobCol)}」（只有${Job.values.map(_.label).mkString("、")}）")
      val outfit = BotOutfit.read(row, File, r)
      job.map(j => (row(RankCol), j, row.line, outfit))
    }
    rows.groupBy(x => (x._1, x._2)).collect {
      case ((k, j), xs) if xs.size > 1 => r.fail(s"$File：$k${j.label} 写了 ${xs.size} 行（第 ${xs.map(_._3).mkString("、")} 行）")
    }
    r.result(ManorOutfitTable(rows.map(x => (x._1, x._2) -> x._4).toMap))

/** 一个站点：哪档、中心、范围（地盘：没目标回这里，只打范围里的人，追出去就回来）、放几组。 */
final case class ManorSpot(rank: String, at: Cell, range: Int, groups: Int)

/** manor-spots.tsv：一行一个站点。 */
final case class ManorSpotTable(rows: Vector[ManorSpot])

object ManorSpotTable extends TableOf[ManorSpotTable]:
  val File = "manor-spots.tsv"
  private val RankCol  = "名号"
  private val XCol     = "X"
  private val YCol     = "Y"
  private val RangeCol = "范围"
  private val CountCol = "组数"
  val Columns: Vector[String] = Vector(RankCol, XCol, YCol, RangeCol, CountCol)

  def decode(s: Sheet): Either[List[String], ManorSpotTable] =
    val r = Reader()
    if s.dataColumns != Columns then r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    def int(row: Sheet.Row, col: String, lo: Long, hi: Long): Int = r.take(Sheet.int(row, File, col, lo, hi), lo).toInt
    val rows = s.rows.map { row =>
      row.line -> ManorSpot(row(RankCol), Cell(int(row, XCol, 0, 10_000), int(row, YCol, 0, 10_000)), int(row, RangeCol, 1, 100), int(row, CountCol, 1, 50))
    }
    // 名号 + 坐标认一个站点（Manor 换表时按它对上在场的组）：两行一样会被当成同一个站点，组数要写在一行里（#1591）
    rows.groupBy((_, sp) => (sp.rank, sp.at)).collect {
      case ((k, at), xs) if xs.size > 1 =>
        r.fail(s"$File：$k ${at.x},${at.y} 写了 ${xs.size} 行（第 ${xs.map(_._1).sorted.mkString("、")} 行），同一个站点放几组写在「${CountCol}」列")
    }
    r.result(ManorSpotTable(rows.map(_._2)))

  /**
   * 三张人机表和山庄地图对一遍：站点、装备表的名号在 manor-ranks.tsv 里有，每档至少写了一个职业的装备，
   * 装备在物品表里、穿得到那一列，站点在图内。
   */
  override def verify(t: Tables, catalog: Catalog): List[String] =
    val ranks   = t(ManorRankTable)
    val outfits = t(ManorOutfitTable)
    val spots   = t(this)
    val known   = ranks.rows.map(_.key).toSet
    val unknown = (spots.rows.map(_.rank) ++ outfits.rows.keys.map(_._1)).distinct.filterNot(known)
      .map(k => s"$File / ${ManorOutfitTable.File}：名号「$k」${ManorRankTable.File} 里没有")
    val bare = ranks.rows.filter(rk => outfits.jobs(rk.key).isEmpty).map(rk => s"${ManorOutfitTable.File}：${rk.key}一个职业的装备都没写（一组没有人）")
    val gear = outfits.rows.toList.flatMap { case ((k, j), o) => BotOutfit.check(ManorOutfitTable.File, s"$k${j.label}", o, None, t.gearTiers, t.items) }
    val inMap = catalog.map(ManorParams.mapId(t(ManorParams))).toList.flatMap { m =>
      spots.rows.filter(sp => sp.at.x >= m.width || sp.at.y >= m.height).map(sp => s"$File：${sp.rank} ${sp.at.x},${sp.at.y} 超出 ${m.id.value}（${m.width}×${m.height}）")
    }
    (unknown ++ bare ++ gear ++ inMap).toList.distinct
