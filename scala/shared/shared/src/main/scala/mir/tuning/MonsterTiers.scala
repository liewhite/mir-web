package mir.tuning

import mir.core.MonsterName
import mir.data.Catalog
import mir.model.MonsterRank

/**
 * 一档怪的本服规则（怪物档位表 monster-tiers.tsv 的一行），None＝照原版 / 刷怪表：
 * - respawnCapMinutes：刷新封顶，刷怪表里比它慢的刷怪点改成它，本来更快的点不动；
 * - tunedCapMinutes：现在的爆率是在哪个刷新间隔下定的（刷怪表的分钟数再封顶到它；None＝刷怪表原值）。
 *   刷怪点实际间隔比那时快几倍，这只怪掉每样东西（含金币、保底）的概率就除以几，出货速度不变；
 * - walkMsMax：平时走路每格最多多少毫秒（数据表更快的照数据表；本来不走的照旧不走）；
 * - highEquipFloor：高级装备（见 Rates.isHighEquip）的掉落概率下限（0..1）。
 */
final case class TierRule(
    respawnCapMinutes: Option[Int],
    tunedCapMinutes: Option[Int],
    walkMsMax: Option[Int],
    highEquipFloor: Option[Double]
):
  /** 刷怪点实际的补怪间隔（分钟） */
  def respawnMinutes(tableMinutes: Int): Int = respawnCapMinutes.fold(tableMinutes)(math.min(tableMinutes, _))

  /** 刷怪点的爆率系数：实际间隔 ÷ 定爆率时的间隔（都没封顶时为 1） */
  def dropScale(tableMinutes: Int): Double =
    val tuned = tunedCapMinutes.fold(tableMinutes)(math.min(tableMinutes, _))
    math.min(1.0, math.max(1, respawnMinutes(tableMinutes)).toDouble / math.max(1, tuned)) // 只打折，解码也挡了放大

  /** 平时的走路间隔（毫秒） */
  def walkMs(tableMs: Int): Int = walkMsMax.fold(tableMs)(math.min(tableMs, _))

  /** 一行高级装备的掉落概率抬到保底 */
  def floorHighEquip(chance: Double): Double = highEquipFloor.fold(chance)(math.max(chance, _))

object TierRule:
  /** 照原版 */
  val Plain: TierRule = TierRule(None, None, None, None)

/** 怪物档位表 monster-tiers.tsv：纵轴档位（每档正好一行），横轴规则；空格子照原版。 */
final case class TierTable(rules: Map[MonsterRank, TierRule]):
  def apply(r: MonsterRank): TierRule = rules.getOrElse(r, TierRule.Plain)

object TierTable:
  val File = "monster-tiers.tsv"
  private val RankCol    = "档位"
  private val RespawnCol = "刷新上限分钟"
  private val TunedCol   = "定爆率时刷新上限分钟"
  private val WalkCol    = "走路每格最多毫秒"
  private val FloorCol   = "高级装备保底%"
  private val Columns    = Vector(RankCol, RespawnCol, TunedCol, WalkCol, FloorCol)

  def decode(s: Sheet): Either[List[String], TierTable] =
    val r = Reader()
    if s.dataColumns.toSet != Columns.toSet || s.dataColumns.headOption.forall(_ != RankCol) then
      r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    s.rows.groupBy(_(RankCol)).collect { case (k, rows) if rows.size > 1 => r.fail(s"$File：档位 $k 写了 ${rows.size} 行（第 ${rows.map(_.line).mkString("、")} 行）") }
    def int(row: Sheet.Row, col: String, lo: Long, hi: Long): Option[Int] =
      Option.when(row(col).nonEmpty)(r.take(Sheet.int(row, File, col, lo, hi), lo).toInt)
    val rules = s.rows.flatMap { row =>
      MonsterRanks.rankNamed(row(RankCol)) match
        case None =>
          r.fail(s"$File 第 ${row.line} 行：${MonsterRanks.unknownRank(row(RankCol))}")
          None
        case Some(rank) =>
          val floor = Option.when(row(FloorCol).nonEmpty)(r.take(Sheet.decimal(row, File, FloorCol, 0, 100), 0.0) / 100)
          val respawn = int(row, RespawnCol, 1, 1440)
          val tuned   = int(row, TunedCol, 1, 1440)
          // 爆率系数 = 实际间隔 ÷ 定爆率时的间隔，只许打折（≤ 1）：写了定爆率间隔就必须有不小于它的……反过来说，刷新上限不能比它大
          tuned.foreach { t =>
            respawn match
              case None => r.fail(s"$File 第 ${row.line} 行：写了「$TunedCol」就要写「$RespawnCol」（否则刷得慢的点爆率会被放大）")
              case Some(c) if c > t => r.fail(s"$File 第 ${row.line} 行：「$RespawnCol」$c 不能比「$TunedCol」$t 大（爆率会被放大 ${c.toDouble / t} 倍）")
              case _ => ()
          }
          Some(rank -> TierRule(respawn, tuned, int(row, WalkCol, 50, 5000), floor))
    }.toMap
    // 每档都要写（少一行就整份不要，免得删错一行 boss 变回原版）
    MonsterRank.values.filterNot(rules.contains).foreach(k => r.fail(s"$File：缺档位 ${k.label}（照原版也要写一行、格子留空）"))
    r.result(TierTable(rules))

/** 怪物档位名单 monster-ranks.tsv：怪名（game.json 里的名字，带数字后缀的变体要单独写）→ 档位；没写的怪是普通。 */
final case class MonsterRanks(ranks: Map[MonsterName, MonsterRank]):
  def apply(m: MonsterName): MonsterRank = ranks.getOrElse(m, MonsterRank.Common)
  /** 某档的全部怪 */
  lazy val named: Map[MonsterRank, Set[MonsterName]] =
    MonsterRank.values.map(k => k -> ranks.collect { case (m, `k`) => m }.toSet).toMap

object MonsterRanks:
  val File = "monster-ranks.tsv"
  private val NameCol = "怪名"
  private val RankCol = "档位"

  def rankNamed(label: String): Option[MonsterRank] = MonsterRank.values.find(_.label == label)
  def unknownRank(label: String): String = s"不认识的档位「$label」（只有${MonsterRank.values.map(_.label).mkString("、")}）"

  def decode(s: Sheet): Either[List[String], MonsterRanks] =
    val r = Reader()
    if s.dataColumns != Vector(NameCol, RankCol) then
      r.fail(s"$File：列名要是「$NameCol、$RankCol」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    s.rows.groupBy(_(NameCol)).collect { case (k, rows) if rows.size > 1 => r.fail(s"$File：怪 $k 写了 ${rows.size} 行（第 ${rows.map(_.line).mkString("、")} 行）") }
    val ranks = s.rows.flatMap { row =>
      if row(NameCol).isEmpty then r.fail(s"$File 第 ${row.line} 行：怪名是空的")
      rankNamed(row(RankCol)) match
        case None =>
          r.fail(s"$File 第 ${row.line} 行：${unknownRank(row(RankCol))}")
          None
        case Some(rank) => Some(MonsterName(row(NameCol)) -> rank)
    }.toMap
    r.result(MonsterRanks(ranks))

  def check(t: MonsterRanks, catalog: Catalog): List[String] =
    t.ranks.keys.filterNot(catalog.monster(_).isDefined).map(_.value).toList.sorted.map(n => s"$File：游戏数据里没有怪「$n」")
