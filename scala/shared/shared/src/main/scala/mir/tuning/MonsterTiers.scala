package mir.tuning

import mir.core.MonsterName
import mir.data.Catalog
import mir.model.MonsterRank

/**
 * 一档怪的本服规则（怪物档位表 monster-tiers.tsv 的一行），None＝照原版：
 * - walkMsMax：平时走路每格最多多少毫秒（数据表更快的照数据表；本来不走的照旧不走）。
 * 刷新间隔不按档位封顶（#1528 起每个刷怪点的实际间隔写在 spawns.tsv），爆率不按档位换算（#1520 起写在 drops.tsv）。
 */
final case class TierRule(walkMsMax: Option[Int]):
  /** 平时的走路间隔（毫秒） */
  def walkMs(tableMs: Int): Int = walkMsMax.fold(tableMs)(math.min(tableMs, _))

object TierRule:
  /** 照原版 */
  val Plain: TierRule = TierRule(None)

/** 怪物档位表 monster-tiers.tsv：纵轴档位（每档正好一行），横轴规则；空格子照原版。 */
final case class TierTable(rules: Map[MonsterRank, TierRule]):
  def apply(r: MonsterRank): TierRule = rules.getOrElse(r, TierRule.Plain)

object TierTable:
  val File = "monster-tiers.tsv"
  private val RankCol    = "档位"
  private val WalkCol    = "走路每格最多毫秒"
  private val Columns    = Vector(RankCol, WalkCol)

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
          Some(rank -> TierRule(int(row, WalkCol, 50, 5000)))
    }.toMap
    // 每档都要写（少一行就整份不要，免得删错一行 boss 变回原版）
    MonsterRank.values.filterNot(rules.contains).foreach(k => r.fail(s"$File：缺档位 ${k.label}（照原版也要写一行、格子留空）"))
    r.result(TierTable(rules))

/**
 * 怪物档位名单 monster-ranks.tsv：怪名（game.json 里的名字，带数字后缀的变体要单独写）→ 档位；没写的怪是普通。
 * 另有两个名单（#1535）：noTame 诱惑之光不收（boss 之外的，如练功师、触龙神），watched boss 报告也盯（boss 之外的，如虎卫）。
 */
final case class MonsterRanks(ranks: Map[MonsterName, MonsterRank], noTame: Set[MonsterName], watched: Set[MonsterName]):
  def apply(m: MonsterName): MonsterRank = ranks.getOrElse(m, MonsterRank.Common)
  /** 某档的全部怪 */
  lazy val named: Map[MonsterRank, Set[MonsterName]] =
    MonsterRank.values.map(k => k -> ranks.collect { case (m, `k`) => m }.toSet).toMap

object MonsterRanks:
  val File = "monster-ranks.tsv"
  private val NameCol = "怪名"
  private val RankCol = "档位"
  private val NoTameCol = "不能诱惑"
  private val WatchCol  = "boss报告"
  private val Columns   = Vector(NameCol, RankCol, NoTameCol, WatchCol)

  def rankNamed(label: String): Option[MonsterRank] = MonsterRank.values.find(_.label == label)
  def unknownRank(label: String): String = s"不认识的档位「$label」（只有${MonsterRank.values.map(_.label).mkString("、")}）"

  def decode(s: Sheet): Either[List[String], MonsterRanks] =
    val r = Reader()
    if s.dataColumns != Columns then
      r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    s.rows.groupBy(_(NameCol)).collect { case (k, rows) if rows.size > 1 => r.fail(s"$File：怪 $k 写了 ${rows.size} 行（第 ${rows.map(_.line).mkString("、")} 行）") }
    val ranks = s.rows.flatMap { row =>
      if row(NameCol).isEmpty then r.fail(s"$File 第 ${row.line} 行：怪名是空的")
      rankNamed(row(RankCol)) match
        case None =>
          r.fail(s"$File 第 ${row.line} 行：${unknownRank(row(RankCol))}")
          None
        case Some(rank) => Some(MonsterName(row(NameCol)) -> rank)
    }.toMap
    /** 「是」的行的怪名；boss 两样本来就有，再写算错（免得以为改 boss 为精英后还保留） */
    def flagged(col: String): Set[MonsterName] = s.rows.flatMap { row =>
      row(col) match
        case "" => None
        case "是" if row(RankCol) == MonsterRank.Boss.label =>
          r.fail(s"$File 第 ${row.line} 行「$col」：boss 本来就是这样，不用写"); None
        case "是" => Some(MonsterName(row(NameCol)))
        case v =>
          r.fail(s"$File 第 ${row.line} 行「$col」：要么空着、要么写「是」，现在是「$v」"); None
    }.toSet
    val noTame  = flagged(NoTameCol)
    val watched = flagged(WatchCol)
    r.result(MonsterRanks(ranks, noTame, watched))

  def check(t: MonsterRanks, catalog: Catalog): List[String] =
    t.ranks.keys.filterNot(catalog.monster(_).isDefined).map(_.value).toList.sorted.map(n => s"$File：游戏数据里没有怪「$n」")
