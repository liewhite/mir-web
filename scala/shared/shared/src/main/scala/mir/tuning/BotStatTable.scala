package mir.tuning

import mir.data.{Catalog, Innate, ItemEffects}
import mir.model.Job

/**
 * bot-stats.tsv 能写的一种属性（「属性」列）：叫法、格子怎么写、读成多少固有属性。
 * 除血量、魔法值外和物品表 items.tsv 的属性列一一对应（叫法、写法、范围同物品表），加在人身上就像多穿一件看不见的装备。
 */
final case class BotStat(label: String, help: String, read: String => Option[Innate])

object BotStat:
  /** 血量、魔法值一行最多加多少 */
  val MaxVital = 1_000_000
  /** 物品表里有、但现在不生效的属性（中毒恢复：用户否了做成生效，物品说明写「暂未生效」），这里不收免得以为配了有用 */
  private val NotYet = Set("中毒恢复")

  private def amount(lo: Int, hi: Int)(cell: String): Option[Int] = Sheet.intText(cell).map(_.toInt).filter(v => v >= lo && v <= hi)

  val all: List[BotStat] =
    List(
      BotStat("血量", s"0～$MaxVital 的整数", c => amount(0, MaxVital)(c).map(n => Innate(hp = n))),
      BotStat("魔法值", s"0～$MaxVital 的整数", c => amount(0, MaxVital)(c).map(n => Innate(mp = n)))
    ) ++
      ItemTable.SpanCols.map { (label, set) =>
        BotStat(label, "「下限-上限」（如 10-30，同物品表）", c => Option.when(c.nonEmpty)(c).flatMap(ItemTable.span).map(s => Innate(gear = set(ItemEffects.none, s))))
      } ++
      ItemTable.IntCols.filterNot((label, _, _) => NotYet(label)).map { (label, signed, set) =>
        val lo = if signed then -ItemTable.MaxStat else 0
        BotStat(label, s"$lo～${ItemTable.MaxStat} 的整数（同物品表）", c => amount(lo, ItemTable.MaxStat)(c).map(n => Innate(gear = set(ItemEffects.none, n))))
      }

  def apply(label: String): Option[BotStat] = all.find(_.label == label)

/**
 * 人机固有属性表 bot-stats.tsv（#1663，用户 12-04 定）：人机不靠装备、自己带的属性，按档（bot-ranks.tsv 的名号）配，可再按职业细分。
 * 一行一个属性；职业空着 = 这档所有职业都加，写了职业 = 只这个职业加，两种行都有的同一属性相加。没写的档、属性不加。
 * rows：(名号, 职业) → 那几行合起来的属性（职业 None 是空着那几行）。
 */
final case class BotStatTable(rows: Map[(String, Option[Job]), Innate]):
  /** 这档里这个职业的人自带的：这档全体的 + 单给这个职业的 */
  def of(rank: String, job: Job): Innate =
    rows.getOrElse((rank, None), Innate.none) ++ rows.getOrElse((rank, Some(job)), Innate.none)

object BotStatTable extends TableOf[BotStatTable]:
  val File = "bot-stats.tsv"
  private val RankCol  = "名号"
  private val JobCol   = "职业"
  private val StatCol  = "属性"
  private val ValueCol = "值"
  val Columns: Vector[String] = Vector(RankCol, JobCol, StatCol, ValueCol)

  def decode(s: Sheet): Either[List[String], BotStatTable] =
    val r = Reader()
    if s.dataColumns != Columns then r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    val rows = s.rows.flatMap { row =>
      val at = s"$File 第 ${row.line} 行"
      val parsed = for
        rank <- Either.cond(row(RankCol).nonEmpty, row(RankCol), s"$at：「$RankCol」是空的")
        job <- row(JobCol) match
          case ""  => Right(None)
          case raw => Job.values.find(_.label == raw).map(Some(_)).toRight(s"$at「$JobCol」：不认识的职业「$raw」（只有${Job.values.map(_.label).mkString("、")}，或空着 = 这档所有职业）")
        stat <- BotStat(row(StatCol)).toRight(s"$at「$StatCol」：不认识的属性「${row(StatCol)}」（只有${BotStat.all.map(_.label).mkString("、")}）")
        add  <- stat.read(row(ValueCol)).toRight(s"$at「$ValueCol」：${stat.label}只能写${stat.help}，现在是「${row(ValueCol)}」")
      yield (rank, job, stat.label, row.line, add)
      parsed.fold(e => { r.fail(e); None }, Some(_))
    }
    rows.groupBy(x => (x._1, x._2, x._3)).collect {
      case ((k, j, st), xs) if xs.size > 1 =>
        r.fail(s"$File：$k${j.fold("")(_.label)}的$st 写了 ${xs.size} 行（第 ${xs.map(_._4).sorted.mkString("、")} 行），一个属性写一行")
    }
    r.result(BotStatTable(rows.groupMapReduce(x => (x._1, x._2))(_._5)(_ ++ _)))

  /** 名号在 bot-ranks.tsv 里有；写了职业的，这档「一组」里要有这个职业 */
  override def verify(t: Tables, catalog: Catalog): List[String] = check(t(this), t.botRanks)

  def check(t: BotStatTable, ranks: BotRankTable): List[String] =
    t.rows.keys.toList.flatMap { (k, job) =>
      ranks(k) match
        case None => List(s"$File：名号「$k」${BotRankTable.File} 里没有")
        case Some(rk) =>
          job.filterNot(rk.jobs.contains).map(j => s"$File：${k}这档的「一组」里没有${j.label}（${rk.jobs.map(_.label).mkString("、")}）")
    }.distinct.sorted
