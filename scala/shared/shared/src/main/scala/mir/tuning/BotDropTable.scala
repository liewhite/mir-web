package mir.tuning

import mir.core.ItemName
import mir.data.Catalog
import mir.model.Job

/**
 * 人机爆率表 bot-drops.tsv（#1625，用户 12-03 定）：人机死了「身上装备之外」另掉什么，写法同怪物爆率表 drops.tsv（掉率、数量、次数一样读、一样掷，DropRules）。
 * 按人机档表 bot-ranks.tsv 的名号认（#1626 去掉「场合」列）；一档可以有几行，同一物品也可以写几行（各行独立掷，如庄主「1/100 一颗」加「必掉一颗」）；
 * 不受 rates.tsv 的 maxDropsPerKill 限制。人机身上每件装备的掉率在 bot-ranks.tsv。试炼房的对手也走这张表（#1658）。
 * 「职业」（#1743）：空着这档所有职业都掷，写了只有这个职业的人机掷（试炼房的高一档装备按对手职业不同）。
 */
final case class BotDropTable(rows: Map[String, List[(Option[Job], DropLine)]]):
  /** 这档这个职业的人机死了要掷的行（表里的先后）；没写就是空 */
  def on(rank: String, job: Job): List[DropLine] = rows.getOrElse(rank, Nil).collect { case (j, l) if j.forall(_ == job) => l }

object BotDropTable extends TableOf[BotDropTable]:
  val File = "bot-drops.tsv"
  private val WhoCol    = "人机"
  private val JobCol    = "职业"
  private val ItemCol   = "物品"
  private val OddsCol   = "掉率"
  private val AmountCol = "数量"
  private val RollsCol  = "次数"
  val Columns: Vector[String] = Vector(WhoCol, JobCol, ItemCol, OddsCol, AmountCol, RollsCol)

  def decode(s: Sheet): Either[List[String], BotDropTable] =
    val r = Reader()
    if s.dataColumns != Columns then r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    val rows = s.rows.flatMap { row =>
      val at = s"$File 第 ${row.line} 行"
      val parsed = for
        who  <- Either.cond(row(WhoCol).nonEmpty, row(WhoCol), s"$at：「$WhoCol」是空的")
        job  <- row(JobCol) match
          case ""  => Right(None)
          case raw => Job.values.find(_.label == raw).map(Some(_)).toRight(s"$at「$JobCol」：不认识的职业「$raw」（只有${Job.values.map(_.label).mkString("、")}，或空着 = 这档所有职业）")
        item <- Either.cond(row(ItemCol).nonEmpty, ItemName(row(ItemCol)), s"$at：「$ItemCol」是空的")
        odds <- DropOdds.parse(row(OddsCol)).left.map(e => s"$at「$OddsCol」：$e")
        n    <- Sheet.int(row, File, AmountCol, 1, 100_000_000)
        k    <- Sheet.int(row, File, RollsCol, 1, 1_000)
      yield who -> (job, DropLine(item, odds, n.toInt, k.toInt))
      parsed.fold(e => { r.fail(e); None }, Some(_))
    }
    r.result(BotDropTable(rows.groupMap(_._1)(_._2).view.mapValues(_.toList).toMap))

  /** 名号在 bot-ranks.tsv 里有；写了职业的，这档「一组」里要有这个职业；物品在物品表里有（或是金币） */
  override def verify(t: Tables, catalog: Catalog): List[String] = check(t(this), t.botRanks, t.items)

  def check(t: BotDropTable, ranks: BotRankTable, items: ItemTable): List[String] =
    val ranksErr = t.rows.toList.flatMap { (k, ls) =>
      ranks(k) match
        case None     => List(s"$File：人机「$k」${BotRankTable.File} 里没有这个名号")
        case Some(rk) => ls.flatMap(_._1).distinct.filterNot(rk.jobs.contains).map(j => s"$File：${k}这档的「一组」里没有${j.label}（${rk.jobs.map(_.label).mkString("、")}）")
    }
    val itemErr = t.rows.values.flatten.map(_._2.item).toList.distinct
      .filterNot(i => i == DropLine.Gold || items.item(i).isDefined).map(i => s"$File：物品表 ${ItemTable.File} 里没有物品「${i.value}」")
    (ranksErr ++ itemErr).sorted
