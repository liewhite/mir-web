package mir.tuning

import mir.core.ItemName
import mir.data.Catalog
import mir.model.GearTier

/** 人机爆率表里的一类人机（#1625）：卧龙山庄按名号（manor-ranks.tsv），攻沙巴克按档位（bots.tsv）。试炼房的对手不走这张表（trial.tsv 发奖励）。 */
enum BotKin:
  case Manor(rank: String)
  case Siege(tier: GearTier)

/**
 * 人机爆率表 bot-drops.tsv（#1625，用户 12-03 定）：人机死了「身上装备之外」另掉什么，写法同怪物爆率表 drops.tsv（掉率、数量、次数一样读、一样掷，DropRules）。
 * 一类人机可以有几行，同一物品也可以写几行（各行独立掷，如庄主「1/100 一颗」加「必掉一颗」）；不受 rates.tsv 的 maxDropsPerKill 限制。
 * 人机身上每件装备的掉率仍在 manor-ranks.tsv、bots.tsv。
 */
final case class BotDropTable(rows: Map[BotKin, List[DropLine]]):
  /** 这类人机死了要掷的行（表里的先后）；没写就是空 */
  def on(k: BotKin): List[DropLine] = rows.getOrElse(k, Nil)

object BotDropTable extends TableOf[BotDropTable]:
  val File = "bot-drops.tsv"
  private val WhereCol  = "场合"
  private val WhoCol    = "人机"
  private val ItemCol   = "物品"
  private val OddsCol   = "掉率"
  private val AmountCol = "数量"
  private val RollsCol  = "次数"
  val Columns: Vector[String] = Vector(WhereCol, WhoCol, ItemCol, OddsCol, AmountCol, RollsCol)

  /** 场合列认的写法 → 人机列怎么解 */
  private val Occasions: Map[String, String => Either[String, BotKin]] = Map(
    "卧龙山庄" -> (k => Right(BotKin.Manor(k))),
    "攻沙巴克" -> (k =>
      GearTier.values.find(_.label == k).map(BotKin.Siege(_))
        .toRight(s"攻沙巴克的人机写 ${BotTable.File} 的档位（${GearTier.values.map(_.label).mkString("、")}），没有「$k」"))
  )

  def decode(s: Sheet): Either[List[String], BotDropTable] =
    val r = Reader()
    if s.dataColumns != Columns then r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    val rows = s.rows.flatMap { row =>
      val at = s"$File 第 ${row.line} 行"
      val parsed = for
        who  <- Occasions.get(row(WhereCol)).toRight(s"$at：$WhereCol 要写「${Occasions.keys.toList.sorted.mkString("」或「")}」，现在是「${row(WhereCol)}」")
        _    <- Either.cond(row(WhoCol).nonEmpty, (), s"$at：「$WhoCol」是空的")
        kin  <- who(row(WhoCol)).left.map(e => s"$at：$e")
        item <- Either.cond(row(ItemCol).nonEmpty, ItemName(row(ItemCol)), s"$at：「$ItemCol」是空的")
        odds <- DropOdds.parse(row(OddsCol)).left.map(e => s"$at「$OddsCol」：$e")
        n    <- Sheet.int(row, File, AmountCol, 1, 100_000_000)
        k    <- Sheet.int(row, File, RollsCol, 1, 1_000)
      yield kin -> DropLine(item, odds, n.toInt, k.toInt)
      parsed.fold(e => { r.fail(e); None }, Some(_))
    }
    r.result(BotDropTable(rows.groupMap(_._1)(_._2).view.mapValues(_.toList).toMap))

  /** 卧龙山庄的名号在 manor-ranks.tsv 里有；物品在物品表里有（或是金币） */
  override def verify(t: Tables, catalog: Catalog): List[String] = check(t(this), t(ManorRankTable), t.items)

  def check(t: BotDropTable, ranks: ManorRankTable, items: ItemTable): List[String] =
    val known = ranks.rows.map(_.key).toSet
    val ranksErr = t.rows.keys.toList.collect {
      case BotKin.Manor(k) if !known(k) => s"$File：卧龙山庄的人机「$k」${ManorRankTable.File} 里没有这个名号"
    }
    val itemErr = t.rows.values.flatten.map(_.item).toList.distinct
      .filterNot(i => i == DropLine.Gold || items.item(i).isDefined).map(i => s"$File：物品表 ${ItemTable.File} 里没有物品「${i.value}」")
    (ranksErr ++ itemErr).sorted
