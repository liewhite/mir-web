package mir.tuning

import mir.core.ItemName
import mir.data.{Catalog, ItemKind}
import mir.model.Job

/**
 * 人机包裹里一瓶药算哪种用途（bot-supplies.tsv「用途」，#1743）：人机喝药按用途照打法表的门槛一条条看（mir.world.BotAi.Sips）。
 * fits：这种用途要的是哪类药（急救药一口回血、太阳水一口回血又回蓝、回血药慢慢回血、回魔药只慢慢回蓝）；slow：慢慢回的（药池还够回一拍时不续）。
 */
enum SupplyUse(val label: String, val slow: Boolean, val what: String):
  case Urgent extends SupplyUse("急救药", false, "一口回血的药")
  case Sun    extends SupplyUse("太阳水", false, "一口回血又回蓝的药")
  case Hp     extends SupplyUse("回血药", true, "慢慢回血的药")
  case Mp     extends SupplyUse("回魔药", true, "只慢慢回蓝的药")

  def fits(k: ItemKind): Boolean = (this, k) match
    case (Urgent, p: ItemKind.Potion) => p.instant && p.hp > 0
    case (Sun, p: ItemKind.Potion)    => p.instant && p.hp > 0 && p.mp > 0
    case (Hp, p: ItemKind.Potion)     => !p.instant && p.hp > 0
    case (Mp, p: ItemKind.Potion)     => !p.instant && p.hp <= 0 && p.mp > 0
    case _                            => false

/**
 * 补给包里的一样东西：job 空 = 这包给所有职业带；use 是药的用途（护身符、药粉为空：道士施法时自己从包裹里找）。
 */
final case class BotSupply(job: Option[Job], item: ItemName, count: Int, use: Option[SupplyUse]):
  def for_(j: Job): Boolean = job.forall(_ == j)

/**
 * 人机补给表 bot-supplies.tsv（#1743 由 bot-ranks.tsv 的七列药符数量和 bot-tactics.tsv 的物品名合成）：一包一包配，
 * 档表「补给」写一档带哪一包。packs：包名 → 表里的先后那几行。
 */
final case class BotSupplyTable(packs: Map[String, Vector[BotSupply]]):
  /** 这包里 job 职业带的（物品名、个数），按表里的先后（刷出时照这个先后放进包裹）；没这包为空 */
  def kit(pack: String, job: Job): Vector[(ItemName, Int)] =
    packs.getOrElse(pack, Vector.empty).filter(_.for_(job)).map(s => s.item -> s.count)

  /** 这包里 job 职业带的某种用途的药（解码时已保证一个职业一种用途至多一样）；没带为空 */
  def item(pack: String, job: Job, use: SupplyUse): Option[ItemName] =
    packs.getOrElse(pack, Vector.empty).find(s => s.for_(job) && s.use.contains(use)).map(_.item)

object BotSupplyTable extends TableOf[BotSupplyTable]:
  val File = "bot-supplies.tsv"
  private val PackCol  = "补给"
  private val JobCol   = "职业"
  private val ItemCol  = "物品"
  private val CountCol = "数量"
  private val UseCol   = "用途"
  val Columns: Vector[String] = Vector(PackCol, JobCol, ItemCol, CountCol, UseCol)

  def decode(s: Sheet): Either[List[String], BotSupplyTable] =
    val r = Reader()
    if s.dataColumns != Columns then r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    val rows = s.rows.flatMap { row =>
      val at = s"$File 第 ${row.line} 行"
      val parsed = for
        pack  <- Either.cond(row(PackCol).nonEmpty, row(PackCol), s"$at：「$PackCol」是空的")
        job   <- row(JobCol) match
          case ""  => Right(None)
          case raw => Job.values.find(_.label == raw).map(Some(_)).toRight(s"$at「$JobCol」：不认识的职业「$raw」（只有${Job.values.map(_.label).mkString("、")}，或空着 = 所有职业）")
        item  <- Either.cond(row(ItemCol).nonEmpty, ItemName(row(ItemCol)), s"$at：「$ItemCol」是空的")
        count <- Sheet.int(row, File, CountCol, 1, 100_000)
        use   <- row(UseCol) match
          case ""  => Right(None)
          case raw => SupplyUse.values.find(_.label == raw).map(Some(_)).toRight(s"$at「$UseCol」：不认识的用途「$raw」（只有${SupplyUse.values.map(_.label).mkString("、")}，护身符、药粉空着）")
      yield (row.line, pack, BotSupply(job, item, count.toInt, use))
      parsed.fold(e => { r.fail(e); None }, Some(_))
    }
    // 同一包同一职业：同一样东西只写一行；同一种用途只能有一样药（不然不知道喝哪瓶）
    rows.groupBy(x => (x._2, x._3.job, x._3.item)).collect {
      case ((p, j, i), xs) if xs.size > 1 =>
        r.fail(s"$File：「$p」${j.fold("")(_.label)}的${i.value} 写了 ${xs.size} 行（第 ${xs.map(_._1).sorted.mkString("、")} 行）")
    }
    for
      (p, xs) <- rows.groupBy(_._2)
      job     <- Job.values
      use     <- SupplyUse.values
      hit      = xs.filter(x => x._3.for_(job) && x._3.use.contains(use)) if hit.size > 1
    do r.fail(s"$File：「$p」${job.label}带了 ${hit.size} 样${use.label}（第 ${hit.map(_._1).sorted.mkString("、")} 行），一种用途只能带一样")
    r.result(BotSupplyTable(rows.groupMap(_._2)(_._3).view.mapValues(_.toVector).toMap))

  override def verify(t: Tables, catalog: Catalog): List[String] = check(t(this), t.items)

  /** 物品在物品表里有；药写了对得上的用途，护身符、药粉的用途空着，别的东西不能带 */
  def check(t: BotSupplyTable, items: ItemTable): List[String] =
    t.packs.toList.sortBy(_._1).flatMap { (p, xs) =>
      xs.toList.flatMap { s =>
        val where = s"$File：「$p」的${s.item.value}"
        items.item(s.item).map(_.kind) match
          case None => List(s"${where}物品表 ${ItemTable.File} 里没有")
          case Some(k) =>
            (k, s.use) match
              case (_: ItemKind.Potion, Some(u)) => Option.when(!u.fits(k))(s"${where}不是${u.what}，「$UseCol」不能写${u.label}").toList
              case (_: ItemKind.Potion, None)    => List(s"${where}是药，「$UseCol」要写${SupplyUse.values.map(_.label).mkString("、")}之一")
              case (ItemKind.Amulet(_), None)    => Nil
              case (ItemKind.Amulet(_), Some(_)) => List(s"${where}是护身符或药粉，「$UseCol」要空着")
              case _                             => List(s"${where}不是药、护身符、药粉，人机不带")
      }
    }.distinct
