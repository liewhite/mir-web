package mir.tuning

import mir.core.ItemName
import mir.data.ItemKind
import mir.model.{EquipSlot, GearTier, Job, Sex}

/**
 * 人机装备表 bot-outfits.tsv 的一列（#1536）：列名、穿在哪几个装备位（手镯、戒指左右各一件）、只给哪种性别（衣服分男女）。
 */
enum OutfitPiece(val column: String, val slots: List[EquipSlot], val sex: Option[Sex] = None):
  case Weapon      extends OutfitPiece("武器", List(EquipSlot.Weapon))
  case DressMale   extends OutfitPiece("衣服(男)", List(EquipSlot.Dress), Some(Sex.Male))
  case DressFemale extends OutfitPiece("衣服(女)", List(EquipSlot.Dress), Some(Sex.Female))
  case Helmet      extends OutfitPiece("头盔", List(EquipSlot.Helmet))
  case Necklace    extends OutfitPiece("项链", List(EquipSlot.Necklace))
  case Bracelet    extends OutfitPiece("手镯", List(EquipSlot.BraceletL, EquipSlot.BraceletR))
  case Ring        extends OutfitPiece("戒指", List(EquipSlot.RingL, EquipSlot.RingR))
  case Belt        extends OutfitPiece("腰带", List(EquipSlot.Belt))
  case Boots       extends OutfitPiece("靴子", List(EquipSlot.Boots))

/**
 * 一个人机穿的：每列写了的那件（空格子不穿）。手镯、戒指一格写一个名字是左右各一件同名的，
 * 写两个（空格分开，#1570）是左、右各穿哪件（如卧龙庄主一只星王战戒一只麻痹戒指）。
 */
final case class BotOutfit(pieces: Map[OutfitPiece, Vector[ItemName]]):
  /** 这个性别穿上身的：装备位 → 物品名 */
  def on(sex: Sex): Map[EquipSlot, ItemName] =
    pieces.toList.filter((p, _) => p.sex.forall(_ == sex)).flatMap { (p, names) =>
      names match
        case Vector(one) => p.slots.map(_ -> one)
        case many        => p.slots.zip(many)
    }.toMap

  /** 写到的全部物品名（查物品表用） */
  def names: List[(OutfitPiece, ItemName)] = pieces.toList.flatMap((p, ns) => ns.map(p -> _))

object BotOutfit:
  val Columns: Vector[String] = OutfitPiece.values.toVector.map(_.column)

  /** 读一行的各装备列 */
  private[tuning] def read(row: Sheet.Row, file: String, r: Reader): BotOutfit =
    BotOutfit(OutfitPiece.values.toList.flatMap { p =>
      val names = row(p.column).split("\\s+").toVector.filter(_.nonEmpty).map(ItemName(_))
      if names.size > 1 && names.size != p.slots.size then
        r.fail(s"$file 第 ${row.line} 行「${p.column}」：写一件，或左右各一件（空格分开），现在写了 ${names.size} 件")
      Option.when(names.nonEmpty)(p -> names)
    }.toMap)

/** 一套装备里一个职业穿的（bot-outfits.tsv 一行）：cap 是「档位上限」（装备档位不许高过它，空着不查） */
final case class OutfitRow(cap: Option[GearTier], outfit: BotOutfit)

/**
 * 人机装备表 bot-outfits.tsv（#1536；#1626 起按「套装 × 职业」，人机档表 bot-ranks.tsv 的「套装」列引用套装名）：
 * 一行是一套里一个职业穿什么。换表后新刷出的人机按新装备，已在场上的不换。
 */
final case class BotOutfitTable(rows: Map[(String, Job), OutfitRow]):
  def apply(set: String, job: Job): Option[BotOutfit] = rows.get((set, job)).map(_.outfit)
  /** 这套写了哪些职业 */
  def jobs(set: String): Set[Job] = rows.keySet.collect { case (s, j) if s == set => j }

object BotOutfitTable extends TableOf[BotOutfitTable]:
  val File = "bot-outfits.tsv"

  override def verify(t: Tables, catalog: mir.data.Catalog): List[String] = check(t.botOutfits, t.gearTiers, t.items)
  private val SetCol  = "套装"
  private val JobCol  = "职业"
  private val CapCol  = "档位上限"
  val Columns: Vector[String] = Vector(SetCol, JobCol, CapCol) ++ BotOutfit.Columns

  def decode(s: Sheet): Either[List[String], BotOutfitTable] =
    val r = Reader()
    if s.dataColumns != Columns then
      r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    val rows = s.rows.flatMap { row =>
      val job = Job.values.find(_.label == row(JobCol))
      val cap = row(CapCol) match
        case ""  => Right(None)
        case raw => GearTier.values.find(_.label == raw).map(Some(_)).toRight(s"$File 第 ${row.line} 行「$CapCol」：不认识的档位「$raw」（只有${GearTier.values.map(_.label).mkString("、")}，或空着不查）")
      if row(SetCol).isEmpty then r.fail(s"$File 第 ${row.line} 行：「$SetCol」是空的")
      if job.isEmpty then r.fail(s"$File 第 ${row.line} 行：不认识的职业「${row(JobCol)}」（只有${Job.values.map(_.label).mkString("、")}）")
      cap.left.foreach(r.fail)
      val outfit = BotOutfit.read(row, File, r)
      for j <- job; c <- cap.toOption if row(SetCol).nonEmpty yield (row(SetCol), j, row.line, OutfitRow(c, outfit))
    }
    rows.groupBy(x => (x._1, x._2)).collect {
      case ((k, j), xs) if xs.size > 1 => r.fail(s"$File：$k${j.label} 写了 ${xs.size} 行（第 ${xs.map(_._3).sorted.mkString("、")} 行）")
    }
    r.result(BotOutfitTable(rows.map(x => (x._1, x._2) -> x._4).toMap))

  /**
   * 和物品表、装备档位表对一遍：物品在物品表里有、能穿在这一列的装备位上（衣服分男女），
   * 写了档位上限的，装备档位（gear-tiers.tsv）不高于它（没入档的不管；高档借低档的武器头盔可以，反过来不行）。
   */
  def check(t: BotOutfitTable, gear: GearTierTable, items: ItemTable): List[String] =
    t.rows.toList.flatMap { case ((set, job), row) =>
      row.outfit.names.flatMap { (piece, name) =>
        val where = s"$File：$set${job.label}的「${piece.column}」「${name.value}」"
        items.item(name) match
          case None => List(s"$File：物品表 ${ItemTable.File} 里没有物品「${name.value}」")
          case Some(d) =>
            val fits    = piece.slots.forall(ItemKind.slots(d.kind).contains) && piece.sex.forall(sex => mir.data.dressSex(d).forall(_ == sex))
            val tooHigh = row.cap.flatMap(c => gear(name).filter(_.ordinal > c.ordinal))
            Option.unless(fits)(s"$where 穿不到这个位置").toList ++ tooHigh.map(g => s"$where 是${g.label}档，高过「$CapCol」")
      }
    }.distinct.sorted
