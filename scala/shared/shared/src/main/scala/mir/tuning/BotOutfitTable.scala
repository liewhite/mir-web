package mir.tuning

import mir.core.ItemName
import mir.data.ItemKind
import mir.model.{EquipSlot, GearTier, Job, Sex}

/**
 * 人机装备表 bot-outfits.tsv 的一列（#1536）：列名、穿在哪几个装备位（手镯、戒指左右各一件同名的）、只给哪种性别（衣服分男女）。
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

/** 一档一职业人机穿的：每列写了的那件（空格子不穿） */
final case class BotOutfit(pieces: Map[OutfitPiece, ItemName]):
  /** 这个性别穿上身的：装备位 → 物品名 */
  def on(sex: Sex): Map[EquipSlot, ItemName] =
    pieces.toList.filter((p, _) => p.sex.forall(_ == sex)).flatMap((p, n) => p.slots.map(_ -> n)).toMap

/**
 * 人机装备表 bot-outfits.tsv（#1536，原 BotSquads.outfit 代码）：纵轴档位 × 职业（15 行都要写），横轴各装备位穿什么。
 * 换表后新刷出的人机按新装备（攻沙巴克、试炼房对手），已在场上的不换。
 */
final case class BotOutfitTable(rows: Map[(GearTier, Job), BotOutfit]):
  /** 解码时已保证每档每职业都有 */
  def apply(t: GearTier, j: Job): BotOutfit = rows((t, j))

object BotOutfitTable extends TableOf[BotOutfitTable]:
  val File = "bot-outfits.tsv"

  override def verify(t: Tables, catalog: mir.data.Catalog): List[String] = check(t.botOutfits, t.gearTiers, t.items)
  private val TierCol = "档位"
  private val JobCol  = "职业"
  val Columns: Vector[String] = Vector(TierCol, JobCol) ++ OutfitPiece.values.map(_.column)

  def decode(s: Sheet): Either[List[String], BotOutfitTable] =
    val r = Reader()
    if s.dataColumns != Columns then
      r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    val rows = s.rows.flatMap { row =>
      val tier = GearTier.values.find(_.label == row(TierCol))
      val job  = Job.values.find(_.label == row(JobCol))
      if tier.isEmpty then r.fail(s"$File 第 ${row.line} 行：不认识的档位「${row(TierCol)}」（只有${GearTier.values.map(_.label).mkString("、")}）")
      if job.isEmpty then r.fail(s"$File 第 ${row.line} 行：不认识的职业「${row(JobCol)}」（只有${Job.values.map(_.label).mkString("、")}）")
      val pieces = OutfitPiece.values.toList.flatMap(p => Option.when(row(p.column).nonEmpty)(p -> ItemName(row(p.column)))).toMap
      for t <- tier; j <- job yield (t, j, row.line, BotOutfit(pieces))
    }
    rows.groupBy(x => (x._1, x._2)).collect {
      case ((t, j), xs) if xs.size > 1 => r.fail(s"$File：${t.label}${j.label} 写了 ${xs.size} 行（第 ${xs.map(_._3).mkString("、")} 行）")
    }
    val table = rows.map(x => (x._1, x._2) -> x._4).toMap
    for t <- GearTier.values; j <- Job.values if !table.contains((t, j)) do r.fail(s"$File：缺 ${t.label}${j.label}")
    r.result(BotOutfitTable(table))

  /**
   * 和物品表、装备档位表对一遍：物品在物品表里有、能穿在这一列的装备位上（衣服分男女），
   * 装备档位（gear-tiers.tsv）不高于这一档（没入档的不管；高档借低档的武器头盔可以，反过来不行）。
   */
  def check(t: BotOutfitTable, gear: GearTierTable, items: ItemTable): List[String] =
    val errs = for
      ((tier, job), outfit) <- t.rows.toList
      (piece, name)         <- outfit.pieces.toList
      where = s"$File：${tier.label}${job.label}的「${piece.column}」「${name.value}」"
      err <- items.item(name) match
        case None => List(s"$File：物品表 ${ItemTable.File} 里没有物品「${name.value}」")
        case Some(d) =>
          val fits = piece.slots.forall(ItemKind.slots(d.kind).contains) && piece.sex.forall(sex => mir.data.dressSex(d).forall(_ == sex))
          val tooHigh = gear(name).filter(_.ordinal > tier.ordinal)
          Option.unless(fits)(s"$where 穿不到这个位置").toList ++ tooHigh.map(g => s"$where 是${g.label}档，高过这一档")
    yield err
    errs.distinct.sorted

