package mir.tuning

import mir.core.ItemName
import mir.data.ItemKind
import mir.model.{Capacity, EquipSlot, Job, Sex}

/** 新角色带的一件东西放在哪：穿在某个装备位上，或放快捷栏（按表里的先后占格） */
enum StarterSpot(val label: String):
  case Worn(slot: EquipSlot) extends StarterSpot(slot.label)
  case Belt                  extends StarterSpot("快捷栏")

object StarterSpot:
  val all: Vector[StarterSpot] = EquipSlot.values.toVector.map(Worn(_)) :+ Belt

/** 新角色带的一件：只给哪个职业、哪种性别（空 = 都给）、放哪、什么、几个 */
final case class StarterRow(line: Int, job: Option[Job], sex: Option[Sex], spot: StarterSpot, item: ItemName, count: Int):
  def fits(j: Job, s: Sex): Boolean = job.forall(_ == j) && sex.forall(_ == s)

/** 一个职业一种性别的新角色带的：穿的（装备位 → 物品）、快捷栏（物品、数量，按先后） */
final case class NewbieKit(worn: Map[EquipSlot, ItemName], belt: Vector[(ItemName, Int)])

/**
 * 新角色带的东西 starter-kit.tsv（#1577，#1572 第 5 批，原 mir.world.StarterKit.outfit 和 Character.newbie 里写死的物品名）：
 * 一行一件，「职业」「性别」写「*」= 都给。同一职业性别一个装备位最多一件；快捷栏最多 Capacity.belt 格、只放药品和卷轴（同名同格的写一行、数量写总数）。
 * 换表后新建的角色按新的带，已有角色不变。新角色金币在 growth.tsv 的 starterGold，等级在 growth.tsv 的 startLevel。
 */
final case class StarterKitTable(rows: Vector[StarterRow]):
  def apply(job: Job, sex: Sex): NewbieKit =
    val mine = rows.filter(_.fits(job, sex))
    NewbieKit(
      mine.collect { case StarterRow(_, _, _, StarterSpot.Worn(slot), item, _) => slot -> item }.toMap,
      mine.collect { case StarterRow(_, _, _, StarterSpot.Belt, item, n) => item -> n }
    )

object StarterKitTable extends TableOf[StarterKitTable]:
  val File = "starter-kit.tsv"

  override def verify(t: Tables, catalog: mir.data.Catalog): List[String] = check(t.starterKit, t.items)
  private val JobCol   = "职业"
  private val SexCol   = "性别"
  private val SpotCol  = "放在"
  private val ItemCol  = "物品"
  private val CountCol = "数量"
  val Columns: Vector[String] = Vector(JobCol, SexCol, SpotCol, ItemCol, CountCol)
  private val Any = "*"

  def decode(s: Sheet): Either[List[String], StarterKitTable] =
    val r = Reader()
    if s.dataColumns != Columns then
      r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    def pick[A](row: Sheet.Row, col: String, all: Seq[A], label: A => String): Option[Option[A]] =
      if row(col) == Any then Some(None)
      else
        val got = all.find(label(_) == row(col))
        if got.isEmpty then r.fail(s"$File 第 ${row.line} 行「$col」：「${row(col)}」要是 ${(Any +: all.map(label)).mkString("、")} 之一")
        got.map(Some(_))
    val rows = s.rows.flatMap { row =>
      val job  = pick(row, JobCol, Job.values.toSeq, _.label)
      val sex  = pick(row, SexCol, Sex.values.toSeq, _.label)
      val spot = StarterSpot.all.find(_.label == row(SpotCol))
      if spot.isEmpty then r.fail(s"$File 第 ${row.line} 行「$SpotCol」：「${row(SpotCol)}」要是 ${StarterSpot.all.map(_.label).mkString("、")} 之一")
      if row(ItemCol).isEmpty then r.fail(s"$File 第 ${row.line} 行「$ItemCol」：没写物品")
      // 装备一件就是一件，数量空着；快捷栏要写数量
      val count = spot match
        case Some(StarterSpot.Belt) => r.take(Sheet.int(row, File, CountCol, 1, 10_000).map(_.toInt), 1)
        case _ =>
          if row(CountCol).nonEmpty then r.fail(s"$File 第 ${row.line} 行「$CountCol」：穿在身上的一件就是一件，数量空着")
          1
      for j <- job; x <- sex; p <- spot if row(ItemCol).nonEmpty yield StarterRow(row.line, j, x, p, ItemName(row(ItemCol)), count)
    }
    val table = StarterKitTable(rows)
    for j <- Job.values; x <- Sex.values do
      val mine = rows.filter(_.fits(j, x))
      mine.groupBy(_.spot).collect {
        case (StarterSpot.Worn(slot), rs) if rs.size > 1 =>
          r.fail(s"$File：${j.label}${x.label}的「${slot.label}」写了 ${rs.size} 件（第 ${rs.map(_.line).mkString("、")} 行）")
      }
      val beltRows = mine.filter(_.spot == StarterSpot.Belt)
      val belt = beltRows.size
      if belt > Capacity.belt then r.fail(s"$File：${j.label}${x.label}的快捷栏写了 $belt 格，只有 ${Capacity.belt} 格")
      // 表头约定同名的叠成一格、数量写总数，写两行就和约定对不上（#1581）：同名只许写一行
      beltRows.groupBy(_.item).collect { case (item, rs) if rs.size > 1 =>
        r.fail(s"$File：${j.label}${x.label}的快捷栏「${item.value}」写了 ${rs.size} 行（第 ${rs.map(_.line).mkString("、")} 行），同名的写一行、数量写总数")
      }
    r.result(table)

  /** 物品在物品表里有；穿的能穿在那个装备位上、衣服性别对得上；快捷栏的是药品或卷轴 */
  def check(t: StarterKitTable, items: ItemTable): List[String] =
    t.rows.toList.flatMap { row =>
      val where = s"$File 第 ${row.line} 行「${row.item.value}」"
      items.item(row.item) match
        case None => List(s"$File 第 ${row.line} 行：物品表 ${ItemTable.File} 里没有物品「${row.item.value}」")
        case Some(d) =>
          row.spot match
            case StarterSpot.Worn(slot) =>
              val sexes = row.sex.fold(Sex.values.toList)(List(_))
              Option.unless(ItemKind.slots(d.kind).contains(slot))(s"$where 穿不到「${slot.label}」上").toList ++
                sexes.filterNot(x => mir.data.dressSex(d).forall(_ == x)).map(x => s"$where ${x.label}的穿不了")
            case StarterSpot.Belt =>
              Option.unless(ItemKind.beltable(d.kind))(s"$where 不能放快捷栏（只放药品和卷轴）").toList
    }
