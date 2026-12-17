package mir.tuning

import mir.core.ItemName
import mir.data.{Catalog, EquipPower, ItemDef, ItemEffects, ItemKind, Requirement, ScrollEffect, Span, Stacking}
import mir.model.{EquipSlot, Job, PoisonKind, RepairKind}

/**
 * 物品表 items.tsv：游戏里每一种物品一行（#1541 起是物品的唯一来源，游戏数据 game.json 里没有物品；
 * 原来的物品价钱表 item-prices.tsv（#1518）并进了「价钱」列）。`Catalog.item` 查的就是这里。
 * 用途（「类别」列）直接写，不再按原版 StdMode/Shape 的数字解码；写法见表头。
 */
final case class ItemTable(all: Vector[ItemDef]):
  private lazy val byName: Map[ItemName, ItemDef] = all.map(d => d.name -> d).toMap
  def item(n: ItemName): Option[ItemDef] = byName.get(n)
  def names: Set[ItemName]                = byName.keySet

object ItemTable extends TableOf[ItemTable]:
  val File = "items.tsv"

  override def verify(t: Tables, catalog: mir.data.Catalog): List[String] = check(t.items, catalog)
  override def swapErrors(current: Tables, next: Tables): List[String] =
    dropped(current.items, next.items) ++ unstacked(current.items, next.items) ++
      stackedLossy(current.items, next.items, (current.mineOres.rows ++ next.mineOres.rows).map(_.item).toSet)

  /** 一个整数列：列名、允许范围、空着算不算 0 */
  private enum Num(val column: String, val lo: Int, val hi: Int, val blankIsZero: Boolean):
    case Id     extends Num("编号", 0, 1_000_000, false)
    case Mode   extends Num("原版类型", 0, 255, false)
    case Shape  extends Num("外观", 0, 1000, true)
    /** 身上特效（#1769）：humeffect 图库的套号 1～20，空着 = 没有 */
    case HumEffect extends Num("身上特效", 0, ItemTable.HumEffectSets, true)
    case Weight extends Num("重量", 0, 1000, true)
    case Look   extends Num("图标", 0, 100_000, true)
    case Dura   extends Num("持久", 0, 1_000_000, true)
    case Price  extends Num("价钱", 0, ItemTable.MaxPrice, false)

  /** 价钱上限：卖 n 个时按 Long 乘，单价留在 Int 里还有很大余量 */
  val MaxPrice = 100_000_000
  /** humeffect 图库里的套数（12000 帧、600 帧一套，#1769） */
  val HumEffectSets = 20

  private val NameCol = "物品"
  private val KindCol = "类别"
  private val NeedCol = "要求"
  /** 写「下限-上限」的属性列（空着 = 0-0）和它在 ItemEffects 里的字段 */
  private[tuning] val SpanCols: List[(String, (ItemEffects, Span) => ItemEffects)] = List(
    "防御" -> ((e, v) => e.copy(ac = v)), "魔防" -> ((e, v) => e.copy(mac = v)), "攻击" -> ((e, v) => e.copy(dc = v)),
    "魔法" -> ((e, v) => e.copy(mc = v)), "道术" -> ((e, v) => e.copy(sc = v))
  )

  /** 写一个数的属性列（#1655 起一列一个属性，空着 = 0；只有攻速能为负）和它在 ItemEffects 里的字段 */
  private[tuning] val IntCols: List[(String, Boolean, (ItemEffects, Int) => ItemEffects)] = List(
    ("准确", false, (e, v) => e.copy(hit = v)),
    ("敏捷", false, (e, v) => e.copy(agility = v)),
    ("攻速", true, (e, v) => e.copy(attackSpeed = v)),
    ("幸运", false, (e, v) => e.copy(luck = v)),
    ("诅咒", false, (e, v) => e.copy(curse = v)),
    ("魔法躲避", false, (e, v) => e.copy(magicAvoid = v)),
    ("毒物躲避", false, (e, v) => e.copy(poisonAvoid = v)),
    ("体力恢复", false, (e, v) => e.copy(hpRegen = v)),
    ("魔法恢复", false, (e, v) => e.copy(mpRegen = v)),
    ("中毒恢复", false, (e, v) => e.copy(poisonRegen = v))
  )
  /** 一个数的属性列允许的绝对值（原版存一个字节） */
  private[tuning] val MaxStat = 255

  val Columns: Vector[String] =
    (List(Num.Id.column, NameCol, KindCol, Num.Mode.column, Num.Shape.column, Num.HumEffect.column, Num.Weight.column, Num.Look.column, Num.Dura.column) ++
      SpanCols.map(_._1) ++ IntCols.map(_._1) ++ List(NeedCol, Num.Price.column)).toVector

  private def words(cell: String): List[String] = cell.split("\\s+").toList.filter(_.nonEmpty)

  private final class IntIn(lo: Int, hi: Int):
    def unapply(w: String): Option[Int] = Sheet.intText(w).map(_.toInt).filter(v => v >= lo && v <= hi)
  private val Amount = IntIn(0, 100_000)
  private val Level  = IntIn(0, 1000)
  private val LevelWord = "(\\d+)级".r
  private val Count     = IntIn(1, 10_000)
  /** 「经验 N」：1～20 亿 */
  private object Exp:
    def unapply(w: String): Option[Long] = Sheet.intText(w).filter(v => v >= 1 && v <= 2_000_000_000L)
  private val Powers: Map[String, EquipPower] = EquipPower.values.map(p => p.label -> p).toMap
  private val CountWord = "(\\d+)个".r

  private val Scrolls: Map[String, ScrollEffect] = Map(
    "回城" -> ScrollEffect.Town, "地牢逃脱" -> ScrollEffect.Escape, "随机传送" -> ScrollEffect.Random,
    "祝福油" -> ScrollEffect.Bless, "超级祝福油" -> ScrollEffect.SuperBless,
    "修复油" -> ScrollEffect.WeaponRepair(RepairKind.Normal), "战神油" -> ScrollEffect.WeaponRepair(RepairKind.Special),
    "其他" -> ScrollEffect.Other
  )
  private val Jobs: Map[String, Option[Job]] = Map("战士" -> Some(Job.Warrior), "法师" -> Some(Job.Wizard), "道士" -> Some(Job.Taoist), "不限职业" -> None)
  private val Slots: Map[String, List[EquipSlot]] = Map(
    "武器" -> List(EquipSlot.Weapon), "衣服" -> List(EquipSlot.Dress), "头盔" -> List(EquipSlot.Helmet), "项链" -> List(EquipSlot.Necklace),
    "戒指" -> List(EquipSlot.RingL, EquipSlot.RingR), "手镯" -> List(EquipSlot.BraceletL, EquipSlot.BraceletR),
    "靴子" -> List(EquipSlot.Boots), "腰带" -> List(EquipSlot.Belt), "勋章" -> List(EquipSlot.Medal)
  )

  /** 「类别」格子 */
  private def kind(cell: String): Option[ItemKind] = words(cell) match
    case List("药", "回血", Amount(hp), "回魔", Amount(mp))             => Some(ItemKind.Potion(hp, mp, instant = false))
    case List("药", "回血", Amount(hp), "回魔", Amount(mp), "一次回满") => Some(ItemKind.Potion(hp, mp, instant = true))
    case List("卷轴", e) if Scrolls.contains(e)                          => Some(ItemKind.Scroll(Scrolls(e)))
    case List("技能书", j, LevelWord(Level(lv))) if Jobs.contains(j)     => Some(ItemKind.Book(Jobs(j), lv))
    case List("捆装", content, CountWord(Count(n)))                      => Some(ItemKind.Bundle(ItemName(content), n))
    case List("护身符")                                                  => Some(ItemKind.Amulet(None))
    case List("药粉", "绿毒")                                            => Some(ItemKind.Amulet(Some(PoisonKind.Green)))
    case List("药粉", "红毒")                                            => Some(ItemKind.Amulet(Some(PoisonKind.Red)))
    case slot :: powers if Slots.contains(slot) && powers.forall(Powers.contains) && powers.distinct == powers =>
      Some(ItemKind.Equip(Slots(slot), powers.map(Powers).toSet))
    case List("经验", Exp(n))                                             => Some(ItemKind.ExpOrb(n))
    case "材料" :: Pile(s)                                                => Some(ItemKind.Material(s))
    case "其他" :: Pile(s)                                                => Some(ItemKind.Other(s))
    case _                                                               => None

  /** 材料、其他后面的「可叠」（#2011）：不写 = 一件一格 */
  private val PileWord = "可叠"
  private object Pile:
    def unapply(rest: List[String]): Option[Stacking] = rest match
      case Nil            => Some(Stacking.Single)
      case List(PileWord) => Some(Stacking.Pile)
      case _              => None

  private val KindHelp =
    s"药 回血 N 回魔 N [一次回满]、卷轴 ${Scrolls.keys.mkString("|")}、技能书 战士|法师|道士|不限职业 N级、捆装 物品名 N个、护身符、药粉 绿毒、药粉 红毒、" +
      s"${Slots.keys.mkString("、")}（后面可加本领：${Powers.keys.mkString("、")}）、经验 N、材料 [$PileWord]、其他 [$PileWord]"

  private val SpanText = "(0|[1-9][0-9]{0,5})-(0|[1-9][0-9]{0,5})".r

  /** 「下限-上限」格子，空着 = 0-0（照原版，下限可以大于上限，见表头） */
  private[tuning] def span(cell: String): Option[Span] = cell match
    case ""                => Some(Span.zero)
    case SpanText(lo, hi)  => Some(Span(lo.toInt, hi.toInt))
    case _                 => None

  private val Needs: Map[String, Int => Requirement] =
    Map("等级" -> Requirement.Level.apply, "攻击" -> Requirement.Dc.apply, "魔法" -> Requirement.Mc.apply, "道术" -> Requirement.Sc.apply)

  /** 「要求」格子，空着 = 等级 0 */
  private def need(cell: String): Option[Requirement] = words(cell) match
    case Nil                                      => Some(Requirement.Level(0))
    case List(k, Level(v)) if Needs.contains(k)   => Some(Needs(k)(v))
    case _                                        => None

  def decode(s: Sheet): Either[List[String], ItemTable] =
    val r = Reader()
    if s.dataColumns != Columns then
      r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    def dups(col: String) =
      s.rows.groupBy(_(col)).collect { case (k, rows) if rows.size > 1 => r.fail(s"$File：$col $k 写了 ${rows.size} 行（第 ${rows.map(_.line).mkString("、")} 行）") }
    dups(NameCol)
    dups(Num.Id.column)
    def parsed[A](row: Sheet.Row, col: String, help: String, fallback: A)(f: String => Option[A]): A =
      f(row(col)).getOrElse { r.fail(s"$File 第 ${row.line} 行「$col」：只能写$help，现在是「${row(col)}」"); fallback }
    def num(row: Sheet.Row, n: Num): Int =
      if n.blankIsZero && row(n.column).isEmpty then 0
      else r.take(Sheet.int(row, File, n.column, n.lo, n.hi), n.lo.toLong).toInt
    def spanOf(row: Sheet.Row, col: String): Span = parsed(row, col, "「下限-上限」或空着", Span.zero)(span)
    def intOf(row: Sheet.Row, col: String, signed: Boolean): Int =
      if row(col).isEmpty then 0 else r.take(Sheet.int(row, File, col, if signed then -MaxStat else 0, MaxStat), 0L).toInt
    def effects(row: Sheet.Row): ItemEffects =
      val spans = SpanCols.foldLeft(ItemEffects.none)((e, c) => c._2(e, spanOf(row, c._1)))
      IntCols.foldLeft(spans)((e, c) => c._3(e, intOf(row, c._1, c._2)))

    val items = s.rows.map { row =>
      val name = row(NameCol)
      if name.isEmpty then r.fail(s"$File 第 ${row.line} 行：物品名是空的")
      ItemDef(
        id = num(row, Num.Id),
        name = ItemName(name),
        kind = parsed(row, KindCol, KindHelp, ItemKind.Other(Stacking.Single))(kind),
        mode = num(row, Num.Mode),
        shape = num(row, Num.Shape),
        humEffect = Some(num(row, Num.HumEffect)).filter(_ > 0),
        weight = num(row, Num.Weight),
        look = num(row, Num.Look),
        dura = num(row, Num.Dura),
        effects = effects(row),
        requirement = parsed(row, NeedCol, "「等级 N」「攻击 N」「魔法 N」「道术 N」或空着", Requirement.Level(0))(need),
        price = num(row, Num.Price)
      )
    }
    // 材料、其他标了「可叠」的每件要一样：并叠时只留一份持久，带持久（矿石纯度等）的会丢数（#2011）
    items.foreach { d =>
      d.kind match
        case ItemKind.Material(Stacking.Pile) | ItemKind.Other(Stacking.Pile) if d.dura != 0 =>
          r.fail(s"$File：${d.name.value} 标了「$PileWord」，「${Num.Dura.column}」就要空着（叠在一起的每件得一样，现在是 ${d.dura}）")
        case _ => ()
    }
    // 捆装里装的东西要在表里、不能又是捆装
    val byName = items.map(d => d.name -> d).toMap
    items.foreach { d =>
      d.kind match
        case ItemKind.Bundle(c, _) =>
          byName.get(c) match
            case None                                              => r.fail(s"$File：${d.name.value} 是「捆装 ${c.value}」，表里没有「${c.value}」")
            case Some(x) if x.kind.isInstanceOf[ItemKind.Bundle]   => r.fail(s"$File：${d.name.value} 捆的「${c.value}」又是捆装")
            case Some(_)                                           => ()
        case _ => ()
    }
    r.result(ItemTable(items))

  /** 游戏数据里商店货单上的东西都在表里。 */
  def check(t: ItemTable, catalog: Catalog): List[String] =
    catalog.data.shops.flatMap(m => m.goods.map(g => (m.npc, g.name))).distinct.collect {
      case (m, n) if t.item(n).isEmpty => s"$File：游戏数据里商人「$m」卖的「${n.value}」表里没有"
    }

  /**
   * 线上换表不能把可叠的改成不可叠：玩家包里已有的一叠会在进图整理时按不可叠改成 1 个，其余的就丢了（#2011）。
   * 要改先发版把存档里的一叠拆开。
   */
  def unstacked(current: ItemTable, next: ItemTable): List[String] =
    current.all.filter(ItemKind.stacks).flatMap(d => next.item(d.name).filterNot(ItemKind.stacks))
      .map(d => s"$File：换表不能把可叠的「${d.name.value}」改成不可叠（玩家手里的一叠会只剩 1 个；要改先发版处理存档）").toList

  /**
   * 换表新标「可叠」时，玩家手里的已有各件会并成一叠、每件各自的持久丢掉（#2104）：旧表持久不是空的（矿石纯度、装备持久）、
   * 或在挖矿矿石表里的（ores，每块纯度不同）不许改成可叠。旧表持久就是空的（如龙魂）照样能改。
   */
  def stackedLossy(current: ItemTable, next: ItemTable, ores: Set[ItemName]): List[String] =
    current.all.filterNot(ItemKind.stacks).filter(d => d.dura > 0 || ores(d.name))
      .filter(d => next.item(d.name).exists(ItemKind.stacks))
      .map(d => s"$File：换表不能把「${d.name.value}」改成可叠（每件持久/纯度不同，并成一叠会丢掉）").toList

  /**
   * 线上换表时（不重启）不能删掉或改名已有的物品：存档只记物品名，玩家身上、仓库里的旧名物品会认不出来（#1541）。
   * 要删先发版处理存档。返回换上 next 会丢掉的物品名。
   */
  def dropped(current: ItemTable, next: ItemTable): List[String] =
    current.all.map(_.name).filterNot(next.names).map(n => s"$File：换表不能删掉或改名已有的物品「${n.value}」（玩家身上可能有；要删先发版处理存档）").toList
