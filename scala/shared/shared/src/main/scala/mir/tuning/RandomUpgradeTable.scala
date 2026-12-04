package mir.tuning

/**
 * 极品表 random-upgrade.tsv（#1576，#1572 第 4 批）：怪物爆出的装备进入随机升级后（总机会是 economy.tsv 的 upgradeMonOdds），
 * 每个部位的每一项怎么掷（原版 GameItemSystem.cs UpgradeRandom*）：
 * 先掷档：连续掷「每次 1/几」最多「掷几次」次，中几次就几档；再掷「机会分子/机会分母」，中了加 (档 + 加值起) ÷ 加值除数（向下取整）× 每档。
 * 部位、项的先后由代码定（mir.rules.RandomUpgrade：掷骰的先后照原版），这里每个部位要写的项见 Part.items，每项正好一行；
 * 不掷的项（如戒指(22) 的防御魔防）「掷几次」写「不掷」、其余数字格空着（#1581 起显式写，不再靠漏写一行表示不掷）。
 */
object RandomUpgradeTable extends TableOf[RandomUpgradeTable]:
  val File = "random-upgrade.tsv"

  /**
   * 部位：哪些原版物品类型（StdMode，物品表「原版类型」列）算这个部位、掷哪几项（照原版 UpgradeRandom* 的分法）。
   * 表里「部位」写 label：名字加类型号，如「项链(20,24)」（#1584：原来写「项链」「项链19」看不出包含哪些类型）。
   * 防具类先掷的两项是原版物品表防御、魔防两栏在这个部位的真实含义（#1655 起写真实属性名；原版同一个 UpgradeRandomNecklace
   * 管 20、21、24 三种，21 的两栏是体力恢复、魔法恢复，所以拆成「项链(20,24)」「项链(21)」两个部位，掷法相同）。
   */
  enum Part(name: String, val modes: List[Int], val items: List[Item]):
    case Weapon     extends Part("武器", List(5, 6), List(Item.Dc, Item.Speed, Item.Mc, Item.Sc, Item.Hit, Item.Dura, Item.Strength))
    case Dress      extends Part("衣服", List(10, 11), Part.gear(Item.Ac, Item.Mac))
    case Necklace19 extends Part("项链", List(19), Part.gear(Item.MagicAvoid, Item.Luck))
    case Necklace   extends Part("项链", List(20, 24), Part.gear(Item.Hit, Item.Agility))
    case Necklace21 extends Part("项链", List(21), Part.gear(Item.HpRegen, Item.MpRegen))
    case Bracelet   extends Part("手镯", List(26), Part.gear(Item.Ac, Item.Mac))
    case Ring       extends Part("戒指", List(22), Part.gear(Item.Ac, Item.Mac))
    case Ring23     extends Part("戒指", List(23), Part.gear(Item.PoisonAvoid, Item.PoisonRegen))
    case Helmet     extends Part("头盔", List(15), Part.gear(Item.Ac, Item.Mac))

    /** 表里「部位」的写法 */
    def label: String = s"$name(${modes.mkString(",")})"

  object Part:
    /** 防具类的项（掷的先后照原版）：先掷原版防御栏、魔防栏在这个部位的属性 */
    private def gear(first: Item, second: Item): List[Item] = List(first, second, Item.Dc, Item.Mc, Item.Sc, Item.Dura)

    /** 这种原版物品类型算哪个部位；不是能出极品的装备为 None */
    def ofMode(mode: Int): Option[Part] = values.find(_.modes.contains(mode))

  enum Item(val label: String):
    case Ac          extends Item("防御")
    case Mac         extends Item("魔防")
    case Dc          extends Item("攻击")
    case Mc          extends Item("魔法")
    case Sc          extends Item("道术")
    case Hit         extends Item("准确")
    case Agility     extends Item("敏捷")
    case Speed       extends Item("攻速")
    case Luck        extends Item("幸运")
    case MagicAvoid  extends Item("魔法躲避")
    case PoisonAvoid extends Item("毒物躲避")
    case HpRegen     extends Item("体力恢复")
    case MpRegen     extends Item("魔法恢复")
    case PoisonRegen extends Item("中毒恢复")
    case Strength    extends Item("强度")
    /** 每档写的是显示的点数 */
    case Dura        extends Item("持久")

  /** 一项怎么掷 */
  final case class Roll(count: Int, ran: Int, num: Int, den: Int, from: Int, div: Int, step: Int)

  private val PartCol  = "部位"
  private val ItemCol  = "项"
  private val CountCol = "掷几次"
  private val RanCol   = "每次1/几"
  private val NumCol   = "机会分子"
  private val DenCol   = "机会分母"
  private val FromCol  = "加值起"
  private val DivCol   = "加值除数"
  private val StepCol  = "每档"
  private val Columns  = Vector(PartCol, ItemCol, CountCol, RanCol, NumCol, DenCol, FromCol, DivCol, StepCol)
  /** 「掷几次」写它 = 这项不掷 */
  val Skip = "不掷"

  def decode(s: Sheet): Either[List[String], RandomUpgradeTable] =
    val r = Reader()
    if s.dataColumns != Columns then
      r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    val parts = Part.values.map(p => p.label -> p).toMap
    val items = Item.values.map(i => i.label -> i).toMap
    val rows = s.rows.flatMap { row =>
      def n(col: String, lo: Int, hi: Int): Int = r.take(Sheet.int(row, File, col, lo, hi), lo.toLong).toInt
      (parts.get(row(PartCol)), items.get(row(ItemCol))) match
        case (None, _) =>
          r.fail(s"$File 第 ${row.line} 行：「$PartCol」是「${row(PartCol)}」，要是 ${Part.values.map(_.label).mkString("、")} 之一"); None
        case (_, None) =>
          r.fail(s"$File 第 ${row.line} 行：「$ItemCol」是「${row(ItemCol)}」，要是 ${Item.values.map(_.label).mkString("、")} 之一"); None
        case (Some(p), Some(i)) if !p.items.contains(i) =>
          r.fail(s"$File 第 ${row.line} 行：${p.label}没有「${i.label}」这一项（只有 ${p.items.map(_.label).mkString("、")}）"); None
        case (Some(p), Some(i)) if row(CountCol) == Skip =>
          val filled = Columns.drop(3).filter(row(_).nonEmpty)
          if filled.nonEmpty then r.fail(s"$File 第 ${row.line} 行：「$CountCol」写了「$Skip」，${filled.mkString("、")}要空着")
          Some(((p, i), row.line, None))
        case (Some(p), Some(i)) =>
          val den  = n(DenCol, 1, 1_000_000)
          val roll = Roll(n(CountCol, 0, 100), n(RanCol, 1, 100_000), n(NumCol, 0, 1_000_000), den, n(FromCol, 0, 100), n(DivCol, 1, 100), n(StepCol, 0, 1_000))
          if roll.num > den then r.fail(s"$File 第 ${row.line} 行：机会分子 ${roll.num} 大于分母 $den")
          Some(((p, i), row.line, Some(roll)))
    }
    rows.groupBy(_._1).collect { case ((p, i), xs) if xs.size > 1 => r.fail(s"$File：${p.label}的${i.label}写了 ${xs.size} 行（第 ${xs.map(_._2).mkString("、")} 行）") }
    val got = rows.map(x => x._1 -> x._3).toMap
    Part.values.foreach { p =>
      val missing = p.items.filterNot(i => got.contains((p, i)))
      if missing.nonEmpty then r.fail(s"$File：${p.label}缺 ${missing.map(_.label).mkString("、")}（不掷的也要写一行，「$CountCol」写「$Skip」）")
    }
    r.result(RandomUpgradeTable(got))

/** 极品表：部位 × 项 → 怎么掷（None = 表里写了「不掷」） */
final case class RandomUpgradeTable(rolls: Map[(RandomUpgradeTable.Part, RandomUpgradeTable.Item), Option[RandomUpgradeTable.Roll]]):
  def apply(p: RandomUpgradeTable.Part, i: RandomUpgradeTable.Item): Option[RandomUpgradeTable.Roll] = rolls.get((p, i)).flatten
