package mir.tuning

import mir.model.Job

/**
 * 极品（#1656，用户 12-04 定，取代原版 UpgradeRandom* 的逐项掷骰）：怪物爆出的装备先按 upgrade-points.tsv 掷「总点数」，
 * 再按 upgrade-stats.tsv 把点数一点一点分给这件能出的属性（每次按权重在付得起的属性里挑一个，扣它的价格，花光或一项都付不起为止）。
 * 持久照旧单独掷（upgrade-dura.tsv）。规则在 mir.rules.RandomUpgrade。
 */

/**
 * 能出极品的部位：哪些原版物品类型（StdMode，物品表「原版类型」列）算这个部位。表里写 label：名字加类型号，如「项链(20,24)」（#1584）。
 * 项链(21)、戒指(23) 是 #1655 照原版按防御魔防栏的含义拆出来的，#1656 起属性能不能出由 upgrade-stats.tsv 按部位配，分法沿用。
 */
enum UpgradePart(name: String, val modes: List[Int]):
  case Weapon     extends UpgradePart("武器", List(5, 6))
  case Dress      extends UpgradePart("衣服", List(10, 11))
  case Necklace19 extends UpgradePart("项链", List(19))
  case Necklace   extends UpgradePart("项链", List(20, 24))
  case Necklace21 extends UpgradePart("项链", List(21))
  case Bracelet   extends UpgradePart("手镯", List(26))
  case Ring       extends UpgradePart("戒指", List(22))
  case Ring23     extends UpgradePart("戒指", List(23))
  case Helmet     extends UpgradePart("头盔", List(15))

  /** 表里「部位」的写法 */
  def label: String = s"$name(${modes.mkString(",")})"

object UpgradePart:
  /** 这种原版物品类型算哪个部位；不是能出极品的装备为 None */
  def ofMode(mode: Int): Option[UpgradePart] = values.find(_.modes.contains(mode))

/** 极品能分到的属性（和物品表的属性列同名）。哪些是职业属性（只出在本职业的装备上）写在 upgrade-stats.tsv 的「职业」列（规则见 mir.rules.RandomUpgrade）。 */
enum UpgradeStat(val label: String):
  case Dc          extends UpgradeStat("攻击")
  case Mc          extends UpgradeStat("魔法")
  case Sc          extends UpgradeStat("道术")
  case Ac          extends UpgradeStat("防御")
  case Mac         extends UpgradeStat("魔防")
  case Speed       extends UpgradeStat("攻速")
  case Hit         extends UpgradeStat("准确")
  case Agility     extends UpgradeStat("敏捷")
  case Luck        extends UpgradeStat("幸运")
  case MagicAvoid  extends UpgradeStat("魔法躲避")
  case PoisonAvoid extends UpgradeStat("毒物躲避")
  // 强度（武器少磨持久）不是极品属性，不出也不算点数（用户 12-04 15:27 定：别让它占了极品加成）

object UpgradeStat:
  /** 协议里按名字（铁匠强化选的属性，#1661） */
  given zio.json.JsonCodec[UpgradeStat] = mir.core.EnumCodec.byName(values, _.toString)

/**
 * 算好几个职业的装备（谁都能穿的道士头盔、金戒指、降妖除魔戒指等）掷极品时，职业属性（攻击/准确、魔法、道术）怎么出（economy.tsv 的 upgradeSharedGearJobs，#2218）。
 * 规则见 mir.rules.RandomUpgrade.eligible。
 */
enum SharedGearJobs(val label: String):
  /** 先在算的职业里随便定一个，职业属性只出这个职业的（用户 12-21 定，#2218） */
  case PickOne extends SharedGearJobs("先定一个")
  /** 算的几个职业的属性都能出、一件里可能混着（#1656 原做法） */
  case Mixed extends SharedGearJobs("混出")

/**
 * 总点数表 upgrade-points.tsv：一列一套机会，第 i 个是掷出 i + 1 点的机会（十万分之），剩下的机会不加。
 * 第一列「普通」管别的地方；其余每列以场所（manor.tsv 的列名）命名，怪死在那个场所的图上就用那一列（#2216 烧钱图，用户 12-21 定）。
 */
final case class UpgradePointsTable(columns: Vector[(String, Vector[Int])]):
  /** 怪死在某场所（场所名）时用的那套机会；不是场所或没单写的用「普通」 */
  def chances(venue: Option[String]): Vector[Int] =
    venue.flatMap(n => columns.collectFirst { case (`n`, c) => c }).getOrElse(columns.head._2)
  /** 单写了机会的场所名 */
  def venues: Vector[String] = columns.drop(1).map(_._1)

object UpgradePointsTable extends TableOf[UpgradePointsTable]:
  val File = "upgrade-points.tsv"
  /** 机会的单位：十万分之 */
  val Denominator = 100_000
  private val PointsCol = "点数"
  /** 第一列：不在单写的场所里时用 */
  val BaseCol           = "普通"
  private val MaxPoints = 100

  def decode(s: Sheet): Either[List[String], UpgradePointsTable] =
    val r = Reader()
    if s.dataColumns.take(2) != Vector(PointsCol, BaseCol) then
      r.fail(s"$File：列名要是「$PointsCol、$BaseCol」再加各场所一列一个（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    val columns = s.dataColumns.drop(1).map { col =>
      val chances = Sheet.ladder(s, File, PointsCol, from = 1, upTo = MaxPoints, r) { row =>
        r.take(Sheet.int(row, File, col, 0, Denominator), 0L).toInt
      }
      if chances.sum > Denominator then r.fail(s"$File「$col」列：机会合计 ${chances.sum} 超过 $Denominator（十万分之）")
      col -> chances
    }
    r.result(UpgradePointsTable(columns))

  /** 除「普通」外的列要是 manor.tsv 里的场所 */
  override def verify(t: Tables, catalog: mir.data.Catalog): List[String] =
    val known = ManorParams.venues(t(ManorParams)).map(_._1).toSet
    t(this).venues.filterNot(known).map(n => s"$File：「$n」列不是 ${ManorParams.file} 里的场所（列名要和场所名一样）").toList

/** 一种属性：1 点花几点总点数、被挑中的相对机会、算哪个职业的属性（None = 通用）、哪些部位能出 */
final case class UpgradeStatRule(price: Int, weight: Int, job: Option[Job], parts: Set[UpgradePart])

/** 属性表 upgrade-stats.tsv：每种属性一行 */
final case class UpgradeStatTable(rules: Map[UpgradeStat, UpgradeStatRule]):
  def apply(s: UpgradeStat): UpgradeStatRule = rules(s)

object UpgradeStatTable extends TableOf[UpgradeStatTable]:
  val File = "upgrade-stats.tsv"
  private val StatCol   = "属性"
  private val PriceCol  = "价格"
  private val WeightCol = "权重"
  private val JobCol    = "职业"
  private val Columns   = Vector(StatCol, PriceCol, WeightCol, JobCol) ++ UpgradePart.values.map(_.label)
  /** 部位格写它 = 这个部位能出 */
  val Yes = "出"
  private val MaxPrice  = 100
  private val MaxWeight = 1_000_000

  def decode(s: Sheet): Either[List[String], UpgradeStatTable] =
    val r = Reader()
    if s.dataColumns != Columns then
      r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    val rules = Sheet.rowPerKey(s, File, StatCol, UpgradeStat.values.toSeq, _.label, r) { row =>
      val parts = UpgradePart.values.filter { p =>
        row(p.label) match
          case Yes => true
          case ""  => false
          case x   => r.fail(s"$File 第 ${row.line} 行「${p.label}」：「$x」要写「$Yes」或空着"); false
      }.toSet
      val job = row(JobCol) match
        case "" => None
        case x =>
          val j = Job.values.find(_.label == x)
          if j.isEmpty then r.fail(s"$File 第 ${row.line} 行「$JobCol」：「$x」要写 ${Job.values.map(_.label).mkString("、")} 之一或空着（通用）")
          j
      UpgradeStatRule(
        r.take(Sheet.int(row, File, PriceCol, 1, MaxPrice), 1L).toInt,
        r.take(Sheet.int(row, File, WeightCol, 0, MaxWeight), 0L).toInt,
        job,
        parts
      )
    }
    r.result(UpgradeStatTable(rules))

/**
 * 极品持久表 upgrade-dura.tsv（#1656 前是 random-upgrade.tsv 的「持久」项，掷法不变）：怪物爆出的装备 1/economy.tsv 的 upgradeMonOdds
 * 机会掷一次加持久：先连续掷「每次 1/几」最多「掷几次」次，中几次就几档；再掷「机会分子/机会分母」，中了加 (档 + 1) × 每档 点持久。
 */
final case class UpgradeDuraRoll(count: Int, ran: Int, num: Int, den: Int, step: Int)

final case class UpgradeDuraTable(rolls: Map[UpgradePart, UpgradeDuraRoll]):
  def apply(p: UpgradePart): UpgradeDuraRoll = rolls(p)

object UpgradeDuraTable extends TableOf[UpgradeDuraTable]:
  val File = "upgrade-dura.tsv"
  private val PartCol  = "部位"
  private val CountCol = "掷几次"
  private val RanCol   = "每次1/几"
  private val NumCol   = "机会分子"
  private val DenCol   = "机会分母"
  private val StepCol  = "每档"
  private val Columns  = Vector(PartCol, CountCol, RanCol, NumCol, DenCol, StepCol)

  def decode(s: Sheet): Either[List[String], UpgradeDuraTable] =
    val r = Reader()
    if s.dataColumns != Columns then
      r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    val rolls = Sheet.rowPerKey(s, File, PartCol, UpgradePart.values.toSeq, _.label, r) { row =>
      def n(col: String, lo: Int, hi: Int): Int = r.take(Sheet.int(row, File, col, lo, hi), lo.toLong).toInt
      val roll = UpgradeDuraRoll(n(CountCol, 0, 100), n(RanCol, 1, 100_000), n(NumCol, 0, 1_000_000), n(DenCol, 1, 1_000_000), n(StepCol, 0, 1_000))
      if roll.num > roll.den then r.fail(s"$File 第 ${row.line} 行：机会分子 ${roll.num} 大于分母 ${roll.den}")
      roll
    }
    r.result(UpgradeDuraTable(rolls))
