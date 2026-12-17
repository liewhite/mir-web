package mir.tuning

import mir.core.Gold
import mir.model.Sex

/** 头发画在哪个图库（hairstyles.tsv「图库」列写图库名）：1.76 原版 Hair、原版后期的 hair2（卷发、帽子头盔，#2095） */
enum HairLib(val label: String):
  case Hair  extends HairLib("hair")
  case Hair2 extends HairLib("hair2")

/**
 * 一款发型（hairstyles.tsv 的一行，#2095）：编号是存档里角色的 hair，图库里第几套按性别分（每套 600 帧，同身子），
 * price 是理发师换成这款收的金币（每款各自定价，用户 12-17 定），状态窗人形上头发的图（prguse 帧号）没有为空（新款没有原版图，状态窗不画头）。
 */
final case class Hairstyle(id: Int, name: String, lib: HairLib, maleSet: Int, femaleSet: Int, price: Gold, stateMale: Option[Int], stateFemale: Option[Int]):
  def set(sex: Sex): Int = sex match
    case Sex.Male   => maleSet
    case Sex.Female => femaleSet
  def statePic(sex: Sex): Option[Int] = sex match
    case Sex.Male   => stateMale
    case Sex.Female => stateFemale

/**
 * 发型表 hairstyles.tsv（#2095，用户 12-17 定）：一行一款，编号从 0 起连续（0 光头；1、2 是原版两款，老存档和新角色用的就是它们）。
 * 规则见 mir.rules.Barber；理发师是 npcs.tsv 里功能「理发」的 NPC。
 */
final case class HairstyleTable(styles: Vector[Hairstyle]):
  def apply(id: Int): Option[Hairstyle] = styles.lift(id)

object HairstyleTable extends TableOf[HairstyleTable]:
  val File = "hairstyles.tsv"
  private val IdCol      = "编号"
  private val NameCol    = "名字"
  private val LibCol     = "图库"
  private val MaleCol    = "男套号"
  private val FemaleCol  = "女套号"
  private val PriceCol   = "价钱"
  private val StateMCol  = "状态窗男"
  private val StateFCol  = "状态窗女"
  private val Columns    = Vector(IdCol, NameCol, LibCol, MaleCol, FemaleCol, PriceCol, StateMCol, StateFCol)
  /** 最多几款（#2104）：挑发型面板一屏 2 行 × 6 款、不翻页，再多压住底栏；线上换表又不许删款 */
  private val MaxStyles  = 12
  private val MaxSet     = 99
  private val MaxPic     = 9999
  private val MaxGold    = 2_000_000_000L
  /** 新角色、人机用到的编号（Character.fresh 写 1，Bots 随机 1、2）：表里一定要有 */
  private val Required   = 2

  def decode(s: Sheet): Either[List[String], HairstyleTable] =
    val r = Reader()
    if s.dataColumns != Columns then
      r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    val styles = Sheet.ladder(s, File, IdCol, 0, MaxStyles - 1, r) { row =>
      if row(NameCol).isEmpty then r.fail(s"$File 第 ${row.line} 行：「$NameCol」是空的")
      val lib = HairLib.values.find(_.label == row(LibCol)).getOrElse {
        r.fail(s"$File 第 ${row.line} 行「$LibCol」：「${row(LibCol)}」要是 ${HairLib.values.map(_.label).mkString("、")} 之一")
        HairLib.Hair
      }
      def pic(col: String): Option[Int] =
        Option.when(row(col).nonEmpty)(r.take(Sheet.int(row, File, col, 0, MaxPic), 0L).toInt)
      Hairstyle(
        id = Sheet.intText(row(IdCol)).fold(0)(_.toInt),
        name = row(NameCol),
        lib = lib,
        maleSet = r.take(Sheet.int(row, File, MaleCol, 0, MaxSet), 0L).toInt,
        femaleSet = r.take(Sheet.int(row, File, FemaleCol, 0, MaxSet), 0L).toInt,
        price = Gold(r.take(Sheet.int(row, File, PriceCol, 0, MaxGold), 0L).toInt),
        stateMale = pic(StateMCol),
        stateFemale = pic(StateFCol)
      )
    }
    if styles.size <= Required then r.fail(s"$File：编号 0～$Required 都要有（新角色用 1，人机随机用 1、2）")
    styles.groupBy(_.name).collect { case (n, v) if v.size > 1 => r.fail(s"$File：名字「$n」写了 ${v.size} 次") }
    r.result(HairstyleTable(styles))

  /** 存档里的角色记着编号：线上换表不许删掉已有的款（改名、改图、改价钱可以） */
  override def swapErrors(current: Tables, next: Tables): List[String] =
    val (was, now) = (current(HairstyleTable).styles.size, next(HairstyleTable).styles.size)
    Option.when(now < was)(s"$File：不能删掉已有的发型（现在 $was 款，新表 $now 款），存档里的角色可能正用着").toList
