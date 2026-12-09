package mir.tuning

import mir.data.Catalog

/**
 * 一张数值表的登记项（#1584）：文件名、怎么解码、解好后怎么和别的表、游戏数据对。
 * 加一张表：写一个 object 继承它（多行多列的表继承 TableOf，键值表继承 KeyValueSchema），在 Tables.Registry 里加一行，tables/ 下放文件；
 * 规则代码用 `Tuning.current(那个 object)` 取（常用的表在 Tables 上另有同名的取值方法，只是简写）。
 */
trait TableDef:
  /** 解出来的东西 */
  type Out
  /** 表的文件名（tables/ 下） */
  def File: String

  /**
   * 解码这一张。earlier 是登记顺序里排在前面、已经解好的表：要用别的表才解得开的（传送菜单的城市行落在地图表的城上）从它取；
   * 取不到（那张表自己解不开）返回 Left(Nil)，只报那张表的错。
   */
  def read(s: Sheet, earlier: Tables.Earlier): Either[List[String], Out]

  /** 整份都解好后，和别的表、游戏数据对一遍（物品名、怪名在不在表里，坐标在不在图内……）；空表示没问题 */
  def verify(t: Tables, catalog: Catalog): List[String] = Nil

  /**
   * 线上不重启换表时（current 换成 next）这张表不许的改动：表本身没错，但会和已有的存档、在场的东西对不上
   * （删或改名已有物品、改召唤品种的怪名）。空表示可以换。开服用内置表或新版程序不查（发版时另行处理存档）。
   */
  def swapErrors(current: Tables, next: Tables): List[String] = Nil

  /** 在 Tables.Registry 里排第几（没登记为 -1）：Tables 按它取解好的表（#1869） */
  private[tuning] final lazy val slot: Int = Tables.Registry.indexOf(this)

/** 自己就能解开的表（不用先解别的表） */
abstract class TableOf[A] extends TableDef:
  type Out = A
  def decode(s: Sheet): Either[List[String], A]
  final def read(s: Sheet, earlier: Tables.Earlier): Either[List[String], A] = decode(s)
