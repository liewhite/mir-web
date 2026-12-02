package mir.tuning

import scala.collection.mutable.ListBuffer

/**
 * 键值表（一行一个参数：「键」「值」两列，另加说明、备注列；如 rates.tsv）的通用读法（#1573）。
 * 表的解码器（通常是那张表结果类型的伴生对象）继承它，在对象体里用 int / long / flag 逐个声明键的名字、类型和允许范围，
 * 再用 decodeWith 读：列名不对、键重复、不认识的键、缺键、值不合法一次列全，都对才用 build 拼出结果。
 * 键由代码认、不能增删：少一行整份不要（免得删错一行某个数悄悄变回原版）。
 *
 * 规则代码不缓存解出来的值，每次用到都从 Tuning.current 取（换表后马上生效）。
 */
abstract class KeyValueSchema(val file: String):
  /** 一个键：名字和怎么从那一行读出 A（带范围检查）。只能由声明它的那张表用（路径相关类型）。 */
  final class Key[A] private[KeyValueSchema] (val name: String, private[KeyValueSchema] val read: Sheet.Row => Either[String, A])

  /** 解出来的全部值，按键取 */
  final class Values private[KeyValueSchema] (got: Map[String, Any]):
    def apply[A](k: Key[A]): A = got(k.name).asInstanceOf[A]

  private val declared = ListBuffer.empty[Key[?]]

  /** 声明过的全部键名（按声明顺序） */
  final def keyNames: List[String] = declared.map(_.name).toList

  private def declare[A](name: String)(read: Sheet.Row => Either[String, A]): Key[A] =
    require(!declared.exists(_.name == name), s"$file：键 $name 声明了两次")
    val k = Key(name, read)
    declared += k
    k

  /** 整数键，范围 [lo, hi] */
  protected final def int(name: String, lo: Int, hi: Int): Key[Int] =
    declare(name)(row => Sheet.int(row, file, KeyValueSchema.ValueCol, lo, hi).map(_.toInt))

  /** 长整数键（毫秒等），范围 [lo, hi] */
  protected final def long(name: String, lo: Long, hi: Long): Key[Long] =
    declare(name)(row => Sheet.int(row, file, KeyValueSchema.ValueCol, lo, hi))

  /** 开关键：表里写 1 开、0 关 */
  protected final def flag(name: String): Key[Boolean] =
    declare(name)(row => Sheet.int(row, file, KeyValueSchema.ValueCol, 0, 1).map(_ == 1L))

  /** 整份读：都对才 build。 */
  protected final def decodeWith[A](s: Sheet)(build: Values => A): Either[List[String], A] =
    import KeyValueSchema.{KeyCol, ValueCol}
    val r = Reader()
    if s.dataColumns != Vector(KeyCol, ValueCol) then
      r.fail(s"$file：列名要是「$KeyCol、$ValueCol」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    val byKey = s.rows.groupBy(_(KeyCol))
    byKey.collect { case (k, rows) if rows.size > 1 => r.fail(s"$file：键 $k 写了 ${rows.size} 行（第 ${rows.map(_.line).mkString("、")} 行）") }
    val known = keyNames.toSet
    byKey.keys.filterNot(known).toList.sorted.foreach(k => r.fail(s"$file：不认识的键「$k」"))
    val got = declared.toList.flatMap { k =>
      byKey.get(k.name).flatMap(_.headOption) match
        case None      => r.fail(s"$file：缺键 ${k.name}"); None
        case Some(row) => k.read(row).fold(e => { r.fail(e); None }, v => Some(k.name -> v))
    }
    r.result(build(Values(got.toMap)))

object KeyValueSchema:
  val KeyCol   = "键"
  val ValueCol = "值"
