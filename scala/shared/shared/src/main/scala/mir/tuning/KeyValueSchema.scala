package mir.tuning

import scala.collection.mutable.ListBuffer

/**
 * 键值表（一行一个参数：「键」「值」两列，另加说明、备注列；如 rates.tsv）的通用读法（#1573）。
 * 一张键值表是一个 object 继承它，在对象体里用 int / ints / intSeq / long / flag / decimal / decimals / cell / cells / word / names / choice / choices
 * （#1577 起值不只是数：小数、坐标、名字、名单、代码枚举之一；#1580 加一个名字、一串整数、一串枚举）逐个声明键的名字、类型和允许范围，
 * 几个键合起来才有意义的约束用 constraint / ascending 声明（#1584）。
 * 读的时候列名不对、键重复、不认识的键、缺键、值不合法一次列全；都对再查约束，约束也一次列全。
 * 键由代码认、不能增删：少一行整份不要（免得删错一行某个数悄悄变回原版）。
 *
 * 规则代码不缓存解出来的值，每次用到都从 Tuning.current 取（换表后马上生效），写法是 `Tuning.current.skills(SkillParams.键)`。
 */
abstract class KeyValueSchema(val file: String) extends TableDef:
  type Out = Values
  final def File: String = file

  /** 一个键：名字和怎么从那一行读出 A（带范围检查）。只能由声明它的那张表用（路径相关类型）。 */
  final class Key[A] private[KeyValueSchema] (val name: String, private[KeyValueSchema] val read: Sheet.Row => Either[String, A])

  /** 解出来的全部值，按键取 */
  final class Values private[KeyValueSchema] (private val got: Map[String, Any]):
    def apply[A](k: Key[A]): A = got(k.name).asInstanceOf[A]
    /** 同一张表、每个键的值都一样才相等（测试比两份表时用） */
    override def equals(o: Any): Boolean = o match
      case v: KeyValueSchema#Values => (v.schema eq KeyValueSchema.this) && v.got == got
      case _                        => false
    override def hashCode: Int = got.hashCode
    private def schema: KeyValueSchema = KeyValueSchema.this

  private val declared = ListBuffer.empty[Key[?]]
  private val rules    = ListBuffer.empty[Values => Option[String]]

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

  /** 一串整数（空格分开，至少 min 个，不许重复），每个在 [lo, hi]：如原版物品类型编号的名单 */
  protected final def ints(name: String, lo: Int, hi: Int, min: Int): Key[Set[Int]] =
    declare(name)(row =>
      listOf(row, min)(raw => Sheet.int(Sheet.Row(row.line, Map(KeyValueSchema.ValueCol -> raw)), file, KeyValueSchema.ValueCol, lo, hi).map(_.toInt))
        .flatMap(noDup(row, _)).map(_.toSet)
    )

  /** 一串有先后的整数（空格分开，至少 min 个，不许重复，按写的先后），每个在 [lo, hi]：先后影响结算的名单，如半月弯刀依次打的方向（#1582） */
  protected final def intSeq(name: String, lo: Int, hi: Int, min: Int): Key[Vector[Int]] =
    declare(name)(row =>
      listOf(row, min)(raw => Sheet.int(Sheet.Row(row.line, Map(KeyValueSchema.ValueCol -> raw)), file, KeyValueSchema.ValueCol, lo, hi).map(_.toInt))
        .flatMap(noDup(row, _))
    )

  /** 长整数键（毫秒等），范围 [lo, hi] */
  protected final def long(name: String, lo: Long, hi: Long): Key[Long] =
    declare(name)(row => Sheet.int(row, file, KeyValueSchema.ValueCol, lo, hi))

  /** 开关键：表里写 1 开、0 关 */
  protected final def flag(name: String): Key[Boolean] =
    declare(name)(row => Sheet.int(row, file, KeyValueSchema.ValueCol, 0, 1).map(_ == 1L))

  /** 小数键，范围 [lo, hi] */
  protected final def decimal(name: String, lo: Double, hi: Double): Key[Double] =
    declare(name)(row => Sheet.decimal(row, file, KeyValueSchema.ValueCol, lo, hi))

  /** 一串小数（空格分开，至少 min 个），每个在 [lo, hi] */
  protected final def decimals(name: String, lo: Double, hi: Double, min: Int): Key[Vector[Double]] =
    declare(name)(row => listOf(row, min)(raw => Sheet.decimal(Sheet.Row(row.line, Map(KeyValueSchema.ValueCol -> raw)), file, KeyValueSchema.ValueCol, lo, hi)))

  /** 一个格子坐标：「X,Y」 */
  protected final def cell(name: String): Key[mir.core.Cell] =
    declare(name)(row => KeyValueSchema.cellText(file, row, row(KeyValueSchema.ValueCol)))

  /** 一串格子坐标（「X,Y」空格分开，至少 min 个，按写的先后） */
  protected final def cells(name: String, min: Int): Key[List[mir.core.Cell]] =
    declare(name)(row => listOf(row, min)(KeyValueSchema.cellText(file, row, _)).map(_.toList))

  /**
   * 一串名字（空格分开，至少 min 个，不许重复）：物品名、怪名这类引用，存在不存在由那张表的 check 对着物品表、怪物表查。
   */
  protected final def names(name: String, min: Int): Key[Vector[String]] =
    declare(name)(row => listOf(row, min)(Right(_)).flatMap(noDup(row, _)))

  /** 一个名字（不带空格）：物品名这类引用，存在不存在由那张表的 check 查（#1580） */
  protected final def word(name: String): Key[String] =
    declare(name)(row =>
      val raw = row(KeyValueSchema.ValueCol)
      Either.cond(raw.nonEmpty && !raw.exists(_.isWhitespace), raw, s"$file 第 ${row.line} 行「${KeyValueSchema.ValueCol}」：要写一个名字（不带空格），现在是「$raw」")
    )

  /** 选项键：值是代码里的枚举之一，表里写它的中文名 label */
  protected final def choice[E](name: String, options: Seq[E], label: E => String): Key[E] =
    declare(name)(row =>
      val raw = row(KeyValueSchema.ValueCol)
      options.find(label(_) == raw).toRight(s"$file 第 ${row.line} 行「${KeyValueSchema.ValueCol}」：「$raw」要是 ${options.map(label).mkString("、")} 之一")
    )

  /** 一串选项（空格分开，至少 min 个，不许重复，按写的先后）：每个是代码枚举之一，表里写中文名（#1580） */
  protected final def choices[E](name: String, options: Seq[E], label: E => String, min: Int): Key[Vector[E]] =
    declare(name)(row =>
      listOf(row, min)(raw =>
        options.find(label(_) == raw).toRight(s"$file 第 ${row.line} 行「${KeyValueSchema.ValueCol}」：「$raw」要是 ${options.map(label).mkString("、")} 之一")
      ).flatMap(noDup(row, _))
    )

  private def noDup[A](row: Sheet.Row, xs: Vector[A]): Either[String, Vector[A]] =
    val dup = xs.diff(xs.distinct).distinct
    Either.cond(dup.isEmpty, xs, s"$file 第 ${row.line} 行「${KeyValueSchema.ValueCol}」：${dup.mkString("、")} 写了不止一次")

  private def listOf[A](row: Sheet.Row, min: Int)(each: String => Either[String, A]): Either[String, Vector[A]] =
    val parts = row(KeyValueSchema.ValueCol).split(" ").toVector.filter(_.nonEmpty)
    if parts.size < min then Left(s"$file 第 ${row.line} 行「${KeyValueSchema.ValueCol}」：至少要写 $min 个（空格分开）")
    else
      val got = parts.map(each)
      got.collectFirst { case Left(e) => e }.toLeft(got.collect { case Right(a) => a })

  /**
   * 几个键合起来的约束：ok 为假时报 why（why 能拿到解出来的值，把实际的数写进去）。
   * 例：`constraint(v => v(earlyMs) < v(walkMs))(v => s"earlyMs（${v(earlyMs)}）要小于 walkMs（${v(walkMs)}）")`。
   */
  protected final def constraint(ok: Values => Boolean)(why: Values => String): Unit =
    rules += (v => Option.when(!ok(v))(s"$file：${why(v)}"))

  /** 这些整数键从小到大（可以相等），如纯度门槛、加持久的档 */
  protected final def ascending(keys: Key[Int]*): Unit =
    constraint(v => keys.map(v(_)).sliding(2).forall { case Seq(a, b) => a <= b; case _ => true })(v =>
      s"要 ${keys.map(_.name).mkString(" ≤ ")}（现在是 ${keys.map(v(_)).mkString("、")}）"
    )

  /** 整份读：每个键读得出来，再查约束 */
  final def decode(s: Sheet): Either[List[String], Values] =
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
    r.result(Values(got.toMap)).flatMap { v =>
      rules.toList.flatMap(_(v)) match
        case Nil  => Right(v)
        case errs => Left(errs)
    }

  final def read(s: Sheet, earlier: Tables.Earlier): Either[List[String], Values] = decode(s)

object KeyValueSchema:
  val KeyCol   = "键"
  val ValueCol = "值"

  private val CellText = "(0|[1-9][0-9]{0,4}),(0|[1-9][0-9]{0,4})".r

  /** 「X,Y」→ 格子（半角逗号、不带空格和前导 0） */
  private[tuning] def cellText(file: String, row: Sheet.Row, raw: String): Either[String, mir.core.Cell] = raw match
    case CellText(x, y) => Right(mir.core.Cell(x.toInt, y.toInt))
    case _              => Left(s"$file 第 ${row.line} 行「$ValueCol」：「$raw」不是坐标（写成「X,Y」，如 12,14）")
