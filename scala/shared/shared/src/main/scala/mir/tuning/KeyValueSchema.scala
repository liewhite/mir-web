package mir.tuning

import scala.collection.mutable.ListBuffer

/**
 * 按键读的表的通用读法（#1573）：一行一个参数，「键」列认是哪个参数，另加说明、备注列。两种：
 *  - 键值表 KeyValueSchema：只有一列「值」（如 rates.tsv）；
 *  - 宽表 StyledKeySchema（#1707）：一种变体一列（如人机打法表 bot-tactics.tsv 一种风格一列），第一列是基准，其余列的空格子照基准。
 * 一张表是一个 object 继承它，在对象体里用 int / ints / intSeq / perLevel / long / optInt / flag / decimal / decimals / cell / cells / word / names / choice / choices / tokens
 * （#1577 起值不只是数：小数、坐标、名字、名单、代码枚举之一；#1580 加一个名字、一串整数、一串枚举）逐个声明键的名字、类型和允许范围，
 * 几个键合起来才有意义的约束用 constraint / ascending 声明（#1584）。
 * 读的时候列名不对、键重复、不认识的键、缺键、值不合法一次列全；都对再查约束，约束也一次列全。
 * 键由代码认、不能增删：少一行整份不要（免得删错一行某个数悄悄变回原版）。
 *
 * 规则代码不缓存解出来的值，每次用到都从 Tuning.current 取（换表后马上生效），写法是 `Tuning.current.skills(SkillParams.键)`。
 */
abstract class KeySchema(val file: String) extends TableDef:
  final def File: String = file

  /** 一个键：名字和怎么从那一行的某一列读出 A（带范围检查）。只能由声明它的那张表用（路径相关类型）。 */
  final class Key[A] private[KeySchema] (val name: String, private[KeySchema] val read: (Sheet.Row, String) => Either[String, A], private[KeySchema] val slot: Int)

  /** 解出来的全部值，按键取 */
  final class Values private[KeySchema] (private[KeySchema] val got: Map[String, Any]):
    /**
     * 按键的声明序号排好的值：规则每步要取表值几十万次，按序号取数组免得每次按键名查哈希表（#1869 线上取样里查表约占游戏线程一成）。
     * 只在全部键声明完之后解码时才建 Values，所以序号都在；万一没有（null）退回按名字查。
     */
    private val bySlot: Array[AnyRef] = declared.iterator.map(k => got.get(k.name).fold(null: AnyRef)(_.asInstanceOf[AnyRef])).toArray
    def apply[A](k: Key[A]): A =
      val v = if k.slot < bySlot.length then bySlot(k.slot) else null
      (if v eq null then got(k.name) else v).asInstanceOf[A]
    /** 同一张表、每个键的值都一样才相等（测试比两份表时用） */
    override def equals(o: Any): Boolean = o match
      case v: KeySchema#Values => (v.schema eq KeySchema.this) && v.got == got
      case _                        => false
    override def hashCode: Int = got.hashCode
    private def schema: KeySchema = KeySchema.this

  private val declared = ListBuffer.empty[Key[?]]
  private val rules    = ListBuffer.empty[Values => Option[String]]

  /** 声明过的全部键名（按声明顺序） */
  final def keyNames: List[String] = declared.map(_.name).toList

  private def declare[A](name: String)(read: (Sheet.Row, String) => Either[String, A]): Key[A] =
    require(!declared.exists(_.name == name), s"$file：键 $name 声明了两次")
    val k = Key(name, read, declared.size)
    declared += k
    k

  /** 整数键，范围 [lo, hi] */
  protected final def int(name: String, lo: Int, hi: Int): Key[Int] =
    declare(name)((row, col) => Sheet.int(row, file, col, lo, hi).map(_.toInt))

  /** 一串整数（空格分开，至少 min 个，不许重复），每个在 [lo, hi]：如原版物品类型编号的名单 */
  protected final def ints(name: String, lo: Int, hi: Int, min: Int): Key[Set[Int]] =
    declare(name)((row, col) =>
      listOf(row, col, min)(raw => Sheet.int(Sheet.Row(row.line, Map(col -> raw)), file, col, lo, hi).map(_.toInt))
        .flatMap(noDup(row, col, _)).map(_.toSet)
    )

  /** 一串有先后的整数（空格分开，至少 min 个，不许重复，按写的先后），每个在 [lo, hi]：先后影响结算的名单，如半月弯刀依次打的方向（#1582） */
  protected final def intSeq(name: String, lo: Int, hi: Int, min: Int): Key[Vector[Int]] =
    declare(name)((row, col) =>
      listOf(row, col, min)(raw => Sheet.int(Sheet.Row(row.line, Map(col -> raw)), file, col, lo, hi).map(_.toInt))
        .flatMap(noDup(row, col, _))
    )

  /**
   * 技能每一级一个整数（空格分开，从 0 级写到最高级，正好 Skill.MaxLevel + 1 个，可以重复），每个在 [lo, hi]：
   * 原版按等级查数组的数，如狮子吼各级吓住几秒、多大范围（#1764）
   */
  protected final def perLevel(name: String, lo: Int, hi: Int): Key[Vector[Int]] =
    val levels = mir.model.Skill.MaxLevel + 1
    declare(name)((row, col) =>
      listOf(row, col, levels)(raw => Sheet.int(Sheet.Row(row.line, Map(col -> raw)), file, col, lo, hi).map(_.toInt))
        .filterOrElse(_.size == levels, s"$file 第 ${row.line} 行「${col}」：要从 0 级写到 ${levels - 1} 级，正好 $levels 个（空格分开）")
    )

  /** 整数键，范围 [lo, hi]，或写 none 这个词表示不设（None；如人机挑招锐度写「最高」= 不抽签，#1851） */
  protected final def optInt(name: String, lo: Int, hi: Int, none: String): Key[Option[Int]] =
    declare(name)((row, col) =>
      if row(col) == none then Right(None)
      else Sheet.int(row, file, col, lo, hi).map(v => Some(v.toInt)).left.map(e => s"$e（或写「$none」）")
    )

  /** 长整数键（毫秒等），范围 [lo, hi] */
  protected final def long(name: String, lo: Long, hi: Long): Key[Long] =
    declare(name)((row, col) => Sheet.int(row, file, col, lo, hi))

  /** 开关键：表里写 1 开、0 关 */
  protected final def flag(name: String): Key[Boolean] =
    declare(name)((row, col) => Sheet.int(row, file, col, 0, 1).map(_ == 1L))

  /** 小数键，范围 [lo, hi] */
  protected final def decimal(name: String, lo: Double, hi: Double): Key[Double] =
    declare(name)((row, col) => Sheet.decimal(row, file, col, lo, hi))

  /** 一串小数（空格分开，至少 min 个），每个在 [lo, hi] */
  protected final def decimals(name: String, lo: Double, hi: Double, min: Int): Key[Vector[Double]] =
    declare(name)((row, col) => listOf(row, col, min)(raw => Sheet.decimal(Sheet.Row(row.line, Map(col -> raw)), file, col, lo, hi)))

  /** 一个格子坐标：「X,Y」 */
  protected final def cell(name: String): Key[mir.core.Cell] =
    declare(name)((row, col) => KeyValueSchema.cellText(file, row, col, row(col)))

  /** 一串格子坐标（「X,Y」空格分开，至少 min 个，按写的先后） */
  protected final def cells(name: String, min: Int): Key[List[mir.core.Cell]] =
    declare(name)((row, col) => listOf(row, col, min)(KeyValueSchema.cellText(file, row, col, _)).map(_.toList))

  /**
   * 一串名字（空格分开，至少 min 个，不许重复）：物品名、怪名这类引用，存在不存在由那张表的 check 对着物品表、怪物表查。
   */
  protected final def names(name: String, min: Int): Key[Vector[String]] =
    declare(name)((row, col) => listOf(row, col, min)(Right(_)).flatMap(noDup(row, col, _)))

  /** 一个名字（不带空格）：物品名这类引用，存在不存在由那张表的 check 查（#1580） */
  protected final def word(name: String): Key[String] =
    declare(name)((row, col) =>
      val raw = row(col)
      Either.cond(raw.nonEmpty && !raw.exists(_.isWhitespace), raw, s"$file 第 ${row.line} 行「${col}」：要写一个名字（不带空格），现在是「$raw」")
    )

  /** 一个网址（https:// 开头、不带空格），或写 none 这个词表示没有（None；如游戏里通往排行榜、数值表页面的键，没填就不显示那个键，#1866） */
  protected final def optUrl(name: String, none: String): Key[Option[String]] =
    declare(name)((row, col) =>
      val raw = row(col)
      if raw == none then Right(None)
      else
        Either.cond(
          raw.startsWith("https://") && !raw.exists(_.isWhitespace),
          Some(raw),
          s"$file 第 ${row.line} 行「${col}」：要写 https:// 开头的网址（不带空格）或「$none」，现在是「$raw」"
        )
    )

  /** 一段给玩家看的文字（不能空；#1759 花钱进的场所的介绍） */
  protected final def text(name: String): Key[String] =
    declare(name)((row, col) =>
      val raw = row(col)
      Either.cond(raw.nonEmpty, raw, s"$file 第 ${row.line} 行「${col}」：要写一段文字，现在是空的")
    )

  /** 选项键：值是代码里的枚举之一，表里写它的中文名 label */
  protected final def choice[E](name: String, options: Seq[E], label: E => String): Key[E] =
    declare(name)((row, col) =>
      val raw = row(col)
      options.find(label(_) == raw).toRight(s"$file 第 ${row.line} 行「${col}」：「$raw」要是 ${options.map(label).mkString("、")} 之一")
    )

  /** 一串选项（空格分开，至少 min 个，不许重复，按写的先后）：每个是代码枚举之一，表里写中文名（#1580） */
  protected final def choices[E](name: String, options: Seq[E], label: E => String, min: Int): Key[Vector[E]] =
    declare(name)((row, col) =>
      listOf(row, col, min)(raw =>
        options.find(label(_) == raw).toRight(s"$file 第 ${row.line} 行「${col}」：「$raw」要是 ${options.map(label).mkString("、")} 之一")
      ).flatMap(noDup(row, col, _))
    )

  /**
   * 一串有先后的词（空格分开，至少 min 个，不许重复）：每个词由 each 解成 A，解不出时 each 给原因（不带文件名、行号，这里补上）。
   * 词本身有结构（如人机出招「雷电@怪」= 招式 + 条件，#1711）时用；只是枚举之一用 choices。
   */
  protected final def tokens[A](name: String, min: Int)(each: String => Either[String, A]): Key[Vector[A]] =
    declare(name)((row, col) =>
      listOf(row, col, min)(raw => each(raw).left.map(why => s"$file 第 ${row.line} 行「${col}」：$why")).flatMap(noDup(row, col, _))
    )

  private def noDup[A](row: Sheet.Row, col: String, xs: Vector[A]): Either[String, Vector[A]] =
    val dup = xs.diff(xs.distinct).distinct
    Either.cond(dup.isEmpty, xs, s"$file 第 ${row.line} 行「${col}」：${dup.mkString("、")} 写了不止一次")

  private def listOf[A](row: Sheet.Row, col: String, min: Int)(each: String => Either[String, A]): Either[String, Vector[A]] =
    val parts = row(col).split(" ").toVector.filter(_.nonEmpty)
    if parts.size < min then Left(s"$file 第 ${row.line} 行「${col}」：至少要写 $min 个（空格分开）")
    else
      val got = parts.map(each)
      got.collectFirst { case Left(e) => e }.toLeft(got.collect { case Right(a) => a })

  /**
   * 几个键合起来的约束：ok 为假时报 why（why 能拿到解出来的值，把实际的数写进去）。
   * 例：`constraint(v => v(earlyMs) < v(walkMs))(v => s"earlyMs（${v(earlyMs)}）要小于 walkMs（${v(walkMs)}）")`。
   */
  protected final def constraint(ok: Values => Boolean)(why: Values => String): Unit =
    rules += (v => Option.when(!ok(v))(why(v)))

  /** 这些整数键从小到大（可以相等），如纯度门槛、加持久的档 */
  protected final def ascending(keys: Key[Int]*): Unit =
    constraint(v => keys.map(v(_)).sliding(2).forall { case Seq(a, b) => a <= b; case _ => true })(v =>
      s"要 ${keys.map(_.name).mkString(" ≤ ")}（现在是 ${keys.map(v(_)).mkString("、")}）"
    )

  /** 每个键的那一行：键重复、不认识的键、缺键记进 r */
  private[tuning] final def rowsByKey(s: Sheet, r: Reader): Map[String, Sheet.Row] =
    val byKey = s.rows.groupBy(_(KeyValueSchema.KeyCol))
    byKey.collect { case (k, rows) if rows.size > 1 => r.fail(s"$file：键 $k 写了 ${rows.size} 行（第 ${rows.map(_.line).mkString("、")} 行）") }
    val known = keyNames.toSet
    byKey.keys.filterNot(known).toList.sorted.foreach(k => r.fail(s"$file：不认识的键「$k」"))
    declared.filterNot(k => byKey.contains(k.name)).foreach(k => r.fail(s"$file：缺键 ${k.name}"))
    byKey.view.mapValues(_.head).toMap

  /**
   * 读 column 这一列：每个键读得出来，再查约束（约束的报错写成「文件 label：…」，label 空 = 不加，宽表写是哪一列）。
   * base 给了时（宽表的变体列）空格子照 base 的值，不再读。缺键（rowsByKey 已报）时不查约束，返回 Left（不重复报缺键）。
   */
  protected final def decodeColumn(rows: Map[String, Sheet.Row], column: String, base: Option[Values], label: String): Either[List[String], Values] =
    val r = Reader()
    val got = declared.toList.flatMap { k =>
      rows.get(k.name).flatMap { row =>
        base.filter(_ => row(column).isEmpty) match
          case Some(b) => Some(k.name -> b.got(k.name))
          case None    => k.read(row, column).fold(e => { r.fail(e); None }, v => Some(k.name -> v))
      }
    }
    r.result(Values(got.toMap)).filterOrElse(_ => got.size == declared.size, Nil).flatMap { v =>
      rules.toList.flatMap(_(v)).map(e => s"$file$label：$e") match
        case Nil  => Right(v)
        case errs => Left(errs)
    }

/** 键值表：「键」「值」两列（另加说明、备注列） */
abstract class KeyValueSchema(file: String) extends KeySchema(file):
  type Out = Values

  /** 整份读：每个键读得出来，再查约束 */
  final def decode(s: Sheet): Either[List[String], Values] =
    import KeyValueSchema.{KeyCol, ValueCol}
    val r = Reader()
    if s.dataColumns != Vector(KeyCol, ValueCol) then
      r.fail(s"$file：列名要是「$KeyCol、$ValueCol」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    val rows = rowsByKey(s, r)
    val got  = decodeColumn(rows, ValueCol, None, "")
    r.result(()).fold(e => Left(e ++ got.left.getOrElse(Nil)), _ => got)

  final def read(s: Sheet, earlier: Tables.Earlier): Either[List[String], Values] = decode(s)

/**
 * 宽表（#1707）：「键」、基准列 baseColumn，再往右一种变体一列（列名就是变体的名字，如人机打法表的风格），另加说明、备注列。
 * 基准列每格都要写；变体列空格子 = 照基准列，写了的照样查类型和范围；约束（constraint/ascending）对每一列合起来的值各查一遍。
 * 变体列里写不了「空的一串」（空格子就是照基准）。
 */
abstract class StyledKeySchema(file: String, val baseColumn: String) extends KeySchema(file):
  type Out = Styles

  /** 解出来的各列：base 基准列，variants 其余各列（按列的先后） */
  final class Styles private[StyledKeySchema] (val base: Values, val variants: Vector[(String, Values)]):
    /** 全部变体名，基准在最前 */
    def names: Vector[String] = baseColumn +: variants.map(_._1)
    /** 某个变体（基准列的名字也认）；没有这一列为空 */
    def apply(name: String): Option[Values] =
      if name == baseColumn then Some(base) else variants.collectFirst { case (n, v) if n == name => v }
    override def equals(o: Any): Boolean = o match
      case s: StyledKeySchema#Styles => s.base == base && s.variants == variants
      case _                         => false
    override def hashCode: Int = (base, variants).hashCode

  final def decode(s: Sheet): Either[List[String], Styles] =
    import KeyValueSchema.KeyCol
    val r    = Reader()
    val cols = s.dataColumns
    if cols.take(2) != Vector(KeyCol, baseColumn) then
      r.fail(s"$file：列名要是「$KeyCol、$baseColumn」再加各变体一列一个（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    val rows = rowsByKey(s, r)
    val all = decodeColumn(rows, baseColumn, None, s"「$baseColumn」列").flatMap { base =>
      val got  = cols.drop(2).map(c => c -> decodeColumn(rows, c, Some(base), s"「$c」列"))
      val errs = got.flatMap(_._2.left.toOption).flatten.toList
      Either.cond(errs.isEmpty, Styles(base, got.collect { case (c, Right(v)) => c -> v }), errs)
    }
    r.result(()).fold(e => Left(e ++ all.left.getOrElse(Nil)), _ => all)

  final def read(s: Sheet, earlier: Tables.Earlier): Either[List[String], Styles] = decode(s)

object KeyValueSchema:
  val KeyCol   = "键"
  val ValueCol = "值"

  private val CellText = "(0|[1-9][0-9]{0,4}),(0|[1-9][0-9]{0,4})".r

  /** 「X,Y」→ 格子（半角逗号、不带空格和前导 0） */
  private[tuning] def cellText(file: String, row: Sheet.Row, col: String, raw: String): Either[String, mir.core.Cell] = raw match
    case CellText(x, y) => Right(mir.core.Cell(x.toInt, y.toInt))
    case _              => Left(s"$file 第 ${row.line} 行「$col」：「$raw」不是坐标（写成「X,Y」，如 12,14）")
