package mir.rules

import zio.test.*

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import scala.collection.mutable
import scala.jdk.CollectionConverters.*

/**
 * 规则代码里不新写死数值（#1573，#1572 数值全部配表；#1582 扩大范围、补漏洞）：扫 shared 下 Scanned 这几个目录的源码（去掉注释和字符串），
 * 写了 0、1 以外数字（含十六进制、`.5` 写法；`>>`、`<<` 后面的位数连 1 也算）的代码行都要被下面两份名单之一盖住：
 *  - testdata/hardcoded-pending.tsv「待搬名单」：#1572 时已有的写死的数，各批搬进 tables/ 后从名单删掉；
 *  - testdata/hardcoded-allowed.tsv「不算数值」：素材编号、方向换算这类不是可调数值的，写明理由。三种条目：
 *    整个文件（只给素材编号成片的文件）；逐行（一条只放行一处，同一行原文出现两次要写两条）；
 *    正则（拿去掉注释和字符串之后的代码来比，只放行落在匹配范围里的数，同一行别的数照样要有说法）。
 * 新写的数会报错：进表（照 tables/ 的写法，规则代码每次从 Tuning.current 取），确实不是可调数值的加进「不算数值」名单。
 * 名单里的条目一处都没用上也报错（代码改了，名单要跟着删或改）。
 * 每次都把现状写到 scala/target/hardcoded-now.tsv，改名单时对着它看。
 */
object HardcodedNumbersSpec extends ZIOSpecDefault:
  private val root    = Path.of(sys.props.getOrElse("mir.scalaRoot", sys.error("缺系统属性 mir.scalaRoot（用 sbt test 跑）")))
  private val srcRoot = root.resolve("shared/shared/src/main/scala/mir")
  val Scanned: List[String] = List("rules", "world", "auto", "data", "model", "social", "siege", "terrain")

  /** 一行代码的出处：相对 mir/ 的文件路径、去掉首尾空白的原文 */
  final case class Spot(file: String, line: String)

  /** 一行写了数的代码：出处、去掉注释字符串后的代码（和原文同样去掉开头空白，位置对得上）、要有说法的数在代码里的位置 */
  final case class Found(spot: Spot, code: String, nums: List[SourceCode.Lit])

  /** 不算数值的名单里的一条：名单里第几行 × 整个文件 / 某行原文（一条放行一处）/ 正则（只放行匹配范围里的数） */
  private enum Allow:
    case WholeFile(at: Int, file: String)
    case Line(at: Int, spot: Spot)
    case Pattern(at: Int, file: String, re: scala.util.matching.Regex)
    def at: Int
    def describe: String = this match
      case WholeFile(n, f)  => s"第 $n 行 $f\t*"
      case Line(n, s)       => s"第 $n 行 ${s.file}\t${s.line}"
      case Pattern(n, f, r) => s"第 $n 行 $f\tre:$r"

  private def readTsv(name: String): List[(Int, Vector[String])] =
    Files.readString(root.resolve("testdata").resolve(name), StandardCharsets.UTF_8).linesIterator.zipWithIndex
      .collect { case (l, i) if l.trim.nonEmpty && !l.startsWith("#") => (i + 1, l.split("\t", -1).toVector) }.toList

  private def allowed: List[Allow] = readTsv("hardcoded-allowed.tsv").drop(1).map { (n, cells) =>
    cells match
      case Vector(f, "*", _) if f != "*"            => Allow.WholeFile(n, f)
      case Vector(f, l, _) if l.startsWith("re:")   => Allow.Pattern(n, f, l.stripPrefix("re:").r)
      case Vector(f, l, _) if f != "*" && l != "*"  => Allow.Line(n, Spot(f, l))
      case _ => sys.error(s"hardcoded-allowed.tsv 第 $n 行要是 3 格（文件、行、理由）；逐行条目和整文件条目要写具体文件，「*」只配正则")
  }

  private def pending: List[Spot] = readTsv("hardcoded-pending.tsv").drop(1).map { (n, cells) =>
    cells match
      case Vector(f, l) => Spot(f, l)
      case _            => sys.error(s"hardcoded-pending.tsv 第 $n 行要是 2 格（文件、行）")
  }

  /** 全部源码里写了要有说法的数的代码行 */
  private def found: List[Found] =
    Scanned.flatMap { dir =>
      Files.walk(srcRoot.resolve(dir)).iterator.asScala.filter(_.toString.endsWith(".scala")).toList.sortBy(_.toString).flatMap { p =>
        val rel  = srcRoot.relativize(p).toString.replace('\\', '/')
        val text = Files.readString(p, StandardCharsets.UTF_8)
        text.split("\n", -1).toVector.zip(SourceCode.codeOnly(text).split("\n", -1)).flatMap { (orig, code) =>
          val lead = orig.length - orig.stripLeading.length
          val c    = code.drop(lead).stripTrailing
          Option(SourceCode.numbers(c).filter(_.counts)).filter(_.nonEmpty).map(Found(Spot(rel, orig.trim), c, _))
        }
      }
    }

  /** 对着「不算数值」名单过一遍：没被盖住的行、一处都没用上的条目 */
  final case class Checked(left: List[Spot], unused: List[String])

  private def check(all: List[Found], allow: List[Allow]): Checked =
    val used      = mutable.Set.empty[Int]
    val wholeFile = allow.collect { case a: Allow.WholeFile => a }
    val lines     = mutable.Map.from(allow.collect { case a: Allow.Line => a }.groupBy(_.spot).view.mapValues(_.to(mutable.Queue)))
    val patterns  = allow.collect { case a: Allow.Pattern => a }
    val left = all.filter { f =>
      wholeFile.find(_.file == f.spot.file) match
        case Some(a) => used += a.at; false
        case None =>
          lines.get(f.spot).filter(_.nonEmpty) match
            case Some(q) => used += q.dequeue().at; false
            case None =>
              val mine = patterns.filter(p => p.file == "*" || p.file == f.spot.file)
              val spans = mine.flatMap(p => p.re.findAllMatchIn(f.code).map(m => (p, m.start, m.end)))
              val uncovered = f.nums.filterNot { n =>
                spans.find((_, s, e) => s <= n.start && n.end <= e) match
                  case Some((p, _, _)) => used += p.at; true
                  case None            => false
              }
              uncovered.nonEmpty
    }.map(_.spot)
    Checked(left, allow.filterNot(a => used(a.at)).map(_.describe))

  /** a 里比 b 多出来的（按出现次数算） */
  private def excess(a: List[Spot], b: List[Spot]): List[Spot] =
    val left = mutable.Map.from(b.groupMapReduce(identity)(_ => 1)(_ + _))
    a.filter { s =>
      left.get(s) match
        case Some(n) if n > 0 => left(s) = n - 1; false
        case _                => true
    }

  private def tsv(spots: List[Spot]): String = spots.map(s => s"${s.file}\t${s.line}").mkString("\n")

  def spec = suite("规则代码不新写死数值（#1573、#1582）")(
    test("扫描只认代码里的数：注释、字符串、标识符里的数字和 0、1 都不算") {
      val src =
        "val a = 30 // 注释 40\n" +
          "/* 块注释 50\n 60 */ val b = x1 + y._2 + 0 + 1L + 1.0\n" +
          "val c = s\"${n * 70} 秒 80\" + \"\"\"90\n100\"\"\" + 'x' + f(1_000)\n" +
          "val d = s\"${m.mkString(\"、\")} 110\" + g(120)"
      val nums = SourceCode.codeOnly(src).split("\n", -1).toList.map(l => SourceCode.numbers(l).filter(_.counts).map(_.text))
      assertTrue(nums == List(List("30"), Nil, Nil, List("70"), List("1_000"), List("120")))
    },
    test("十六进制、.5 写法认得出；移位的位数连 1 也算（#1582）") {
      val nums = List("a >> 1", "a << 3", "b >>> 1", "0x10 + 0xFFL", "x * .5 + 2.5e3", "0x1 + 0x0", "a > 1", "f(.0)")
        .map(l => SourceCode.numbers(l).filter(_.counts).map(_.text))
      assertTrue(nums == List(List("1"), List("3"), List("1"), List("0x10", "0xFF"), List(".5", "2.5e3"), Nil, Nil, Nil))
    },
    test("正则条目只放行匹配范围里的数，逐行条目一条只放行一处，用不上的条目报出来（#1582）") {
      def f(line: String) = Found(Spot("x.scala", line), line, SourceCode.numbers(line).filter(_.counts))
      val all = List(f("fx(30) + 40"), f("fx(30)"), f("g(5)"), f("g(5)"))
      val allow = List(
        Allow.Pattern(1, "*", raw"\bfx\(\d+\)".r),
        Allow.Line(2, Spot("x.scala", "g(5)")),
        Allow.Pattern(3, "x.scala", raw"\bnever\(".r)
      )
      val c = check(all, allow)
      assertTrue(c.left == List(Spot("x.scala", "fx(30) + 40"), Spot("x.scala", "g(5)")), c.unused == List("第 3 行 x.scala\tre:\\bnever\\("))
    },
    test("扫描范围里写了数的代码行都有说法（待搬名单或「不算数值」名单），名单里没有用不上的条目") {
      val c = check(found, allowed)
      Files.createDirectories(root.resolve("target"))
      Files.writeString(root.resolve("target/hardcoded-now.tsv"), "文件\t行\n" + tsv(c.left) + "\n", StandardCharsets.UTF_8)
      val fresh = excess(c.left, pending)
      val gone  = excess(pending, c.left)
      val report =
        (if fresh.isEmpty then "" else s"新写死的数（进 tables/ 的表；确实不是可调数值的加进 testdata/hardcoded-allowed.tsv 写明理由）：\n${tsv(fresh)}\n") +
          (if gone.isEmpty then "" else s"待搬名单里这些行在代码里没了（搬走了就删掉，改了写法就换成新写法；现状见 scala/target/hardcoded-now.tsv）：\n${tsv(gone)}\n") +
          (if c.unused.isEmpty then "" else s"「不算数值」名单里这些条目一处都没用上（代码改了就删掉或改写）：\n${c.unused.mkString("\n")}\n")
      if report.nonEmpty then println(report)
      assertTrue(fresh == Nil, gone == Nil, c.unused == Nil)
    }
  )

/** 源码的粗略词法：只留代码，注释和字符串内容换成空格（换行保留，行号对得上）；插值字符串 ${…} 里的代码保留。 */
object SourceCode:
  private enum Frame:
    case Code(var braces: Int)
    case Str(interp: Boolean, triple: Boolean)
    case Block(var depth: Int)

  def codeOnly(text: String): String =
    val out   = new StringBuilder(text.length)
    val stack = mutable.Stack[Frame](Frame.Code(0))
    def blank(c: Char): Unit = out += (if c == '\n' then '\n' else ' ')
    def at(i: Int, s: String) = text.startsWith(s, i)
    var i = 0
    while i < text.length do
      val c = text(i)
      stack.top match
        case code: Frame.Code =>
          if at(i, "//") then
            while i < text.length && text(i) != '\n' do { blank(text(i)); i += 1 }
          else if at(i, "/*") then
            stack.push(Frame.Block(1)); out ++= "  "; i += 2
          else if c == '"' then
            val interp = out.nonEmpty && out.last.isLetterOrDigit
            val triple = at(i, "\"\"\"")
            stack.push(Frame.Str(interp, triple))
            val n = if triple then 3 else 1
            out ++= " " * n; i += n
          else if c == '\'' && i + 2 < text.length && text(i + 2) == '\'' then
            out ++= "   "; i += 3
          else if c == '\'' && i + 3 < text.length && text(i + 1) == '\\' then
            val end = text.indexOf('\'', i + 2)
            out ++= " " * (end - i + 1); i = end + 1
          else if c == '}' && code.braces == 0 && stack.size > 1 then
            stack.pop(); out += ' '; i += 1
          else
            if c == '{' then code.braces += 1
            if c == '}' then code.braces -= 1
            out += c; i += 1
        case b: Frame.Block =>
          if at(i, "/*") then { b.depth += 1; out ++= "  "; i += 2 }
          else if at(i, "*/") then
            b.depth -= 1
            if b.depth == 0 then stack.pop(): Unit
            out ++= "  "; i += 2
          else { blank(c); i += 1 }
        case Frame.Str(interp, triple) =>
          if triple && at(i, "\"\"\"") && !at(i + 1, "\"\"\"") then { stack.pop(); out ++= "   "; i += 3 }
          else if !triple && c == '"' then { stack.pop(); out += ' '; i += 1 }
          else if !triple && c == '\\' then { out ++= "  "; i += 2 }
          else if interp && at(i, "$$") then { out ++= "  "; i += 2 }
          else if interp && at(i, "${") then { stack.push(Frame.Code(0)); out ++= "  "; i += 2 }
          else { blank(c); i += 1 }
    out.toString

  /**
   * 源码里字符串的内容，一段一段（#1580 HardcodedNamesSpec 用）：插值字符串被 ${…} 和 $名字 切开；转义原样留着；注释、字符字面量里的不算。
   * 和 codeOnly 用同一套词法。
   */
  def literals(text: String): List[String] =
    val found = mutable.ListBuffer.empty[String]
    val cur   = new StringBuilder
    def flush(): Unit = { if cur.nonEmpty then found += cur.toString; cur.clear() }
    val stack = mutable.Stack[Frame](Frame.Code(0))
    def at(i: Int, s: String) = text.startsWith(s, i)
    var prev = ' ' // 上一个代码字符（认插值前缀 s"、f"）
    var i = 0
    while i < text.length do
      val c = text(i)
      stack.top match
        case code: Frame.Code =>
          if at(i, "//") then
            while i < text.length && text(i) != '\n' do i += 1
          else if at(i, "/*") then { stack.push(Frame.Block(1)); i += 2 }
          else if c == '"' then
            val triple = at(i, "\"\"\"")
            stack.push(Frame.Str(prev.isLetterOrDigit, triple))
            i += (if triple then 3 else 1)
          else if c == '\'' && i + 2 < text.length && text(i + 2) == '\'' then i += 3
          else if c == '\'' && i + 3 < text.length && text(i + 1) == '\\' then i = text.indexOf('\'', i + 2) + 1
          else if c == '}' && code.braces == 0 && stack.size > 1 then { stack.pop(); i += 1 }
          else
            if c == '{' then code.braces += 1
            if c == '}' then code.braces -= 1
            prev = c; i += 1
        case b: Frame.Block =>
          if at(i, "/*") then { b.depth += 1; i += 2 }
          else if at(i, "*/") then
            b.depth -= 1
            if b.depth == 0 then stack.pop(): Unit
            i += 2
          else i += 1
        case Frame.Str(interp, triple) =>
          if triple && at(i, "\"\"\"") && !at(i + 1, "\"\"\"") then { flush(); stack.pop(); prev = '"'; i += 3 }
          else if !triple && c == '"' then { flush(); stack.pop(); prev = '"'; i += 1 }
          else if !triple && c == '\\' then { cur ++= text.substring(i, math.min(i + 2, text.length)); i += 2 }
          else if interp && at(i, "$$") then { cur += '$'; i += 2 }
          else if interp && at(i, "${") then { flush(); stack.push(Frame.Code(0)); prev = ' '; i += 2 }
          else if interp && c == '$' && i + 1 < text.length && (text(i + 1).isLetter || text(i + 1) == '_') then
            flush(); i += 1
            while i < text.length && (text(i).isLetterOrDigit || text(i) == '_') && text(i) < 0x80 do i += 1
          else { cur += c; i += 1 }
    found.toList

  /** 代码里的一个数字字面量：原文（不含后缀）、在这一行里的起止位置、是不是要有说法（0、1 以外的数，或移位的位数） */
  final case class Lit(text: String, start: Int, end: Int, shift: Boolean):
    def counts: Boolean = shift || isValue(text)

  /** 数字字面量：十六进制、十进制（含 1_000、.5、2.5e3），标识符里的（x1、_2）不算；前面紧挨着移位符的记下来 */
  private val Number =
    raw"(?<![\w.$$])(0[xX][0-9a-fA-F_]+|\d[\d_]*(?:\.\d+)?(?:[eE][+-]?\d+)?|\.\d+(?:[eE][+-]?\d+)?)[LlFfDd]?(?!\w)".r
  private val Shift = raw"(?:>>>?|<<)\s*$$".r

  def numbers(code: String): List[Lit] =
    Number.findAllMatchIn(code).map { m =>
      Lit(m.group(1), m.start, m.end, Shift.findFirstIn(code.substring(0, m.start)).isDefined)
    }.toList

  /** 是不是算作数值：0、1（含 0L、1.0、0x1）不算 */
  def isValue(lit: String): Boolean =
    val v =
      if lit.startsWith("0x") || lit.startsWith("0X") then BigDecimal(BigInt(lit.drop(2).replace("_", ""), 16))
      else BigDecimal(lit.replace("_", ""))
    v != BigDecimal(0) && v != BigDecimal(1)
