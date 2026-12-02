package mir.rules

import zio.test.*

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import scala.collection.mutable
import scala.jdk.CollectionConverters.*

/**
 * 规则代码里不新写死数值（#1573，#1572 数值全部配表）：扫 mir/rules、mir/world 下的源码（去掉注释和字符串），
 * 写了 0、1 以外数字的代码行都要在下面两份名单之一里：
 *  - testdata/hardcoded-pending.tsv「待搬名单」：#1572 时已有的写死的数，各批搬进 tables/ 后从名单删掉；
 *  - testdata/hardcoded-allowed.tsv「不算数值」：素材编号、方向换算这类不是可调数值的，写明理由。
 * 新写的数会报错：进表（照 tables/ 的写法，规则代码每次从 Tuning.current 取），确实不是可调数值的加进「不算数值」名单。
 * 名单里的行在代码里没了（已搬走或改了写法）也报错，从待搬名单删掉（改了写法的换成新写法）。
 * 每次都把现状写到 scala/target/hardcoded-now.tsv，改名单时对着它看。
 */
object HardcodedNumbersSpec extends ZIOSpecDefault:
  private val root    = Path.of(sys.props.getOrElse("mir.scalaRoot", sys.error("缺系统属性 mir.scalaRoot（用 sbt test 跑）")))
  private val srcRoot = root.resolve("shared/shared/src/main/scala/mir")
  private val Scanned = List("rules", "world")

  /** 一行代码的出处：相对 mir/ 的文件路径、去掉首尾空白的原文 */
  final case class Spot(file: String, line: String)

  /** 不算数值的名单里的一条：文件（* = 全部）× 整个文件 / 某行原文 / 正则 */
  private enum Allow:
    case WholeFile(file: String)
    case Line(file: String, line: String)
    case Pattern(file: String, re: scala.util.matching.Regex)
    def covers(s: Spot): Boolean = this match
      case WholeFile(f)  => f == s.file
      case Line(f, l)    => (f == "*" || f == s.file) && l == s.line
      case Pattern(f, r) => (f == "*" || f == s.file) && r.findFirstIn(s.line).isDefined

  private def readTsv(name: String): List[(Int, Vector[String])] =
    Files.readString(root.resolve("testdata").resolve(name), StandardCharsets.UTF_8).linesIterator.zipWithIndex
      .collect { case (l, i) if l.trim.nonEmpty && !l.startsWith("#") => (i + 1, l.split("\t", -1).toVector) }.toList

  private def allowed: List[Allow] = readTsv("hardcoded-allowed.tsv").drop(1).map { (n, cells) =>
    cells match
      case Vector(f, "*", _)                       => Allow.WholeFile(f)
      case Vector(f, l, _) if l.startsWith("re:") => Allow.Pattern(f, l.stripPrefix("re:").r)
      case Vector(f, l, _)                        => Allow.Line(f, l)
      case _                                      => sys.error(s"hardcoded-allowed.tsv 第 $n 行要是 3 格（文件、行、理由）")
  }

  private def pending: List[Spot] = readTsv("hardcoded-pending.tsv").drop(1).map { (n, cells) =>
    cells match
      case Vector(f, l) => Spot(f, l)
      case _            => sys.error(s"hardcoded-pending.tsv 第 $n 行要是 2 格（文件、行）")
  }

  /** 全部源码里写了 0、1 以外数字的代码行（一行写几个数算一处） */
  private def found: List[Spot] =
    Scanned.flatMap { dir =>
      Files.walk(srcRoot.resolve(dir)).iterator.asScala.filter(_.toString.endsWith(".scala")).toList.sortBy(_.toString).flatMap { p =>
        val rel  = srcRoot.relativize(p).toString.replace('\\', '/')
        val text = Files.readString(p, StandardCharsets.UTF_8)
        text.split("\n", -1).toVector.zip(SourceCode.codeOnly(text).split("\n", -1)).collect {
          case (orig, code) if SourceCode.numbers(code).exists(SourceCode.isValue) => Spot(rel, orig.trim)
        }
      }
    }

  /** a 里比 b 多出来的（按出现次数算） */
  private def excess(a: List[Spot], b: List[Spot]): List[Spot] =
    val left = mutable.Map.from(b.groupMapReduce(identity)(_ => 1)(_ + _))
    a.filter { s =>
      left.get(s) match
        case Some(n) if n > 0 => left(s) = n - 1; false
        case _                => true
    }

  private def tsv(spots: List[Spot]): String = spots.map(s => s"${s.file}\t${s.line}").mkString("\n")

  def spec = suite("规则代码不新写死数值（#1573）")(
    test("扫描只认代码里的数：注释、字符串、标识符里的数字和 0、1 都不算") {
      val src =
        "val a = 30 // 注释 40\n" +
          "/* 块注释 50\n 60 */ val b = x1 + y._2 + 0 + 1L + 1.0\n" +
          "val c = s\"${n * 70} 秒 80\" + \"\"\"90\n100\"\"\" + 'x' + f(1_000)\n" +
          "val d = s\"${m.mkString(\"、\")} 110\" + g(120)"
      val nums = SourceCode.codeOnly(src).split("\n", -1).toList.map(l => SourceCode.numbers(l).filter(SourceCode.isValue))
      assertTrue(nums == List(List("30"), Nil, Nil, List("70"), List("1_000"), List("120")))
    },
    test("rules、world 里写了数的代码行都在待搬名单或「不算数值」名单里，名单里没有已不存在的行") {
      val allow = allowed
      val now   = found.filterNot(s => allow.exists(_.covers(s)))
      Files.createDirectories(root.resolve("target"))
      Files.writeString(root.resolve("target/hardcoded-now.tsv"), "文件\t行\n" + tsv(now) + "\n", StandardCharsets.UTF_8)
      val fresh = excess(now, pending)
      val gone  = excess(pending, now)
      val report =
        (if fresh.isEmpty then "" else s"新写死的数（进 tables/ 的表；确实不是可调数值的加进 testdata/hardcoded-allowed.tsv 写明理由）：\n${tsv(fresh)}\n") +
          (if gone.isEmpty then "" else s"待搬名单里这些行在代码里没了（搬走了就删掉，改了写法就换成新写法；现状见 scala/target/hardcoded-now.tsv）：\n${tsv(gone)}\n")
      if report.nonEmpty then println(report)
      assertTrue(fresh == Nil, gone == Nil)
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

  /** 一行代码里的数字字面量（原文，不含后缀）；标识符里的（x1、_2）不算 */
  private val Number = raw"(?<![\w.$$])(\d[\d_]*(?:\.\d+)?(?:[eE][+-]?\d+)?)[LlFfDd]?(?!\w)".r
  def numbers(code: String): List[String] = Number.findAllMatchIn(code).map(_.group(1)).toList

  /** 是不是算作数值：0、1（含 0L、1.0）不算 */
  def isValue(lit: String): Boolean =
    val v = BigDecimal(lit.replace("_", ""))
    v != BigDecimal(0) && v != BigDecimal(1)
