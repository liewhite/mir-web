package mir.rules

import mir.data.Catalog
import mir.testkit.TestFiles
import mir.tuning.Tables
import zio.test.*

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*

/**
 * 代码里不新写死物品名、怪名、图名、技能名（#1580，#1572 数值全部配表的第 6 批；#1583 扩到界面和服务端提示）。
 * 扫三处源码里的字符串（插值的 ${…}、$名字 把它切成几段，注释里的不算）：
 *  - shared 下 HardcodedNumbersSpec.Scanned 那几个目录（规则、世界……，#1582 起和写死数字检查同一范围）；
 *  - 客户端界面 client/ui（说明、面板的话）；
 *  - 服务端 server 下全部（提示、公告的话）。
 * 两种算写死：
 *  1. 一段字符串去掉首尾空白后正好是物品表、怪物表里的名字、游戏数据里的图名或技能名（拿名字当键用）；
 *  2. 一段字符串里带着物品表、怪物表里的名字（两个字以上；技能书和技能同名的不算，算技能名；
 *     几个名字套着的那一处只算最长的，如「黑铁矿石」不再算「铁矿」）——给玩家看的话里写死了名字，改表后话不跟着变。
 * 可调的名字要进 tables/ 的表（键值表用 word / names 键，规则每次从 Tuning.current 取），话里用表里的名字拼；
 * 确实不是可调项的（说的是一类物品、宝宝品种这类）加进 testdata/hardcoded-names-allowed.tsv 写明理由，一条放行一个文件里的一个名字。
 * 每次把现状写到 scala/target/hardcoded-names-now.tsv。
 */
object HardcodedNamesSpec extends ZIOSpecDefault:
  private val root = Path.of(sys.props.getOrElse("mir.scalaRoot", sys.error("缺系统属性 mir.scalaRoot（用 sbt test 跑）")))

  /** 扫哪些目录：源码的包根（mir/）→ 包根下的目录；报出的文件路径相对包根（界面的是 client/ui/…，服务端的是 server/…） */
  private val Scopes: List[(Path, List[String])] = List(
    root.resolve("shared/shared/src/main/scala/mir") -> HardcodedNumbersSpec.Scanned,
    root.resolve("client/src/main/scala/mir")        -> List("client/ui"),
    root.resolve("server/src/main/scala/mir")        -> List("server")
  )

  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  /** 一处写死的名字：文件（相对包根 mir/）、那个名字、是什么名字 */
  final case class Hit(file: String, text: String, kind: String)

  /** 全部要认的名字 → 是什么名字（同名的技能书算技能名） */
  private lazy val known: Map[String, String] =
    val t = Tables.builtin
    t.items.names.map(_.value -> "物品名").toMap ++
      t.monsters.rows.keys.map(_.value -> "怪名") ++
      catalog.data.maps.map(_.title -> "图名") ++
      catalog.data.skills.map(_.name -> "技能名")

  /** 第 2 种（话里带着名字）认的：物品名、怪名，两个字以上 */
  private lazy val worded: Set[String] = known.collect { case (n, k) if (k == "物品名" || k == "怪名") && n.length >= 2 => n }.toSet

  /** 一段字符串里算写死的名字 */
  def namesIn(segment: String): List[String] =
    val s     = segment.trim
    val exact = known.get(s).map(_ => s).toList
    // 每一处出现单看：被更长的名字盖住的那一处不算（「超级祝福油」里的「祝福油」）；技能名也参与比长短（「召唤骷髅」里的「骷髅」不算），但技能名本身不算第 2 种
    val spots = for
      n <- known.keys.toList if n.length >= 2
      i <- Iterator.iterate(s.indexOf(n))(j => s.indexOf(n, j + 1)).takeWhile(_ >= 0)
    yield (n, i, i + n.length)
    val outer = spots.filterNot((n, a, b) => spots.exists((m, c, d) => m.length > n.length && c <= a && b <= d)).sortBy(_._2).map(_._1)
    (exact ++ outer.filter(worded)).distinct

  private def allowed: Set[(String, String)] =
    Files.readString(root.resolve("testdata/hardcoded-names-allowed.tsv"), StandardCharsets.UTF_8).linesIterator.zipWithIndex
      .collect { case (l, i) if l.trim.nonEmpty && !l.startsWith("#") => (i + 1, l.split("\t", -1).toVector) }.toList.drop(1)
      .map { (n, cells) =>
        cells match
          case Vector(f, s, _) => (f, s)
          case _               => sys.error(s"hardcoded-names-allowed.tsv 第 $n 行要是 3 格（文件、名字、理由）")
      }.toSet

  private def found: List[Hit] =
    for
      (base, dirs)    <- Scopes
      dir             <- dirs
      p               <- Files.walk(base.resolve(dir)).iterator.asScala.filter(_.toString.endsWith(".scala")).toList.sortBy(_.toString)
      rel              = base.relativize(p).toString.replace('\\', '/')
      name            <- SourceCode.literals(Files.readString(p, StandardCharsets.UTF_8)).flatMap(namesIn).distinct
    yield Hit(rel, name, known(name))

  def spec = suite("代码不新写死物品名、怪名、图名、技能名（#1580、#1583）")(
    test("取字符串：插值切成几段，注释里的不算") {
      val src = "val a = \"金矿\" // \"银矿\"\n/* \"铁矿\" */ val b = s\"挖到 ${o.item} 和 $x 铜矿\" + f(\"\"\"黑铁矿石\"\"\")\nval c = s\"${m.mkString(\"、\")}祖玛教主\""
      assertTrue(SourceCode.literals(src).map(_.trim) == List("金矿", "挖到", "和", "铜矿", "黑铁矿石", "、", "祖玛教主"))
    },
    test("话里带着的名字算写死（#1583）：套着的那一处只算最长的，技能名、一个字的名字不算") {
      assertTrue(
        namesIn("包裹里没有黑铁矿石") == List("黑铁矿石"),
        namesIn(" 祝福油 ") == List("祝福油"),
        namesIn("打赢必得祝福油（终极档是超级祝福油）") == List("祝福油", "超级祝福油"),
        namesIn("超级祝福油") == List("超级祝福油"),
        namesIn("要学会召唤骷髅才行") == Nil,
        namesIn("鸡鹿羊狼这类动物") == Nil
      )
    },
    test("扫描范围里没有写死的名字（「不算」名单里的除外），名单里没有已不存在的") {
      val now   = found
      val allow = allowed
      Files.createDirectories(root.resolve("target"))
      Files.writeString(root.resolve("target/hardcoded-names-now.tsv"),
        "文件\t字符串\t是什么\n" + now.map(h => s"${h.file}\t${h.text}\t${h.kind}").mkString("\n") + "\n", StandardCharsets.UTF_8)
      val fresh = now.filterNot(h => allow((h.file, h.text)))
      val gone  = allow.filterNot((f, s) => now.exists(h => h.file == f && h.text == s)).toList.sorted
      val report =
        (if fresh.isEmpty then "" else s"写死的名字（进 tables/ 的表；确实不是可调项的加进 testdata/hardcoded-names-allowed.tsv 写明理由）：\n${fresh.map(h => s"${h.file}\t${h.text}\t${h.kind}").mkString("\n")}\n") +
          (if gone.isEmpty then "" else s"「不算」名单里这些在代码里没了，删掉：\n${gone.map((f, s) => s"$f\t$s").mkString("\n")}\n")
      if report.nonEmpty then println(report)
      assertTrue(fresh == Nil, gone == Nil)
    }
  )
