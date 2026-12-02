package mir.rules

import mir.data.Catalog
import mir.testkit.TestFiles
import mir.tuning.Tables
import zio.test.*

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*

/**
 * 规则代码里不新写死物品名、怪名、图名、技能名（#1580，#1572 数值全部配表的第 6 批）：扫 HardcodedNumbersSpec.Scanned 那几个目录（#1582 起和写死数字检查同一范围）下源码里的字符串，
 * 一段字符串（插值的 ${…}、$名字 把它切成几段）去掉首尾空白后正好是物品表、怪物表里的名字、游戏数据里的图名或技能名，就算写死了一个名字。
 * 这些名字要进 tables/ 的表（键值表用 word / names 键，规则每次从 Tuning.current 取，表的 check 对着物品表、怪物表查）；
 * 确实不是可调项的（如原版客户端按名字认的东西）加进 testdata/hardcoded-names-allowed.tsv 写明理由。
 * 给玩家看的话里带着名字（「包裹里没有黑铁矿石」）不在这里查：那种话要用表里的名字拼，审查时看。
 * 每次把现状写到 scala/target/hardcoded-names-now.tsv。
 */
object HardcodedNamesSpec extends ZIOSpecDefault:
  private val root    = Path.of(sys.props.getOrElse("mir.scalaRoot", sys.error("缺系统属性 mir.scalaRoot（用 sbt test 跑）")))
  private val srcRoot = root.resolve("shared/shared/src/main/scala/mir")
  private val Scanned = HardcodedNumbersSpec.Scanned

  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  /** 一处写死的名字：文件（相对 mir/）、那段字符串、是什么名字 */
  final case class Hit(file: String, text: String, kind: String)

  /** 全部要认的名字 → 是什么名字 */
  private def known: Map[String, String] =
    val t = Tables.builtin
    catalog.data.maps.map(_.title -> "图名").toMap ++
      catalog.data.skills.map(_.name -> "技能名") ++
      t.monsters.rows.keys.map(_.value -> "怪名") ++
      t.items.names.map(_.value -> "物品名")

  private def allowed: Set[(String, String)] =
    Files.readString(root.resolve("testdata/hardcoded-names-allowed.tsv"), StandardCharsets.UTF_8).linesIterator.zipWithIndex
      .collect { case (l, i) if l.trim.nonEmpty && !l.startsWith("#") => (i + 1, l.split("\t", -1).toVector) }.toList.drop(1)
      .map { (n, cells) =>
        cells match
          case Vector(f, s, _) => (f, s)
          case _               => sys.error(s"hardcoded-names-allowed.tsv 第 $n 行要是 3 格（文件、字符串、理由）")
      }.toSet

  private def found: List[Hit] =
    val names = known
    Scanned.flatMap { dir =>
      Files.walk(srcRoot.resolve(dir)).iterator.asScala.filter(_.toString.endsWith(".scala")).toList.sortBy(_.toString).flatMap { p =>
        val rel = srcRoot.relativize(p).toString.replace('\\', '/')
        SourceCode.literals(Files.readString(p, StandardCharsets.UTF_8)).map(_.trim).flatMap(s => names.get(s).map(Hit(rel, s, _)))
      }
    }

  def spec = suite("规则代码不新写死物品名、怪名、图名、技能名（#1580）")(
    test("取字符串：插值切成几段，注释里的不算") {
      val src = "val a = \"金矿\" // \"银矿\"\n/* \"铁矿\" */ val b = s\"挖到 ${o.item} 和 $x 铜矿\" + f(\"\"\"黑铁矿石\"\"\")\nval c = s\"${m.mkString(\"、\")}祖玛教主\""
      assertTrue(SourceCode.literals(src).map(_.trim) == List("金矿", "挖到", "和", "铜矿", "黑铁矿石", "、", "祖玛教主"))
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
