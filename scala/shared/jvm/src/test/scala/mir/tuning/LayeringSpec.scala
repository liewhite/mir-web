package mir.tuning

import zio.test.*

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*

/**
 * 数值表不依赖规则（#1584）：mir.tuning 只认表的格式和取值，规则（mir.rules、mir.world、mir.auto）按标签查表；
 * 反过来引用会让「改一条规则」牵动表的解码、编译成环。表要用的枚举（技能、许喝哪些药、图鉴栏目、死亡掉率）放在 mir.model / mir.data。
 */
object LayeringSpec extends ZIOSpecDefault:
  private val root = Path.of(sys.props.getOrElse("mir.scalaRoot", sys.error("缺系统属性 mir.scalaRoot（用 sbt test 跑）")))
  private val dir  = root.resolve("shared/shared/src/main/scala/mir/tuning")

  /** 去掉 // 和 /* */ 注释后的代码行 */
  private def code(p: Path): List[String] =
    val text = Files.readString(p, StandardCharsets.UTF_8).replaceAll("(?s)/\\*.*?\\*/", "")
    text.linesIterator.map(_.replaceAll("//.*$", "")).toList

  def spec = suite("分层（#1584）")(
    test("mir.tuning 的代码不引用 mir.rules、mir.world、mir.auto") {
      val bad = Files.list(dir).iterator.asScala.filter(_.toString.endsWith(".scala")).toList.sortBy(_.toString).flatMap { p =>
        code(p).filter(_.matches(".*\\bmir\\.(rules|world|auto)\\b.*")).map(l => s"${p.getFileName}: ${l.trim}")
      }
      assertTrue(bad == Nil)
    }
  )
