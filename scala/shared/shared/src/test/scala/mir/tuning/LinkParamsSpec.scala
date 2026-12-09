package mir.tuning

import zio.test.*

/** 页面链接表 links.tsv（#1866）：写「无」不显示键，网址只认 https:// 开头、不带空格的。 */
object LinkParamsSpec extends ZIOSpecDefault:
  private val good = Builtin.files

  private def withValue(key: String, value: String): Map[String, String] =
    good.updated(LinkParams.File, good(LinkParams.File).split("\n", -1).map { line =>
      val cells = line.split("\t", -1)
      if cells.head == key then (Array(key, value) ++ cells.drop(2)).mkString("\t") else line
    }.mkString("\n"))

  private def decode(files: Map[String, String]) = Tables.decode(files)

  def spec = suite("页面链接表 links.tsv（#1866）")(
    test("键是排行榜、数值表两个") {
      assertTrue(LinkParams.keyNames == List("rankPageUrl", "tablesPageUrl"))
    },
    test("写网址读出网址，写「无」读出没有") {
      val url = "https://example.com/p/mir-rank/index.html?sig=abc"
      val t   = decode(withValue("rankPageUrl", url))
      assertTrue(
        t.map(_(LinkParams)(LinkParams.rankPageUrl)) == Right(Some(url)),
        decode(withValue("tablesPageUrl", LinkParams.Absent)).map(_(LinkParams)(LinkParams.tablesPageUrl)) == Right(None)
      )
    },
    test("不是 https:// 开头、带空格、空着的整份不要") {
      val bad = List("http://example.com/x", "https://example.com/a b", "")
      assertTrue(bad.forall(v => decode(withValue("rankPageUrl", v)).left.exists(es => es.nonEmpty && es.forall(_.startsWith(LinkParams.File)))))
    }
  )
