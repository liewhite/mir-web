package mir.client

import zio.test.*

/** 客户端报错上报滤掉插件/注入脚本的噪音（#1417）；样例取自 11-28 线上日志。 */
object ReportFilterSpec extends ZIOSpecDefault:
  private val base = "https://mir.leeliewhite.com/"

  private def foreign(i: Incident) = ReportFilter.foreign(i, base).isDefined

  private val mainJsStack = "at Ue.step (https://mir.leeliewhite.com/js/main.js:2:12345)\nat https://mir.leeliewhite.com/js/main.js:2:999"

  def spec = suite("ReportFilter")(
    test("本站自己的文件加载失败照报，插件塞进来的样式、别站的文件不报") {
      val own = List(
        "https://mir.leeliewhite.com/style.css",
        "https://mir.leeliewhite.com/js/main.js?v=633dc8b",
        "https://mir.leeliewhite.com/assets/img/mon14/1_0.png?v=1795756895"
      ).map(u => Incident.LoadFailed(LoadKind.Image, u))
      val injected = List(
        "https://mir.leeliewhite.com/js/theme/default/layer.css?v=3.1.1",
        "https://mir.leeliewhite.com/js/css/modules/code.css",
        "https://cdn.example.com/assets/x.css",
        "chrome-extension://abc/assets/a.css"
      ).map(u => Incident.LoadFailed(LoadKind.Stylesheet, u))
      assertTrue(own.forall(!foreign(_)), injected.forall(foreign))
    },
    test("堆栈全在插件/UC 注入脚本里的不报，带上我们 main.js 的照报") {
      val userscript = Incident.Thrown(
        "未处理的 Promise 失败：require is not defined",
        "at Proxy.<anonymous> (chrome-extension://dhdgffkkebhmkfjojejmpbldmpobfkfo/userscript.html?name=x\nat St (<anonymous>:9:89)"
      )
      val uc = Incident.Thrown(
        "TypeError: undefined is not an object (evaluating 'a.tagName.match')",
        "at @https://mir.leeliewhite.com/u.c.b.r.o.w.s.e.r/ucbrowser_script.js:94:461\nat focus@[native code]"
      )
      val throughOurs = Incident.Thrown("TypeError: x", s"at chrome-extension://abc/content.js:1:1\n$mainJsStack")
      assertTrue(foreign(userscript), foreign(uc), !foreign(throughOurs))
    },
    test("没有堆栈的 Script error. 不报；游戏自己的异常、没堆栈的普通报错照报") {
      assertTrue(
        foreign(Incident.Thrown("Script error.", "")),
        !foreign(Incident.Thrown("启动 出错：ReferenceError: Can't find variable: AudioContext", mainJsStack)),
        !foreign(Incident.Thrown("TypeError: a is undefined", ""))
      )
    }
  )
