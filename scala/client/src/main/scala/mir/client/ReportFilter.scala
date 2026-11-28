package mir.client

/** 浏览器里冒出来的一条报错：抛出的异常，或页面里某个资源加载失败。 */
enum Incident:
  /** 没人接的异常、没人接的 Promise 失败；stack 是已整理好的帧（可能为空） */
  case Thrown(message: String, stack: String)
  /** `<script>`/`<link>`/`<img>` 加载失败；url 是浏览器给的绝对地址 */
  case LoadFailed(kind: LoadKind, url: String)

enum LoadKind(val label: String):
  case Script     extends LoadKind("脚本")
  case Stylesheet extends LoadKind("样式")
  case Image      extends LoadKind("图片")

/**
 * 哪些报错不是游戏自己的、不该上报（#1417）：浏览器插件、油猴脚本、UC 等浏览器往页面里塞的脚本和样式出的错。
 * 11-28 查近两天约 100 条上报，大半是这类噪音（layui 样式加载失败、chrome-extension 里的 userscript、
 * ucbrowser_script.js、跨域的 `Script error.`），淹没了游戏自己的报错。
 *
 * 规则都偏保守：堆栈里只要出现了我们自己的 main.js 就照报。
 */
object ReportFilter:
  /**
   * 本站页面自己会加载的文件（相对页面所在目录）：index.html 里的样式、脚本、图标，以及素材目录。
   * 页面加了新的 `<script>`/`<link>`/`<img>` 要补在这里，否则它加载失败不会上报。
   */
  private val OwnFiles    = Set("style.css", "js/main.js", "manifest.webmanifest", "icon-180.png", "icon-512.png")
  private val OwnPrefixes = List("assets/")

  /** 我们自己的脚本：堆栈里出现它说明游戏代码在这条调用链上 */
  private val OwnScript = "js/main.js"

  /** 插件、浏览器注入脚本在堆栈里的地址特征 */
  private val InjectedMarkers =
    List("chrome-extension://", "moz-extension://", "safari-extension://", "safari-web-extension://", "/u.c.b.r.o.w.s.e.r/")

  /**
   * 不上报的原因；None 表示是游戏自己的，照报。
   * @param pageBase 页面所在目录的绝对地址（如 `https://mir.leeliewhite.com/`），用来判断加载失败的文件是不是本站的
   */
  def foreign(incident: Incident, pageBase: String): Option[String] = incident match
    case Incident.LoadFailed(_, url) =>
      Option.when(!own(url, pageBase))("不是本站页面自己的文件（插件或浏览器塞进来的）")
    case Incident.Thrown(message, stack) =>
      if stack.contains(OwnScript) then None
      else if InjectedMarkers.exists(stack.contains) then Some("堆栈在浏览器插件/注入脚本里")
      else Option.when(stack.trim.isEmpty && message.trim.startsWith("Script error"))("跨域脚本报错（没有细节，游戏脚本同源不会这样报）")

  private def own(url: String, pageBase: String): Boolean =
    val path = url.takeWhile(c => c != '?' && c != '#')
    path.startsWith(pageBase) && {
      val rel = path.drop(pageBase.length)
      OwnFiles(rel) || OwnPrefixes.exists(rel.startsWith)
    }
