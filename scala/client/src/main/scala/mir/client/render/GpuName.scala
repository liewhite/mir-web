package mir.client.render

import org.scalajs.dom

import scala.scalajs.js
import scala.util.control.NonFatal

/**
 * 浏览器报的显卡名（#1905，查「电脑配置高还卡」）：临时建一个 WebGL 上下文读 WEBGL_debug_renderer_info，读完就释放。
 * 游戏用的是 Canvas 2D，没有直接问「是不是 GPU 画的」的接口；浏览器关了硬件加速或显卡进了黑名单时，这里会是
 * SwiftShader、llvmpipe、Software、Basic Render 这类软件渲染器，或者干脆建不出 WebGL，2D 画布这时也多半是 CPU 画的。
 * 只取一次（建上下文有开销），页面一打开、还在登录页时就取（Main.main）。
 */
object GpuName:
  /** 渲染器名的最大长度（日志一行别太长） */
  val MaxLength = 120
  private val UnmaskedRenderer = 0x9246

  lazy val value: String =
    try
      val c  = dom.document.createElement("canvas").asInstanceOf[dom.HTMLCanvasElement]
      val gl = c.getContext("webgl").asInstanceOf[js.Dynamic]
      if js.isUndefined(gl) || gl == null then "无 WebGL"
      else
        val info = gl.getExtension("WEBGL_debug_renderer_info")
        val name =
          if info == null || js.isUndefined(info) then gl.getParameter(gl.RENDERER)
          else gl.getParameter(UnmaskedRenderer)
        val lose = gl.getExtension("WEBGL_lose_context")
        if lose != null && !js.isUndefined(lose) then
          val _ = lose.loseContext()
        Option(name).filterNot(js.isUndefined).map(_.toString.trim).filter(_.nonEmpty).fold("未知")(_.take(MaxLength))
    catch case NonFatal(_) => "未知"
