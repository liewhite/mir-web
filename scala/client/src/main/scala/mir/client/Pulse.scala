package mir.client

import org.scalajs.dom

import scala.scalajs.js
import scala.util.control.NonFatal

/**
 * 后台也不停的定时（#1510）：浏览器把后台页面的 requestAnimationFrame 停掉、setInterval 压到每秒甚至每分钟一次，
 * 专门的后台线程（Worker）里的定时器不受这层限制。所以由一个 Worker 按间隔发消息叫醒页面，页面收到消息照常跑
 * （消息不会被压慢）。整个页面被浏览器冻住（省电、省内存模式）时 Worker 也停，那就没办法。
 * 浏览器不让开 Worker 时退回普通的 setInterval。
 */
object Pulse:
  /** 每 ms 毫秒调一次 f（页面在后台也照常）。 */
  def every(ms: Int)(f: () => Unit): Unit =
    worker(ms) match
      case Some(w) => w.onmessage = (_: dom.MessageEvent) => f()
      case None    => dom.window.setInterval(f, ms): Unit

  private def worker(ms: Int): Option[dom.Worker] =
    try
      val src  = s"setInterval(function(){postMessage(0)},$ms)"
      val blob = new dom.Blob(js.Array(src), new dom.BlobPropertyBag { `type` = "text/javascript" })
      Some(new dom.Worker(dom.URL.createObjectURL(blob)))
    catch case NonFatal(_) => None
