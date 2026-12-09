package mir.client

import zio.json.*
import zio.test.*

import scala.scalajs.js

/** 老 Safari（14.0 及以下）没有 WeakRef 时补上替身，Scala.js 的 WeakReference 和 zio-json 编码照常（#1864）。 */
object BrowserCompatSpec extends ZIOSpecDefault:
  private val global = js.Dynamic.global.globalThis

  /** 拿掉全局的 WeakRef 跑 body，跑完放回原生的 */
  private def withoutWeakRef[A](body: => A): A =
    val native = global.WeakRef
    js.special.delete(global, "WeakRef")
    try body
    finally global.WeakRef = native

  def spec = suite("BrowserCompat")(
    test("原生有 WeakRef 时什么都不补") {
      val native = global.WeakRef
      assertTrue(BrowserCompat.install().isEmpty, global.WeakRef eq native)
    },
    test("没有 WeakRef 时补上替身：WeakReference 取得回原对象，编 JSON 不报错") {
      final case class Msg(a: Int, b: List[String])
      given JsonEncoder[Msg] = DeriveJsonEncoder.gen
      withoutWeakRef {
        val before    = js.typeOf(global.WeakRef)
        val installed = BrowserCompat.install()
        val referent  = new Object
        val ref       = new java.lang.ref.WeakReference(referent)
        assertTrue(
          before == "undefined",
          installed == List("WeakRef"),
          ref.get() eq referent,
          Msg(1, List("x")).toJson == """{"a":1,"b":["x"]}"""
        )
      }
    }
  )
