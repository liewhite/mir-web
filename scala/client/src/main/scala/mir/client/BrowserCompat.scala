package mir.client

import scala.scalajs.js

/**
 * 老浏览器缺的、Scala.js 运行库或依赖库直接用到的全局对象，在入口最先补上（#1864）。
 *
 * - `WeakRef`：Safari 14.1 才有。Scala.js 的 `java.lang.ref.WeakReference` 直接 `new WeakRef(…)`，zio-json 编码用的
 *   写缓冲池（`JsonEncoder.FastStringWritePool`）就是它，所以 Safari 14.0（含 iOS 14.4 及以下）一发消息就抛
 *   `ReferenceError: Can't find variable: WeakRef`。没有原生的就用强引用顶上：`deref` 总返回原对象，只是不让垃圾回收收走，
 *   池子里那几个缓冲多占一点内存无妨。运行库只用到构造和 `deref`（不用 FinalizationRegistry）。
 *
 * 只补缺的，原生有的不动。要在任何编解码 JSON 之前调用（`Main.main` 第一行）。
 */
object BrowserCompat:
  /** 补上缺的全局对象，返回这次补了哪些（给测试和报错排查看） */
  def install(): List[String] =
    val global = js.Dynamic.global.globalThis
    Shims.filter((name, _) => js.typeOf(global.selectDynamic(name)) == "undefined").map { (name, ctor) =>
      global.updateDynamic(name)(ctor)
      name
    }

  private val Shims: List[(String, js.Dynamic)] = List("WeakRef" -> js.constructorOf[StrongRef])

  /** `WeakRef` 的强引用替身：接口同原生（构造传对象、`deref()` 取回），但一直拿着它 */
  private final class StrongRef(target: js.Any) extends js.Object:
    def deref(): js.Any = target
