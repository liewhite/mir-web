package mir.client.net

import zio.ZIO
import zio.test.*

import scala.concurrent.Future
import scala.scalajs.js

/** 启动时网络瞬断自动重试（#1422） */
object RetrySpec extends ZIOSpecDefault:
  private val offline = js.JavaScriptException(new js.TypeError("Load failed"))

  /** 前 failures 次按 fail 失败、之后成功；记下 step 跑了几次、waiting 收到哪些次数 */
  private def run(failures: Int, fail: Throwable, backoff: List[Int]) =
    var calls   = 0
    val waits   = List.newBuilder[Int]
    val outcome = Retry.onNetwork(waits += _, backoff) { () =>
      calls += 1
      if calls <= failures then Future.failed(fail) else Future.successful(calls)
    }
    ZIO.fromFuture(_ => outcome).either.map(r => (r, calls, waits.result()))

  def spec = suite("Retry")(
    test("网络瞬断（fetch 的 TypeError、5xx）算，数据有误、404、401 不算") {
      assertTrue(
        Retry.transient(offline),
        Retry.transient(HttpStatus("assets/data/game.json", 502)),
        !Retry.transient(HttpStatus("assets/data/game.json", 401)),
        !Retry.transient(Exception("游戏数据有误：x")),
        !Retry.transient(js.JavaScriptException(new js.SyntaxError("bad json")))
      )
    },
    test("断两下后通了：重试两次成功，页面看到第 1、2 次") {
      for (r, calls, waits) <- run(2, offline, List(0, 0, 0))
      yield assertTrue(r == Right(3), calls == 3, waits == List(1, 2))
    },
    test("一直不通：次数用完交出最后的网络错误") {
      for (r, calls, waits) <- run(99, offline, List(0, 0))
      yield assertTrue(r.left.toOption.exists(Retry.transient), calls == 3, waits == List(1, 2))
    },
    test("不是网络问题的不重试") {
      for (r, calls, waits) <- run(99, Exception("游戏数据有误"), List(0, 0))
      yield assertTrue(r.isLeft, calls == 1, waits.isEmpty)
    }
  )
