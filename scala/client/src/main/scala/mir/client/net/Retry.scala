package mir.client.net

import org.scalajs.macrotaskexecutor.MacrotaskExecutor.Implicits.*

import scala.concurrent.{Future, Promise}
import scala.scalajs.js

/** HTTP 请求回了非成功的状态码（404 另有 Assets.Missing）。 */
final case class HttpStatus(url: String, status: Int) extends Exception(s"$url $status")

/**
 * 启动时（查登录、读游戏数据）遇到网络瞬断自动重试（#1422）：手机切网、Safari 恢复后台标签页时，
 * 第一下请求常常直接失败（Chrome「Failed to fetch」、Safari「Load failed」），以前就停在「出错了」等玩家自己刷新。
 *
 * 只重试「过一会就会好」的失败（`transient`）；数据有误、没登录这类重试也没用的照旧马上报错。
 */
object Retry:
  /** 每次重试前等多久：共 5 次、约半分钟（单个文件的下载本身还带几次快速重试，见 Assets） */
  val BackoffMs: List[Int] = List(1000, 2000, 4000, 8000, 16000)

  /**
   * 网络瞬断：fetch 自己抛的 TypeError（请求根本没到服务端或半路断了），
   * 或服务端回 5xx（部署换版那几秒网关回 502/503）。
   */
  def transient(e: Throwable): Boolean = e match
    case js.JavaScriptException(_: js.TypeError) => true
    case HttpStatus(_, status)                   => status >= 500
    case _                                       => false

  /**
   * 跑 step，遇到网络瞬断按 backoff 等一会再从头跑；每次要等之前先告诉 waiting 这是第几次重试（从 1 起），让页面显示出来。
   * 次数用完仍失败、或不是网络瞬断，把最后那次的失败原样交出去。
   */
  def onNetwork[A](waiting: Int => Unit, backoff: List[Int] = BackoffMs)(step: () => Future[A]): Future[A] =
    def go(left: List[Int], n: Int): Future[A] =
      step().recoverWith {
        case e if transient(e) =>
          left match
            case delay :: rest =>
              waiting(n)
              sleep(delay).flatMap(_ => go(rest, n + 1))
            case Nil => Future.failed(e)
      }
    go(backoff, 1)

  private def sleep(ms: Int): Future[Unit] =
    val p = Promise[Unit]()
    js.timers.setTimeout(ms.toDouble)(p.success(()))
    p.future
