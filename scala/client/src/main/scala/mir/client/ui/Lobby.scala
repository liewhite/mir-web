package mir.client.ui

import mir.client.assets.Assets
import mir.client.game.LoginForm
import mir.client.net.{AccountApi, Retry}
import mir.protocol.SessionCmd
import org.scalajs.dom
import org.scalajs.macrotaskexecutor.MacrotaskExecutor.Implicits.*

import scala.concurrent.Future

/**
 * 进游戏前的加载页（index.html 里的 #loading）：加载进度、出错原因；没登录时先进原版登录画面（ui.LoginScene，能注册）。
 * 选人、建角色是画布上的原版画面（ui.CharSelect）。
 */
final class Lobby(send: SessionCmd => Unit):
  import Lobby.*

  def status(text: String): Unit = Lobby.status(text)

  def fail(text: String): Unit =
    show()
    status(text)

  def show(): Unit = $[dom.HTMLElement]("#loading").classList.remove("hidden")
  def hide(): Unit = $[dom.HTMLElement]("#loading").classList.add("hidden")

  def loggedIn(account: String): Unit =
    status(s"$account，读取角色…")
    send(SessionCmd.ListChars)

object Lobby:
  private def $[T <: dom.Element](sel: String): T = dom.document.querySelector(sel).asInstanceOf[T]

  /** 没登录就进登录画面（加载页先收起），登录或注册成功、石门开完才返回登录框的经过；带 cookie 回来的返回空。 */
  def ensureLogin(): Future[Option[LoginForm]] =
    Retry.onNetwork(retrying)(() => AccountApi.loggedIn()).flatMap { ok =>
      if ok then Future.successful(None)
      else
        $[dom.HTMLElement]("#loading").classList.add("hidden")
        for
          assets <- Assets.load()
          sent   <- LoginScene($[dom.HTMLCanvasElement]("#game"), assets).run()
        yield
          $[dom.HTMLElement]("#loading").classList.remove("hidden")
          Some(sent)
    }

  /** 加载页上的状态文字（进游戏前的各步、出错原因）。 */
  def status(text: String): Unit = $[dom.HTMLElement]("#status").textContent = text

  /** 启动时网络不通、正在自动重试（#1422） */
  def retrying(n: Int): Unit = status(s"网络不通，正在重试（第 $n 次）…")

  /** 启动失败：显示原因；网络原因的（自动重试也没好）再给个「重新加载」按钮，不用玩家自己找刷新 */
  def bootFailed(text: String, offerReload: Boolean): Unit =
    status(text)
    if offerReload then
      val b = $[dom.HTMLButtonElement]("#reload")
      b.onclick = _ => dom.window.location.reload()
      b.classList.remove("hidden")

  /** 页面刷不成新版、旧页面没法接着玩（#1486）：盖住游戏画面显示原因，「重新加载」按钮按 reload 刷新 */
  def mustReload(text: String, reload: () => Unit): Unit =
    $[dom.HTMLElement]("#loading").classList.remove("hidden")
    status(text)
    val b = $[dom.HTMLButtonElement]("#reload")
    b.onclick = _ => reload()
    b.classList.remove("hidden")
