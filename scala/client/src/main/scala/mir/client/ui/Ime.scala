package mir.client.ui

import org.scalajs.dom

import scala.scalajs.js

/**
 * 中文输入法（IME）组字：拼音还没选完时按的回车、Esc 是给输入法选字、收起候选的，不是给输入框的（#1747）。
 * Chrome 组字中的 keydown 带 isComposing = true；Safari（Mac、iPhone）回车选字时 compositionend 先到，keydown 的 isComposing 已是 false，
 * 只能认 keyCode 229（浏览器给「交给输入法处理的按键」的统一码）。两样有一样就算在组字。
 */
object Ime:
  /** 已废弃但各家都还给的 keyCode：229 = 这个按键交给了输入法 */
  private val ImeKeyCode = 229

  def composing(e: dom.KeyboardEvent): Boolean =
    val raw = e.asInstanceOf[js.Dynamic]
    js.typeOf(raw.isComposing) == "boolean" && raw.isComposing.asInstanceOf[Boolean] || e.keyCode == ImeKeyCode
