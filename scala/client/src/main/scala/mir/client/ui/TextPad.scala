package mir.client.ui

import org.scalajs.dom

/**
 * 多行输入框（#1603，行会公告、职位文本）：画布上打不了字，用一个网页 textarea 盖在编辑窗口的文字区上（原版 TMemo）。
 * 打字时的按键不给游戏（F 键、数字键、空格都是快捷键）；Esc 交给 onEscape（关编辑窗口）。
 */
final class TextPad(onEscape: () => Unit):
  private val area: dom.HTMLTextAreaElement =
    val el = dom.document.createElement("textarea").asInstanceOf[dom.HTMLTextAreaElement]
    el.id = "pad"
    el.setAttribute("autocomplete", "off")
    el.setAttribute("spellcheck", "false")
    el.classList.add("hidden")
    dom.document.body.appendChild(el)
    el

  area.addEventListener(
    "keydown",
    (e: dom.KeyboardEvent) =>
      e.stopPropagation()
      if e.key == "Escape" then onEscape()
  )

  def isOpen: Boolean = !area.classList.contains("hidden")

  /** 打开并填好 text（光标放到最后） */
  def open(text: String): Unit =
    area.value = text
    area.classList.remove("hidden")
    area.focus()
    area.setSelectionRange(text.length, text.length)

  /** 摆到 (x, y) 处（CSS 像素），宽 w、高 h；每帧调，没变不动 */
  def place(x: Double, y: Double, w: Double, h: Double): Unit =
    val st = area.style
    val (l, t, ww, hh) = (s"${x}px", s"${y}px", s"${w}px", s"${h}px")
    if st.left != l then st.left = l
    if st.top != t then st.top = t
    if st.width != ww then st.width = ww
    if st.height != hh then st.height = hh

  def text: String = area.value

  def close(): Unit =
    area.classList.add("hidden")
    area.blur()
