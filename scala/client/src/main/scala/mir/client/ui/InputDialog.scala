package mir.client.ui

import mir.client.input.Pt
import org.scalajs.dom

/** 问一行字：提示（照原版写在框里，多长都折行）、预填、确定后（不空）做什么。 */
final case class InputAsk(hint: String, prefill: String, done: String => Unit)

/**
 * 输入对话框（#1741，照原版 FState.pas DMessageDlg 带输入框的用法 mbAbort：prguse 360 底图、提示白字 BoldTextOut、
 * 中间一个黑底输入框 EdDlgEdit（最多 30 字）、「确定」361 /「取消」365）：建行会、行会战、悬赏、交易金币、加好友等要打字的地方都用它
 * （ClassicUi.ask），不再借底栏聊天框。画布上打不了字（手机要弹系统键盘），输入框是一个网页 input，每帧摆到框里输入区上。
 * 回车 = 确定、Esc = 取消；开着时挡住底下的点击（原版是模态框）。手机上弹出的键盘占掉屏幕下半，所以触屏设备上框贴顶摆。
 */
final class InputDialog(ui: ClassicUi) extends Window:
  import InputDialog.*
  import ui.g

  private var ask = Option.empty[InputAsk]

  private val input: dom.HTMLInputElement =
    val el = dom.document.createElement("input").asInstanceOf[dom.HTMLInputElement]
    el.id = "ask"
    el.maxLength = MaxChars
    el.setAttribute("enterkeyhint", "done")
    el.setAttribute("autocomplete", "off")
    el.classList.add("hidden")
    dom.document.body.appendChild(el)
    el

  input.addEventListener(
    "keydown",
    (e: dom.KeyboardEvent) =>
      // 打字时的按键不给游戏（F 键、数字键、空格都是快捷键）；输入法组字时的回车、Esc 是选字用的，不当确定、取消（#1747）
      e.stopPropagation()
      if !Ime.composing(e) && key(e.key) then e.preventDefault()
  )

  def isOpen: Boolean = ask.isDefined

  /** 打开（要在点击里调：手机上聚焦输入框才弹键盘）；已开着的换成新的。 */
  def open(a: InputAsk): Unit =
    ask = Some(a)
    input.value = a.prefill
    input.classList.remove("hidden")
    input.focus()
    input.setSelectionRange(a.prefill.length, a.prefill.length) // 光标放到预填的字后面（Safari 聚焦时会放到最前）

  def close(): Unit =
    ask = None
    input.classList.add("hidden")
    input.blur()

  /** 开着时的按键（输入框里、或焦点离开输入框后按在画面上）：回车确定、Esc 取消，接了返回 true。 */
  def key(k: String): Boolean = k match
    case "Enter"  => confirm(); true
    case "Escape" => close(); true
    case _        => false

  private def confirm(): Unit = ask.foreach { a =>
    val text = input.value.trim
    close()
    if text.nonEmpty then a.done(text)
  }

  def draw(m: Me): Unit = ask.foreach { a =>
    val s = math.min(ui.ctlScale, math.min((ui.W - 8) / Width, (ui.H - 8) / Height))
    val o =
      if ui.touch then Pt(math.round((ui.W - Width * s) / 2).toDouble, ui.safe.top + Margin)
      else ui.dialogOrigin(Width * s, Height * s)
    def toUi(r: Rect) = Rect(o.x + r.x * s, o.y + r.y * s, r.w * s, r.h * s)
    val lines = Gfx.breakText(a.hint, Width - TextX * 2, g.width)
    val field = Rect(FieldX, math.max(FieldY, TextY + lines.size * LineH + 4), Width - FieldX * 2, FieldH)
    // 模态：整个画面都挡住，框外点了也不落到游戏里
    ui.area(Rect(0, 0, ui.W, ui.H))
    g.scaled(o.x, o.y, s) {
      g.img(Gfx.Main, Face, 0, 0)
      lines.zipWithIndex.foreach((t, i) => g.text(t, TextX, TextY + i * LineH, "#fff", bold = true))
      g.img(Gfx.Main, if ui.isPressed(toUi(OkBtn)) then OkImg + 1 else OkImg, OkBtn.x, OkBtn.y)
      g.img(Gfx.Main, if ui.isPressed(toUi(CancelBtn)) then CancelImg + 1 else CancelImg, CancelBtn.x, CancelBtn.y)
    }
    val css = ui.env.uiScale()
    val f   = toUi(field)
    place(f.x * css, f.y * css, f.w * css, f.h * css)
    ui.button(Button(toUi(OkBtn), () => confirm()))
    ui.button(Button(toUi(CancelBtn), () => close()))
  }

  /** 摆输入框（CSS 像素）；每帧调，没变不动 */
  private def place(x: Double, y: Double, w: Double, h: Double): Unit =
    val st = input.style
    val (l, t, ww, hh) = (s"${x}px", s"${y}px", s"${w}px", s"${math.max(h, ChatInput.MinHeightCss)}px")
    if st.left != l then st.left = l
    if st.top != t then st.top = t
    if st.width != ww then st.width = ww
    if st.height != hh then st.height = hh

object InputDialog:
  /** 原版图号（prguse）：底图 360（452×179），「确定」361、「取消」365（按下是下一张） */
  val Face      = 360
  val OkImg     = 361
  val CancelImg = 365
  val Width     = 452.0
  val Height    = 179.0
  /** 原版 DMessageDlg：提示从 (39, 38) 起一行 14；按钮在 126 行，「取消」在 XBase 324、「确定」再往左 110 */
  val TextX     = 39.0
  val TextY     = 38.0
  val LineH     = 14.0
  val CancelBtn = Rect(324, 126, 80, 34)
  val OkBtn     = Rect(214, 126, 80, 34)
  /** 原版 EdDlgEdit：宽 = 框宽 − 70、水平居中，竖直在框中线上方 10 点；手机上至少 ChatInput.MinHeightCss 高 */
  val FieldX    = 35.0
  val FieldY    = 66.0
  val FieldH    = 24.0
  /** 原版 EdDlgEdit.MaxLength */
  val MaxChars  = 30
  /** 触屏上离屏幕顶的空隙 */
  val Margin    = 4.0
