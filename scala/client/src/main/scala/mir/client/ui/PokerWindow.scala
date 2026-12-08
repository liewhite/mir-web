package mir.client.ui

import mir.client.input.Pt
import mir.poker.{Card, Move}
import mir.protocol.{GameCmd, PokerChoice, PokerSeatState, PokerSeatView, PokerView, Tone}

/**
 * 德州扑克的牌桌（#1774，本服加，原版没有界面，自己画）：坐下后盖在画面中间，放到屏幕放得下的最大。
 * 一切以服务端发来的牌桌（view.poker）为准：座位、筹码、押注、公共牌、底池、轮到谁和倒计时、摊牌亮出的牌和输赢。
 *
 * - 自己固定在下面正中，别的座位按座位号绕桌一圈；庄家座位旁一个「D」，轮到谁说话谁的框变黄、下面一条倒计时。
 * - 轮到自己时下面一排键：弃牌、过牌/跟注、加注（−/+ 一个大盲，半池、一池，「加注到 N」确认）、全下。
 * - 右上：收起（看看游戏画面、聊天，顶上留一个「回到牌桌」键，轮到你时变黄）、补筹码（不在打这一手时）、离座（在打这一手时先确认会弃牌）。
 * - Esc、关全部窗口都不离座：离座只能点「离座」（或走远、下线）。
 */
final class PokerWindow(ui: ClassicUi) extends Window:
  import PokerWindow.*
  import ui.g

  private var hidden  = false
  /** 加注滑到多少（这一轮自己总共押到多少）；换了一手、能加的范围变了就回到最少 */
  private var raiseTo = 0L
  private var raiseKey = (0L, 0L, 0L)

  private def table: Option[PokerView] = ui.client.view.poker

  def isOpen: Boolean = table.isDefined
  /** 牌桌由服务端决定开关：这里什么也不做（不因为 Esc、换窗口离座） */
  def close(): Unit = ()

  /** 刚入座：牌桌摊开 */
  def opened(): Unit = hidden = false

  def draw(m: Me): Unit = table.foreach { t =>
    if hidden then drawPill(t) else drawTable(t)
  }

  // ---------------- 收起时顶上的小键 ----------------

  private def drawPill(t: PokerView): Unit =
    val s    = ui.ctlScale
    val mine = t.choice.isDefined
    val label = if mine then "轮到你了！回到牌桌" else "回到牌桌"
    val w    = (g.width(label) + 20) * s
    val r    = Rect((ui.W - w) / 2, 4 + ui.safe.top, w, 22 * s)
    g.scaled(r.x, r.y, s) {
      g.roundRect(Rect(0, 0, r.w / s, 22), 6, if mine then "#8a6a00" else "rgba(20,60,36,.9)", Some("#e8c56a"))
      g.text(label, 10, 5, if mine then "#fff27a" else "#fff", bold = true)
    }
    ui.button(Button(r, () => hidden = false))

  // ---------------- 牌桌 ----------------

  private def drawTable(t: PokerView): Unit =
    // 手机、电脑都放到屏幕放得下的最大（用户 12-08 16:25「牌桌画面占比大一些」；之前电脑按 1 倍，只占屏幕一半多）
    // 扣掉安全区（#1779：iPhone 横屏底部横条、刘海那边不放键）
    val in = ui.safe
    val aw = ui.W - in.left - in.right
    val ah = ui.H - in.top - in.bottom
    val s  = math.min((aw - Margin) / W, (ah - Margin) / H)
    val o  = Pt(math.round(in.left + (aw - W * s) / 2).toDouble, math.max(in.top, math.round(in.top + (ah - H * s) / 2).toDouble))
    def toUi(r: Rect) = Rect(o.x + r.x * s, o.y + r.y * s, r.w * s, r.h * s)
    ui.area(toUi(Rect(0, 0, W, H)))
    val now  = ui.client.serverNow.value
    val keys = buttons(t)
    g.scaled(o.x, o.y, s) {
      g.roundRect(Rect(0, 0, W, H), 10, "#0c120e", Some("#c9a060"), 2)
      g.ellipse(Center.x, Center.y, 250, 98, "#1d5a33", Some("#7a4a1c"), 8)
      g.ellipse(Center.x, Center.y, 244, 92, "#1f6338", Some("#2f8a50"), 1)
      g.text(s"${t.stake}  盲注 ${PokerInfo.money(t.smallBlind)}/${PokerInfo.money(t.bigBlind)}${if t.hand > 0 then s"  第 ${t.hand} 手" else ""}", 12, 9, "#e8c56a", bold = true)
      drawBoard(t)
      t.sitters.foreach(sv => drawSeat(t, sv, now))
      drawStatus(t, now)
      keys.foreach { k =>
        val down = ui.isPressed(toUi(k.r))
        g.roundRect(k.r, 5, if down then k.down else k.fill, Some("#e8c56a"))
        g.text(k.label, k.r.x + (k.r.w - g.width(k.label)) / 2, k.r.y + (k.r.h - 12) / 2, "#fff", bold = true)
      }
    }
    keys.foreach(k => ui.button(Button(toUi(k.r), k.act)))

  /** 底池和公共牌（没发的位置画空框） */
  private def drawBoard(t: PokerView): Unit =
    val pot = if t.pot > 0 then s"底池 ${PokerInfo.money(t.pot)}" else ""
    g.text(pot, Center.x - g.width(pot) / 2, BoardY - 20, "#ffe08a", bold = true)
    (0 until BoardCards).foreach { i =>
      val r = Rect(Center.x - (BoardCards * (CardW + 6) - 6) / 2 + i * (CardW + 6), BoardY, CardW, CardH)
      t.board.lift(i).fold(g.roundRect(r, 4, "rgba(0,0,0,.18)", Some("rgba(255,255,255,.18)")))(c => face(c, r))
    }

  /** 一个座位：框（名字、筹码、状态）、押注、庄家标记、底牌（自己的大牌，别人的小牌或牌背）、轮到他时的倒计时 */
  private def drawSeat(t: PokerView, sv: PokerSeatView, now: Long): Unit =
    val c    = slotOf(t, sv.seat)
    val box  = Rect(c.x - BoxW / 2, c.y - BoxH / 2, BoxW, BoxH)
    val turn = t.toAct.contains(sv.seat)
    val mine = sv.seat == t.you
    val fill = sv.state match
      case PokerSeatState.Folded | PokerSeatState.Waiting => "rgba(40,40,40,.92)"
      case _                                               => if mine then "rgba(30,44,80,.95)" else "rgba(20,28,40,.95)"
    g.roundRect(box, 6, fill, Some(if turn then "#ffe600" else if sv.won > 0 then "#7cff6a" else "#8a7a5a"), if turn then 2.5 else 1)
    g.text(sv.name, box.x + 6, box.y + 4, if sv.state == PokerSeatState.Folded then "#999" else "#fff", bold = true)
    g.text(PokerInfo.money(sv.stack), box.x + 6, box.y + 20, "#ffd96b")
    val tag = sv.state match
      case PokerSeatState.Playing => sv.last.fold("")(_.label)
      case other                  => other.label
    if tag.nonEmpty then g.text(tag, box.x + box.w - g.width(tag) - 6, box.y + 20, if sv.state == PokerSeatState.AllIn then "#ff8a5a" else "#bbb")
    if t.button.contains(sv.seat) then
      g.circle(box.x + box.w - 2, box.y + 2, 8, "#fff", Some("#333"))
      g.text("D", box.x + box.w - 6, box.y - 4, "#000")
    if turn then t.deadline.foreach { d =>
      val left = ((d.value - now).toDouble / t.actMs.max(1L).toDouble).max(0).min(1)
      g.rect(box.x + 4, box.y + box.h - 5, (box.w - 8) * left, 3, if left < 0.3 then "#ff5040" else "#ffe600")
    }
    // 押注：在座位和桌子中心之间
    if sv.bet > 0 then
      val bx = c.x + (Center.x - c.x) * BetPull
      val by = c.y + (Center.y - c.y) * BetPull
      val txt = PokerInfo.money(sv.bet)
      g.circle(bx - g.width(txt) / 2 - 8, by + 6, 6, "#c0392b", Some("#fff"))
      g.text(txt, bx - g.width(txt) / 2, by, "#fff", bold = true)
    if sv.won > 0 then
      val w = s"赢 ${PokerInfo.money(sv.won)}${sv.hand.fold("")(h => s"（$h）")}"
      g.text(w, c.x - g.width(w) / 2, box.y - 16, "#7cff6a", bold = true)
    // 底牌
    if mine then
      sv.cards.zipWithIndex.foreach((cd, i) => face(cd, Rect(box.x + box.w + 8 + i * (BigW + 4), box.y - 18, BigW, BigH)))
    else
      val inHand = t.playing && (sv.state == PokerSeatState.Playing || sv.state == PokerSeatState.AllIn)
      // 别人的牌摆在座位框朝桌子里那一侧：左右两边的放框旁边，上面的放框下面
      val (cx, cy) =
        if c.x > Center.x + SideGap then (box.x - 2 * (SmallW + 2) - 2, box.y + (box.h - SmallH) / 2)
        else if c.x < Center.x - SideGap then (box.x + box.w + 4, box.y + (box.h - SmallH) / 2)
        else (c.x - SmallW - 1, box.y + box.h + 2)
      if sv.cards.nonEmpty then sv.cards.zipWithIndex.foreach((cd, i) => face(cd, Rect(cx + i * (SmallW + 2), cy, SmallW, SmallH)))
      else if inHand then (0 until 2).foreach(i => back(Rect(cx + i * (SmallW + 2), cy, SmallW, SmallH)))

  /** 下面一行字：轮到谁、等下一手、等人开局 */
  private def drawStatus(t: PokerView, now: Long): Unit =
    val secs = (d: mir.core.Millis) => math.max(0L, (d.value - now + 999) / 1000)
    val text =
      if t.choice.isDefined then ""
      else if t.me.exists(_.state == PokerSeatState.Waiting) && t.playing then "牌局进行中，下一手发牌给你"
      else if t.playing then
        t.toAct.flatMap(id => t.sitters.find(_.seat == id)).fold("")(sv => s"等 ${sv.name} 说话${t.deadline.fold("")(d => s"（${secs(d)} 秒）")}")
      else
        t.nextAt.fold {
          val need = t.minPlayers - t.sitters.count(_.stack > 0)
          s"等人入座：凑够 ${t.minPlayers} 人开局，还差 ${need.max(0)} 人"
        }(d => s"下一手 ${secs(d)} 秒后发牌")
    if text.nonEmpty then g.text(text, Center.x - g.width(text) / 2, ActY + 8, "#ddd", bold = true)

  // ---------------- 键 ----------------

  private final case class Key(r: Rect, label: String, act: () => Unit, fill: String = "#3a2a16", down: String = "#7a5a2a")

  private def buttons(t: PokerView): List[Key] =
    val me = t.me
    val inThisHand = t.playing && me.exists(m => m.state == PokerSeatState.Playing || m.state == PokerSeatState.AllIn)
    val top = List(
      Key(Rect(W - 60, 5, 52, 20), "离座", () => leave(inThisHand)),
      Key(Rect(W - 120, 5, 52, 20), "收起", () => hidden = true)
    ) ++ Option.when(!inThisHand && me.exists(_.stack < t.maxBuyIn))(Key(Rect(W - 190, 5, 62, 20), "补筹码", () => topUp(t))).toList
    top ++ t.choice.toList.flatMap(c => actions(t, c))

  /** 轮到自己的一排键 */
  private def actions(t: PokerView, c: PokerChoice): List[Key] =
    val key = (t.hand, c.minRaiseTo, c.maxRaiseTo)
    if key != raiseKey then
      raiseKey = key
      raiseTo = c.minRaiseTo
    raiseTo = raiseTo.max(c.minRaiseTo).min(c.maxRaiseTo)
    val send = (m: Move) => ui.send(GameCmd.PokerAct(t.hand, m))
    val myBet   = t.me.fold(0L)(_.bet)
    val current = myBet + c.call
    def potTo(frac: Double) = (current + ((t.pot + c.call) * frac).toLong).max(c.minRaiseTo).min(c.maxRaiseTo)
    val step = t.bigBlind
    val y    = ActY
    val base = List(
      Key(Rect(8, y, 64, ActH), "弃牌", () => send(Move.Fold), "#5a1a1a", "#8a2a2a"),
      if c.canCheck then Key(Rect(78, y, 118, ActH), "过牌", () => send(Move.Check), "#1a4a2a", "#2a7a4a")
      else Key(Rect(78, y, 118, ActH), s"跟注 ${PokerInfo.money(c.call)}", () => send(Move.Call), "#1a4a2a", "#2a7a4a")
    )
    val raise =
      if !c.canRaise then Nil
      else
        val bet = if current == 0 then "下注" else "加注到"
        List(
          Key(Rect(202, y, 28, ActH), "−", () => raiseTo = (raiseTo - step).max(c.minRaiseTo)),
          Key(Rect(232, y, 140, ActH), s"$bet ${PokerInfo.money(raiseTo)}", () => send(if raiseTo >= c.maxRaiseTo then Move.AllIn else Move.Raise(raiseTo)), "#4a3a10", "#7a6a20"),
          Key(Rect(374, y, 28, ActH), "+", () => raiseTo = (raiseTo + step).min(c.maxRaiseTo)),
          Key(Rect(406, y, 52, ActH), "半池", () => raiseTo = potTo(0.5)),
          Key(Rect(460, y, 52, ActH), "一池", () => raiseTo = potTo(1)),
          Key(Rect(514, y, 118, ActH), s"全下 ${PokerInfo.money(c.maxRaiseTo - myBet)}", () => send(Move.AllIn), "#6a2a00", "#9a4a10")
        )
    base ++ raise

  private def leave(inThisHand: Boolean): Unit =
    if !inThisHand then ui.send(GameCmd.PokerLeave)
    else
      val mid = Rect(ui.W / 2 - 150, ui.H / 2 - 40, 300, 40)
      ui.itemMenu.show(ItemMenu(List(Line("这一手还在打：现在离座就是弃牌，已押的筹码留在池里。", Tint.Bad), Line("桌上剩的筹码换回金币。")),
        List(MenuAction("确定离座", () => ui.send(GameCmd.PokerLeave)), MenuAction("接着打", () => ())), mid))

  private def topUp(t: PokerView): Unit =
    val room  = t.maxBuyIn - t.me.fold(0L)(_.stack)
    val have  = ui.client.view.stats.fold(0L)(_.gold.value.toLong)
    // 抽水照服务端发来的（#1779：不读页面自己的表）
    val stake = PokerInfo.stakeOf(t)
    val most  = room.min(stake.affordable(have)).max(0L)
    ui.ask(s"补筹码：最多补 $most 金币（桌上不超过 ${t.maxBuyIn}，另付 ${PokerInfo.pct(stake)} 抽水，你有 $have）", most.toString) { text =>
      text.trim.replace(",", "").toLongOption match
        case Some(n) if n > 0 && n <= most => ui.send(GameCmd.PokerTopUp(n))
        case Some(n) if n > most           => ui.message(s"最多补 $most", Tone.Bad)
        case _                             => ui.message("要填一个大于 0 的数", Tone.Bad)
    }

  // ---------------- 牌 ----------------

  /** 牌面：白底圆角，左上点数、中间花色（红桃方块红色） */
  private def face(c: Card, r: Rect): Unit =
    g.roundRect(r, 4, "#fdfdf6", Some("#555"))
    val color = if c.suit.red then "#d01818" else "#111"
    val k     = r.h / CardH
    g.scaled(r.x + 3 * k, r.y + 2 * k, k * RankScale) { g.text(c.rank.label, 0, 0, color, bold = false) }
    g.scaled(r.x + r.w / 2 - 7 * k * SuitScale, r.y + r.h / 2 - 4 * k, k * SuitScale) { g.text(c.suit.symbol, 0, 0, color) }

  /** 牌背 */
  private def back(r: Rect): Unit =
    g.roundRect(r, 3, "#2a3f8a", Some("#ddd"))
    g.roundRect(Rect(r.x + 2, r.y + 2, r.w - 4, r.h - 4), 2, "#3a5ab0", Some("#8aa0e0"))

  /** 座位号 → 桌边的位置：自己在下面正中，别人按座位号顺时针绕一圈 */
  private def slotOf(t: PokerView, seat: Int): Pt =
    val rel = ((seat - t.you) % t.seats + t.seats) % t.seats
    Slots(rel * Slots.size / t.seats)


object PokerWindow:
  /** 牌桌的界面像素大小（手机按触屏倍数放大，放不下就缩） */
  val W = 640.0
  val H = 352.0
  /** 放大后四周至少留这么多界面像素 */
  private val Margin = 4.0
  private val Center = Pt(320, 170)
  private val BoxW   = 116.0
  private val BoxH   = 40.0
  private val CardW  = 36.0
  private val CardH  = 50.0
  private val BigW   = 40.0
  private val BigH   = 56.0
  private val SmallW = 20.0
  private val SmallH = 28.0
  private val BoardCards = 5
  /** 座位离桌子中线超过这么多算在左右两边 */
  private val SideGap = 50.0
  /** 押注摆在座位往桌子中心走这么多（比例） */
  private val BetPull = 0.55
  private val BoardY = 145.0
  private val ActY   = 310.0
  private val ActH   = 32.0
  private val RankScale = 1.5
  private val SuitScale = 2.0
  /** 六个位置（座位框中心）：下、左下、左上、上、右上、右下 */
  private val Slots = Vector(Pt(320, 268), Pt(84, 222), Pt(84, 96), Pt(320, 48), Pt(556, 96), Pt(556, 222))
