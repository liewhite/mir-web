package mir.client.ui

import mir.client.input.Pt
import mir.protocol.{GuildView, Look, SocialCmd, Tone}
import mir.rules.{GuildRank, GuildRules}

/** 行会窗口的哪一页（原版 DGDHome / DGDList / DGDChat）。 */
enum GuildPage:
  case Home, Members, Chat

/**
 * 行会窗口（#1603，照原版 FState.pas DGuildDlg：prguse 180 底图 628×453，按钮图 182–202、滚动 372/373）。
 * 底栏行会键（prguse 134）或 U 键打开；没入会时提示去行会管理员那里建会。屏幕放不下就整体缩小。
 * - 主页：公告、敌对行会（还剩多久）、联盟行会；名单：按职位列成员（在线白字、离线灰字，点名字选中）；聊天记录：本会的「!~」聊天。
 * - 掌门人另有：添加成员（邀请，对方同意才进）、删除成员（开除；只剩自己时开除自己 = 解散）、编辑公告、编辑封号（原版职位文本）、
 *   联盟 / 取消联盟（输入行会名，对方掌门人同意才结）、战争（提示去行会管理员那里申请）、取消战争（原版也取消不了，提示）。
 * - 普通成员：「退出行会」（原版 @退出行会，这里画一个键）。
 * 一切以服务端发来的行会（view.guild）为准；输入名字用聊天框位置的输入框（预填锁定的玩家、选中的成员）。
 */
final class GuildWindow(ui: ClassicUi) extends ToggleWindow:
  import GuildWindow.*
  import ui.g

  private var page   = GuildPage.Home
  /** 第一行显示第几行（原版 GuildTopLine） */
  private var top    = 0
  /** 名单里点选的人（删除成员预填） */
  private var picked = Option.empty[String]
  /** 行会聊天记录（原版 GuildChats） */
  private var chats  = Vector.empty[String]

  override def show(): Unit =
    page = GuildPage.Home
    top = 0
    picked = None
    super.show()

  /** 收到一句行会聊天 */
  def heard(from: String, text: String): Unit = chats = (chats :+ s"$from：$text").takeRight(ChatKeep)

  def draw(m: Me): Unit = m.view.guild match
    case None => close()
    case Some(gv) =>
      val (w, h) = g.size(Gfx.Main, Face).map((a, b) => (a.toDouble, b.toDouble)).getOrElse((W, H))
      // 手机上按触屏倍数放大（同好友、图鉴窗口），屏幕放不下就缩到放得下
      val s      = math.min(ui.ctlScale, math.min((ui.W - 8) / w, (ui.H - 8) / h))
      val o      = Pt(math.round((ui.W - w * s) / 2).toDouble, math.max(0.0, math.round((ui.H - h * s) / 2).toDouble))
      def toUi(r: Rect) = Rect(o.x + r.x * s, o.y + r.y * s, r.w * s, r.h * s)
      ui.area(toUi(Rect(0, 0, w, h)))
      picked = picked.filter(gv.has)
      val rows  = lines(gv)
      top = math.max(0, math.min(top, rows.size - VisibleRows))
      val shown = rows.slice(top, top + VisibleRows)
      val keys  = buttons(m, gv)
      g.scaled(o.x, o.y, s) {
        g.img(Gfx.Main, Face, 0, 0)
        g.text(gv.name, 320, 13, "#fff")
        shown.zipWithIndex.foreach { (row, i) =>
          row.foreach(c => g.text(c.text, TextX + c.col * ColW, TextY + i * RowH, c.color, c.bold))
        }
        keys.foreach { k =>
          val down = ui.isPressed(toUi(k.r))
          k.look match
            case KeyLook.Image(img, always) =>
              if always then g.img(Gfx.Main, if down then img + 1 else img, k.r.x, k.r.y)
              else if down then g.img(Gfx.Main, img, k.r.x, k.r.y)
            case KeyLook.Text(label) =>
              g.frame(k.r, if down then "#7a5a2a" else "#3a2a16", "#c9a060")
              g.text(label, k.r.x + (k.r.w - g.width(label)) / 2, k.r.y + 2, "#ffe08a", bold = true)
        }
      }
      shown.zipWithIndex.foreach { (row, i) =>
        row.foreach(c => c.onClick.foreach(f => ui.hit(toUi(Rect(TextX + c.col * ColW - 2, TextY + i * RowH - 1, ColW - 4, RowH)))(f())))
      }
      keys.foreach(k => ui.button(Button(toUi(k.r), k.act)))

  // ---------------- 文字行 ----------------

  /** 一格字：第几列（原版 FmStr 18 字一格）、颜色；点了做什么（名单上的人） */
  private final case class Cell(text: String, col: Int = 0, color: String = Silver, bold: Boolean = false, onClick: Option[() => Unit] = None)

  private def lines(gv: GuildView): Vector[List[Cell]] = page match
    case GuildPage.Home    => home(gv)
    case GuildPage.Members => members(gv)
    case GuildPage.Chat    => chats.flatMap(wrap).map(t => List(Cell(t, color = ChatColor)))

  private def wrap(text: String): Vector[String] = ChatLog.wrap(text, TextW, g.width)

  private def head(text: String): List[Cell] = List(Cell(text, color = "#fff", bold = true))
  private val blank: List[Cell]              = Nil

  /** 原版 ClientGetOpenGuildDlg：公告、敌对行会、联盟行会 */
  private def home(gv: GuildView): Vector[List[Cell]] =
    val now    = ui.client.serverNow.value
    val notice = if gv.notice.isEmpty then Vector(List(Cell("（还没有公告）", color = Dim))) else gv.notice.toVector.flatMap(l => if l.isEmpty then Vector(blank) else wrap(l).map(t => List(Cell(t))))
    val wars   = gv.wars.map { w =>
      val left = math.max(0L, (w.endsAt.value - now + 59_999) / 60_000)
      List(Cell(s"${w.foe}（还剩 $left 分钟）", color = WarColor))
    }
    val allies = gv.allies.grouped(Cols).toVector.map(_.zipWithIndex.map((n, i) => Cell(n, i, AllyColor)))
    def orNone(xs: Seq[List[Cell]]) = if xs.isEmpty then Vector(List(Cell("（没有）", color = Dim))) else xs.toVector
    val me = s"我在本会是「${gv.title}」（职位 ${gv.rank}），本会 ${gv.members.size} 人、在线 ${gv.members.count(_.online)} 人。聊天打「!~」开头是行会聊天。"
    (head("行会公告") +: notice) ++ Vector(blank, head("敌对行会（行会战）")) ++ orNone(wars) ++
      Vector(blank, head("联盟行会")) ++ orNone(allies) ++ (blank +: wrap(me).map(t => List(Cell(t, color = Dim))))

  /** 原版 ClientGetSendGuildMemberList：按职位列成员（掌门人看得到职位号） */
  private def members(gv: GuildView): Vector[List[Cell]] =
    gv.ranks.toVector.flatMap { r =>
      val title = if gv.chief then s"(${r.rank})<${r.title}>" else s"<${r.title}>"
      val names = r.members.grouped(Cols).toVector.map(_.zipWithIndex.map { (mv, i) =>
        val color = if picked.contains(mv.name) then "#ffe08a" else if mv.online then "#fff" else Dim
        Cell(mv.name, i, color, onClick = Some(() => picked = if picked.contains(mv.name) then None else Some(mv.name)))
      })
      Vector(blank, head(title)) ++ names
    }.drop(1)

  // ---------------- 按钮 ----------------

  private enum KeyLook:
    /** 原版按钮图：always 平时也画（按下画下一张）；否则只在按下时画（底图上已有） */
    case Image(img: Int, always: Boolean)
    case Text(label: String)

  private final case class Key(r: Rect, look: KeyLook, act: () => Unit)

  private def buttons(m: Me, gv: GuildView): List[Key] =
    def btn(x: Double, y: Double, img: Int)(act: => Unit) = Key(Rect(x, y, BtnW, BtnH), KeyLook.Image(img, always = true), () => act)
    val common = List(
      Key(Rect(584, 6, 16, 23), KeyLook.Image(64, always = false), () => close()),
      Key(Rect(595, 239, 24, 23), KeyLook.Image(373, always = false), () => top = math.max(0, top - ScrollStep)),
      Key(Rect(595, 291, 24, 23), KeyLook.Image(372, always = false), () => top += ScrollStep),
      btn(13, 411, 198)(go(GuildPage.Home)),
      btn(13, 429, 200)(go(GuildPage.Members)),
      btn(94, 429, 190)(go(GuildPage.Chat))
    )
    val chief = List(
      btn(243, 411, 182)(invite(m)),
      btn(243, 429, 192)(expel(m, gv)),
      btn(325, 411, 196)(ui.guildEdit.open(GuildEdit.Notice, gv.notice.mkString("\n"))),
      btn(325, 429, 194)(ui.guildEdit.open(GuildEdit.Ranks, GuildRules.formatRanks(ranksOf(gv)))),
      btn(407, 411, 184)(ui.ask("联盟：输入对方的行会名（对方掌门人同意才结盟）", "")(n => ui.social(SocialCmd.GuildAlly(n)))),
      btn(407, 429, 186)(ui.ask("取消联盟：输入对方的行会名", gv.allies match { case List(one) => one; case _ => "" })(n => ui.social(SocialCmd.GuildBreakAlly(n)))),
      btn(529, 411, 202)(ui.message(s"行会战要掌门人去盟重的行会管理员那里申请：${GuildRules.warGold} 金币，打 ${GuildRules.warMs / 60_000} 分钟", Tone.System)),
      btn(529, 429, 188)(ui.message("行会战打满时间自动结束，不能提前取消", Tone.System))
    )
    val member = List(Key(Rect(243, 411, BtnW + 18, BtnH * 2 + 2), KeyLook.Text("退出行会"), () => leave(gv)))
    common ++ (if gv.chief then chief else member)

  private def go(p: GuildPage): Unit =
    page = p
    top = 0

  private def invite(m: Me): Unit =
    ui.ask("添加成员：输入对方的名字（对方在线、同意才加入）", lockedName(m).getOrElse(""))(n => ui.social(SocialCmd.GuildInvite(n)))

  private def expel(m: Me, gv: GuildView): Unit =
    val who = picked.orElse(lockedName(m).filter(gv.has))
    ui.ask("删除成员：输入名字（掌门人删自己 = 解散行会，只剩自己一人时才行）", who.getOrElse(""))(n => ui.social(SocialCmd.GuildExpel(n)))

  private def leave(gv: GuildView): Unit =
    ui.ask(s"退出行会 ${gv.name}：点「确定」退出", gv.name)(_ => ui.social(SocialCmd.GuildLeave))

  /** 锁定的别的玩家的名字 */
  private def lockedName(m: Me): Option[String] =
    ui.client.locked.flatMap(ui.client.actor).map(_.look).collect { case h: Look.Human if h.name != m.name => h.name }

object GuildWindow:
  /** 底图 prguse 180 */
  val Face = 180
  val W    = 628.0
  val H    = 453.0
  /** 文字区（原版 bx = Left + 24、by = Top + 41，行高 14，n*14 > 356 不画） */
  val TextX       = 24.0
  val TextY       = 41.0
  val RowH        = 14.0
  val VisibleRows = 26
  val TextW       = 560.0
  /** 名单、联盟一行几个名字、每格多宽 */
  val Cols  = 4
  val ColW  = 140.0
  val BtnW  = 64.0
  val BtnH  = 16.0
  /** 上下翻一次几行（原版 3） */
  val ScrollStep = 3
  val ChatKeep   = 200
  val Silver     = "#c0c0c0"
  val Dim        = "#8a8a8a"
  val WarColor   = "#ef6b00"
  val AllyColor  = "#6a9cff"
  val ChatColor  = "#9cff8a"

  /** 掌门人编辑封号时的职位文本（原版 GuildMembers） */
  def ranksOf(gv: GuildView): List[GuildRank] = gv.ranks.map(r => GuildRank(r.rank, r.title, r.members.map(_.name).toVector))

/** 编辑窗口在改什么（原版 DGuildEditNotice 两种用法）。 */
enum GuildEdit(val hint: String):
  case Notice extends GuildEdit("[改行会公告：一行一条]")
  case Ranks  extends GuildEdit("[#职位号 <头衔>，下面一行一个人；1 是掌门人]")

/**
 * 行会公告、职位的编辑窗口（#1603，原版 DGuildEditNotice：prguse 204，「确定」prguse 361）：文字区盖一个网页多行输入框（TextPad），
 * 点「确定」发给服务端（公告 GuildNotice、职位 GuildRanks），× 或 Esc 不改。
 */
final class GuildEditWindow(ui: ClassicUi) extends Window:
  import ui.g

  private var mode = Option.empty[GuildEdit]
  private val pad  = TextPad(() => close())

  def isOpen: Boolean = mode.isDefined

  def open(m: GuildEdit, text: String): Unit =
    mode = Some(m)
    pad.open(text)

  def close(): Unit =
    mode = None
    pad.close()

  def draw(me: Me): Unit = mode.foreach { m =>
    val (w, h) = g.size(Gfx.Main, GuildEditWindow.Face).map((a, b) => (a.toDouble, b.toDouble)).getOrElse((608.0, 327.0))
    val s      = math.min(ui.ctlScale, math.min((ui.W - 8) / w, (ui.H - 8) / h))
    val o      = Pt(math.round((ui.W - w * s) / 2).toDouble, math.max(0.0, math.round((ui.H - h * s) / 2).toDouble))
    def toUi(r: Rect) = Rect(o.x + r.x * s, o.y + r.y * s, r.w * s, r.h * s)
    val ok    = Rect(514, 287, 80, 34)
    val shut  = Rect(584, 6, 16, 23)
    ui.area(toUi(Rect(0, 0, w, h)))
    g.scaled(o.x, o.y, s) {
      g.img(Gfx.Main, GuildEditWindow.Face, 0, 0)
      g.text(m.hint, 18, 291, "#c0c0c0")
      if ui.isPressed(toUi(ok)) then g.img(Gfx.Main, 361, ok.x, ok.y)
      if ui.isPressed(toUi(shut)) then g.img(Gfx.Main, 64, shut.x, shut.y)
    }
    val memo = toUi(Rect(16, 36, 571, 246))
    val css  = ui.env.uiScale()
    pad.place(memo.x * css, memo.y * css, memo.w * css, memo.h * css)
    ui.button(Button(toUi(ok), () => submit(m)))
    ui.button(Button(toUi(shut), () => close()))
  }

  private def submit(m: GuildEdit): Unit =
    val text = pad.text
    m match
      case GuildEdit.Notice => ui.social(SocialCmd.GuildNotice(text.split("\r\n|\r|\n").toList))
      case GuildEdit.Ranks  => ui.social(SocialCmd.GuildRanks(text))
    close()

object GuildEditWindow:
  val Face = 204
