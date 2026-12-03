package mir.client.ui

import mir.client.input.Pt
import mir.model.Banner
import mir.protocol.{GroupView, Look, SiegeCmd, SocialCmd}

/**
 * 组队窗口（#1220，照原版 FState.pas DGroupDlg：prguse 120 底图，「允许组队」勾选框、成员名单、新建/添加/删除三个键）。
 * 底栏组队键或 P 键打开。原版三个键都弹框输入名字；这里输入框里先填好锁定的玩家（新建、添加）或点选的成员（删除），
 * 手机上不用打字。名单第一个是队长，其余两列排在下面（原版坐标）。一切以服务端发来的组队状态（view.group）为准。
 */
final class GroupWindow(ui: ClassicUi) extends ToggleWindow:
  import GroupWindow.*
  import ui.g

  /** 点选的成员（删除用） */
  private var picked = Option.empty[String]

  override def show(): Unit =
    picked = None
    super.show()

  def draw(m: Me): Unit =
    val group     = m.view.group
    val (sw, sh)  = g.size(Gfx.Main, 120).getOrElse((276, 242))
    val o         = ui.dialogOrigin(sw, sh)
    picked = picked.filter(group.has)
    ui.area(Rect(o.x, o.y, sw, sh))
    g.img(Gfx.Main, 120, o.x, o.y)
    ui.button(Button(Rect(o.x + 260, o.y, 16, 23), () => close(), img = Some(64)))
    // 允许组队：开着画勾（122），按下时画 121
    val allow = Rect(o.x + 20, o.y + 18, 20, 19)
    ui.hit(allow)(ui.social(SocialCmd.AllowGroup(!group.allowGroup)))
    if ui.isPressed(allow) then g.img(Gfx.Main, 121, allow.x, allow.y)
    else if group.allowGroup then g.img(Gfx.Main, 122, allow.x, allow.y)
    drawMembers(o, group)
    if ui.options.showMates && group.members.size > 1 then drawPlaces(m, Rect(o.x, o.y, sw, sh))
    ui.button(Button(Rect(o.x + 22, o.y + 203, 72, 19), () => create(m, group), img = Some(123)))
    ui.button(Button(Rect(o.x + 97, o.y + 203, 72, 19), () => add(m, group), img = Some(124)))
    ui.button(Button(Rect(o.x + 172, o.y + 203, 72, 19), () => remove(m, group), img = Some(125)))
    if group.isLeader(m.name) && m.view.siege.isEmpty then drawSiegeKeys(Rect(o.x, o.y + sh + 4, sw, 24))

  /**
   * 攻沙巴克报名（#1441，原版没有）：队长才有，窗口下面一排两个键选攻方或守方，点了全队马上传进战场开打（人机是另一边）。
   * 参战期间不显示。
   */
  private def drawSiegeKeys(row: Rect): Unit =
    val gap = 4.0
    val w   = (row.w - gap) / 2
    List(Banner.Attack, Banner.Defend).zipWithIndex.foreach { (side, i) =>
      val r     = Rect(row.x + i * (w + gap), row.y, w, row.h)
      val label = s"攻沙巴克·当${side.label}"
      ui.area(r)
      g.frame(r, if ui.isPressed(r) then "rgba(90,70,30,.9)" else "rgba(10,7,3,.8)", "#c9a060")
      g.text(label, r.x + (r.w - g.width(label)) / 2, r.y + 6, "#ffe08a", bold = true)
      ui.button(Button(r, () => ui.siege(SiegeCmd.EnlistSiege(side))))
    }

  private def drawMembers(o: Pt, group: GroupView): Unit =
    if group.members.isEmpty then
      Hints.zipWithIndex.foreach((t, i) => g.text(t, o.x + 28, o.y + 98 + 16 * i, "#8a8a8a"))
    else
      group.members.zipWithIndex.foreach { (name, i) =>
        val (x, y) = memberAt(i)
        val r      = Rect(o.x + x - 2, o.y + y - 1, 98, 15)
        if picked.contains(name) then g.rect(r.x, r.y, r.w, r.h, "rgba(216,162,74,.35)")
        g.text(if i == 0 then s"$name（队长）" else name, o.x + x, o.y + y, "#c0c0c0")
        ui.hit(r) { picked = if picked.contains(name) then None else Some(name) }
      }

  /**
   * 队友在哪（#1621，原版没有）：窗口右边（放不下就左边）一块，按名单顺序列出别的队员在哪张图哪一格（服务端约每秒报一次）。
   * 原版窗口底图里名字排两列、写不下坐标，所以另放一块。
   */
  private def drawPlaces(m: Me, win: Rect): Unit =
    val rows = m.view.group.members.filterNot(_ == m.name).map { n =>
      n -> m.view.mates.find(_.name == n).fold("（位置还没报来）")(Mates.where(_, ui.catalog))
    }
    val nameW  = rows.map((n, _) => g.width(n)).maxOption.getOrElse(0.0)
    val placeW = rows.map((_, p) => g.width(p)).maxOption.getOrElse(0.0)
    val w      = PlacePad * 2 + nameW + PlaceGap + placeW
    val h      = PlacePad * 2 + PlaceRowH * (rows.size + 1)
    val right  = win.x + win.w + PlaceGap
    val x      = if right + w <= ui.W - ui.safe.right then right else math.max(ui.safe.left, win.x - PlaceGap - w)
    val box    = Rect(x, win.y, w, h)
    ui.area(box)
    g.frame(box, "rgba(10,7,3,.85)", "#c9a060")
    g.text("队友在哪", box.x + PlacePad, box.y + PlacePad, "#ffe08a", bold = true)
    rows.zipWithIndex.foreach { case ((n, p), i) =>
      val y = box.y + PlacePad + PlaceRowH * (i + 1)
      g.text(n, box.x + PlacePad, y, Mates.Color)
      g.text(p, box.x + PlacePad + nameW + PlaceGap, y, "#c0c0c0")
    }

  private def create(m: Me, group: GroupView): Unit =
    if group.members.isEmpty then ask("新建小组：输入对方的名字", lockedName(m))(n => ui.social(SocialCmd.CreateGroup(n)))
    else ui.message("你已经在小组里了。", mir.protocol.Tone.Bad)

  private def add(m: Me, group: GroupView): Unit =
    if group.members.nonEmpty then ask("添加队员：输入对方的名字", lockedName(m).filterNot(group.has))(n => ui.social(SocialCmd.AddMember(n)))
    else ui.message("还没有小组：先点「新建」。", mir.protocol.Tone.Bad)

  private def remove(m: Me, group: GroupView): Unit =
    if group.members.nonEmpty then
      val who = picked.orElse(lockedName(m).filter(group.has))
      ask("删除队员：输入名字（队长删自己 = 解散小组）", who)(n => ui.social(SocialCmd.RemoveMember(n)))

  private def ask(hint: String, prefill: Option[String])(send: String => Unit): Unit =
    ui.ask(hint, prefill.getOrElse(""))(send)

  /** 锁定的别的玩家的名字 */
  private def lockedName(m: Me): Option[String] =
    ui.client.locked.flatMap(ui.client.actor).map(_.look).collect { case h: Look.Human if h.name != m.name => h.name }

object GroupWindow:
  /** 队友位置那一块：内边距、行高、名字和位置之间（也是和窗口之间）的空隙 */
  private val PlacePad  = 8.0
  private val PlaceRowH = 16.0
  private val PlaceGap  = 10.0

  /** 第 i 个成员名字的位置（相对窗口）：队长一行，其余两列 */
  def memberAt(i: Int): (Double, Double) =
    if i == 0 then (28.0, 80.0) else (28.0 + ((i - 1) % 2) * 100, 96.0 + ((i - 1) / 2) * 16)

  /** 还没组队时名单区的说明（原版没有）；分经验的范围现读 social.tsv */
  def Hints: List[String] = List(
    "勾上「允许组队」才能被拉进组。",
    "锁定玩家后点信息卡上的「组队」，",
    "或点「新建」输入对方名字。",
    "聊天打「!!」开头是队伍聊天。",
    s"同图 ${mir.tuning.Tuning.current.social(mir.tuning.SocialParams.groupShareRange)} 格内的队友分经验有加成。"
  )
