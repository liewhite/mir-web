package mir.client.ui

import mir.client.assets.AssetCache
import mir.model.{PickupFloor, SpecialFloor}
import mir.protocol.GameCmd

/**
 * 便利设置（原版靠外挂的功能内置成开关，画在原版对话框底图 204 上）：玩法类发 UpdateSettings 存角色上，
 * 画面声音类存本机（SettingRow）。分「通用」「挂机」「画面」和战士、法师、道士自动技能几页（SettingTab）。底部列出键位（UiAction.help）。
 */
final class SettingsWindow(ui: ClassicUi) extends ToggleWindow:
  import ui.g

  /** 档位滑条上相邻两挡隔多宽（#1485 起多了「不捡」一挡，收窄一点放得下行尾说明） */
  private val TierGap = 48.0
  /** 小极品拖动条相邻两挡隔多宽（#1662：挡上是 1–10 的数字，比档位名窄） */
  private val SpecialGap = 30.0

  /** 当前分页（通用 / 战士 / 法师 / 道士） */
  private var tab: SettingTab = SettingTab.General

  def draw(m: Me): Unit =
    val (sw, sh) = g.size(Gfx.Main, 204).getOrElse((608, 327))
    val o        = ui.dialogOrigin(sw, sh)
    ui.area(Rect(o.x, o.y, sw, sh))
    g.img(Gfx.Main, 204, o.x, o.y)
    g.rect(o.x + 50, o.y + 6, 70, 20, "#2a2a2a")
    g.text("便利设置", o.x + 56, o.y + 10, "#ffe08a", bold = true)
    // 分页标签，排在标题右边
    // 职业页只显示自己职业的（#1838）
    val pages = SettingRow.tabs.map(_._1).filter(_.visibleTo(m.job))
    if !pages.contains(tab) then tab = SettingTab.General
    pages.zipWithIndex.foreach { (t, i) =>
      val r = Rect(o.x + 140 + i * 62, o.y + 6, 56, 20)
      g.rect(r.x, r.y, r.w, r.h, if t == tab then "#6a4a1a" else "#2a2a2a")
      g.text(t.label, r.x + 14, r.y + 4, if t == tab then "#ffe08a" else "#c0c0c0", bold = t == tab)
      ui.hit(r) { tab = t }
    }
    val rows = SettingRow.tabs.collectFirst { case (t, rows) if t == tab => rows }.getOrElse(Nil).filter(_.shown(m.view.settings, ui.touch))
    // 挂机页底部多一行本职业的挂机招式（#1839、#1851），画在其他页键位说明第一行的位置（框内黑底上）
    val order = Option.when(tab == SettingTab.AutoPlay)(SettingRow.autoPlayOrder(m.job)).flatten
    // 行高最多 19；挂机页行多（#1628 加了小极品，14 行）时压小一点，最后一行不压底下的说明和关闭按钮
    val rowH = math.min(19.0, (sh - 40 - 34 - order.fold(0)(_ => 24)) / rows.size.max(1))
    val mid  = (rowH - 14) / 2
    rows.zipWithIndex.foreach { (row, i) =>
      val ly = o.y + 40 + i * rowH
      /** 画一个勾选框加文字，点整段切换；返回占了多宽。 */
      def checkAt(x: Double, label: String, on: Boolean, width: Double)(flip: => Unit): Double =
        val box = Rect(x, ly + mid, 14, 14)
        g.rect(box.x, box.y, box.w, box.h, "#000")
        g.rect(box.x + 1, box.y + 1, box.w - 2, box.h - 2, "#4a3a20")
        if on then g.text("✓", box.x + 2, box.y + 1, "#ff0", bold = true)
        g.text(label, x + 22, ly + mid + 1)
        val w = width.max(22 + g.width(label) + 10)
        ui.hit(Rect(box.x, ly, w, rowH - 1))(flip)
        w
      def check(on: Boolean)(flip: => Unit): Unit =
        checkAt(o.x + 30, row.label, on, math.min(400, sw - 40))(flip): Unit
      /*
       * 档位式滑条（#1301 档位，#1485 起每个职业一行；#1662 小极品点数同样子）：一条轨道上几个挡，点哪挡滑块就到哪；
       * 选中的挡往右亮起来（该挡及以上），最后一挡「不捡」不算，只在选中它时亮。返回最后一挡文字之后的 x，好接行尾说明。
       */
      def slider[A](label: String, highlight: Boolean, stops: List[A], current: A, gap: Double, off: A, name: A => String)(pick: A => Unit): Double =
        val x0 = o.x + 52
        val tx = x0 + g.width(label) + 12
        val cy = ly + rowH / 2
        val at = stops.indexOf(current).max(0)
        def sx(i: Int): Double = tx + i * gap
        g.text(label, x0, ly + mid + 1, if highlight then "#ffe08a" else "#fff", bold = highlight)
        def lit(i: Int): Boolean = i == at || i > at && stops(i) != off
        // 轨道画在相邻两挡的文字之间（不压字）
        (0 until stops.size - 1).foreach { i =>
          val x1 = sx(i) + 9 + g.width(name(stops(i))) + 3
          g.rect(x1, cy - 1, sx(i + 1) - 7 - x1, 3, if i >= at && lit(i + 1) then "#ffb040" else "#5a4a30")
        }
        stops.zipWithIndex.foreach { (stop, i) =>
          val on = lit(i)
          g.circle(sx(i), cy, if i == at then 6 else 3, if i == at then "#ffe08a" else if on then "#ffb040" else "#5a4a30", Some("#000"))
          g.text(name(stop), sx(i) + 9, ly + mid + 1, if on then "#ffe08a" else "#909090", bold = i == at)
          ui.hit(Rect(sx(i) - 8, ly, gap, rowH - 1))(pick(stop))
        }
        sx(stops.size - 1) + 9 + g.width(name(stops.last)) + 10
      row match
        case SettingRow.GameToggle(_, get, set, _) =>
          val s = m.view.settings
          check(get(s))(ui.send(GameCmd.UpdateSettings(set(s, !get(s)))))
        case SettingRow.GameChecks(_, boxes) =>
          // 总开关下面的分类，缩进一格、一行排开
          val s  = m.view.settings
          val x0 = o.x + 52
          g.text(row.label, x0, ly + mid + 1)
          boxes.foldLeft(x0 + g.width(row.label) + 4) { (x, b) =>
            x + checkAt(x, b.label, b.get(s), 0)(ui.send(GameCmd.UpdateSettings(b.set(s, !b.get(s)))))
          }: Unit
        case SettingRow.GameTier(_, job) =>
          val s    = m.view.settings
          val end = slider(row.label, job == m.job, PickupFloor.values.toList, s.pickupTiers(job), TierGap, PickupFloor.Off, _.label)(
            floor => ui.send(GameCmd.UpdateSettings(s.copy(pickupTiers = s.pickupTiers.updated(job, floor)))))
          // 行尾说明：本职业那行注明通用装备也按它
          SettingRow.tierNote(job, m.job).foreach(g.text(_, end, ly + mid + 1, "#c0c0c0"))
        case SettingRow.GameSpecial(_) =>
          val s = m.view.settings
          slider(row.label, highlight = false, SettingRow.specialStops, s.smallSpecialAt, SpecialGap, SpecialFloor.Off, SettingRow.specialLabel)(
            f => ui.send(GameCmd.UpdateSettings(s.copy(smallSpecialAt = f)))): Unit
        case SettingRow.LocalToggle(_, get, set, _) =>
          val o2 = ui.options
          check(get(o2))(ui.env.saveOptions(set(o2, !get(o2))))
        case SettingRow.GamePercent(_, get, set) =>
          val s  = m.view.settings
          val v  = get(s)
          val vx = o.x + 360
          g.text(row.label, o.x + 52, ly + mid + 1)
          g.text("◀", vx, ly + mid + 1, "#ff0", bold = true)
          g.text(if v == 0 then "关" else s"$v%", vx + 22, ly + mid + 1, if v == 0 then "#909090" else "#fff", bold = true)
          g.text("▶", vx + 62, ly + mid + 1, "#ff0", bold = true)
          ui.hit(Rect(vx - 4, ly, 20, rowH - 1))(ui.send(GameCmd.UpdateSettings(set(s, SettingRow.stepPercent(v, up = false)))))
          ui.hit(Rect(vx + 58, ly, 20, rowH - 1))(ui.send(GameCmd.UpdateSettings(set(s, SettingRow.stepPercent(v, up = true)))))
    }
    // 键位说明：挂机页行多（#1485 捡装备分成三行），那页不显示
    if tab != SettingTab.AutoPlay then
      UiAction.help(ui.controls).zipWithIndex.foreach((line, i) => g.text(line, o.x + 30, o.y + sh - 56 + 16 * i, "#c0c0c0"))
    // 本机素材库（#1424）：去过的地图存在本机，再进不用重下
    val stored = AssetCache.Usage.current.fold("")(mb => s"，现占约 ${if mb >= 1024 then f"${mb / 1024.0}%.1fGB" else s"${mb}MB"}")
    // 挂机页换成挂机的前提（#1483：挂机在页面里算，用户 11-30 定不支持脱机挂机）
    val foot = if tab == SettingTab.AutoPlay then SettingRow.AutoPlayNote else s"去过的地图存在本机$stored，再进不用重下（全部地图约 4GB）"
    g.text(foot, o.x + 30, o.y + sh - 24, "#909090")
    order.foreach(g.text(_, o.x + 30, o.y + sh - 56, "#c0c0c0"))
    ui.button(Button(Rect(o.x + 514, o.y + 287, 80, 34), () => close(), img = Some(361)))
    ui.button(Button(Rect(o.x + 584, o.y + 6, 16, 23), () => close(), img = Some(64)))
