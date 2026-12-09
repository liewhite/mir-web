package mir.client.ui

import mir.client.input.{ControlMode, Joystick, Pt}
import mir.client.render.Renderer
import mir.core.*
import mir.model.{Affliction, AttackMode, BodyTint, ItemInstance, ItemPlace, Job, LearnedSkill, PetMode}
import mir.protocol.{GameCmd, GroupView, Look, SocialCmd}
import mir.data.{SkillDef, Span}
import mir.rules.{Rates, SpellRules}
import mir.rules.SkillCost
import mir.tuning.{LinkParams, Tuning}

/**
 * 常驻的 HUD：原版 800×251 底栏（照 FState.pas DBottom），
 * 叠在底栏上方的操作件（摇杆、攻击键、F1–F8 技能环；原版鼠标操作 #1353 不画摇杆和攻击键，F1–F8 改成贴右边的两列只看冷却 #1866、设置里可关 #1830）、
 * 锁定对象信息卡，左上角两行键（传送、图鉴……），小地图下面一排键（排行榜、数值表，MiniMap 摆位置时叫 drawLinkKeys）。
 */
final class Board(ui: ClassicUi):
  import Board.*
  import ui.g

  private def boardX: Double = math.round((ui.W - Width) / 2).toDouble
  private def boardY: Double = ui.H - Height

  /** 快捷栏 6 格 */
  def beltRects: Vector[Rect] = Vector.tabulate(6)(i => Rect(boardX + 285 + 43 * i, boardY + 59, 32, 29))

  /** 鼠标下快捷栏里的物品（悬停说明） */
  def itemAt(m: Me, p: Pt): Option[ItemInstance] =
    beltRects.indices.collectFirst { case i if beltRects(i).contains(p.x, p.y) => m.view.belt.lift(i).flatten }.flatten

  /** 底栏左下角当摇杆用的一块：血/魔球连同上方透明装饰，宽到聊天框左边（这块原版没有可点的东西） */
  def orbStickRect: Rect = Rect(boardX, boardY, OrbStickWidth, Height)

  /** 聊天框（底栏中间黑底那块的上部，9 行） */
  def chatRect: Rect = Rect(boardX + 208, ui.H - 130, ChatWidth, ChatLines * ChatRowH)

  /** 这一帧聊天栏登记的点击区（整块、私聊行、「新消息」键）：按在它们上下拖、滚轮就是翻看聊天栏（#1364） */
  private var chatHits = Set.empty[Rect]

  def onChat(b: Button): Boolean = chatHits.contains(b.rect)

  /** 叠在底栏上方的操作件的上沿（底栏上沿 40 像素是透明的装饰，往上再让 16 像素） */
  private def controlsTop: Double = ui.H - Height - 16

  /** 右边攻击键的中心 = 技能环的环心 */
  private def ringCenter: Pt =
    val s = ui.ctlScale
    Pt(ui.W - ui.safe.right - AttackR * s - 30, controlsTop - AttackR * s)

  /**
   * 这一帧 F1–F8 技能键怎么摆：触屏操作总画技能环（能点）；原版鼠标操作看设置（用户 12-09 #1830：默认画、可关），
   * 画成贴屏幕右边的两列，只看冷却、不能点（用户 12-09 #1866）。
   */
  private def skillLayout: Option[SkillLayout] = ui.controls match
    case ControlMode.Touch   => Some(SkillLayout.Ring)
    case ControlMode.Classic => Option.when(ui.options.classicSkillRing)(SkillLayout.Columns)

  /** 这一帧技能环上各键占的地方（右上角小地图躲开它们，#1832）；原版操作的两列不能点，不用躲 */
  def ringRects: List[Rect] = skillLayout match
    case Some(SkillLayout.Ring) => layoutRing(ringCenter).map(_.rect)
    case _                      => Nil

  def draw(m: Me): Unit =
    drawBottom(m)
    val s      = ui.ctlScale
    val attack = ringCenter
    drawTarget(m, ui.safe.top + 6)
    skillKeys = Nil
    ui.controls match
      case ControlMode.Touch =>
        drawStick(Pt(ui.safe.left + Joystick.Radius * s + 30, controlsTop - Joystick.Radius * s))
        drawAttack(attack)
      // 原版鼠标操作：不画摇杆、攻击键，环心空着
      case ControlMode.Classic => ()
    skillLayout.foreach {
      case SkillLayout.Ring    => drawRing(m, layoutRing(attack))
      // 两列不登记点击，按住它下面的地面走路时也不显示按下（#1873）
      case SkillLayout.Columns => layoutColumns.foreach(drawSkillFace(m, _, pressed = false))
    }
    val keys = topKeys(m)
    drawTopKeys(keys)
    drawHirelings(m, topKeysHeight(keys))

  // ---------------- 底栏 ----------------

  private def drawBottom(m: Me): Unit =
    val bx = boardX
    val by = boardY
    val st = m.stats
    val s  = st.stats
    ui.area(Rect(bx, by + 40, Width, Height - 40))
    ui.area(Rect(bx, by, 190, 40))
    ui.area(Rect(bx + 610, by, 190, 40))
    // 左下角血/魔球一块（到聊天框左边）按下就是摇杆：满地物品和怪时左半屏一按就命中它们、摇杆起不来（用户 #1278）；原版鼠标操作没有摇杆
    if ui.controls == ControlMode.Touch then ui.hits.stick(orbStickRect)
    // 下半部分不透明（原版 Draw(..., FALSE)），上半部分透明叠在地图上
    g.rect(bx + 208, by + 120, 387, 124, "#000")
    g.img(Gfx.Main, 1, bx, by)
    g.img(Gfx.Main, 12, bx + 748, by + 79) // 白天（不做昼夜，用户 11-23）
    val hp = st.hp.value
    if m.job == Job.Warrior && st.level < 28 then
      // 战士 28 级前只有血柱
      g.size(Gfx.Main, 5).foreach { (fw, fh) =>
        g.imgPart(Gfx.Main, 5, bx + 38, by + 90, 0, 0, fw - 2, fh)
        val top = math.round(fh.toDouble / s.maxHp * (s.maxHp - hp)).toDouble
        g.imgPart(Gfx.Main, 6, bx + 38, by + 90 + top, 0, top, fw - 2, fh - top)
      }
    else drawOrb(m, bx + 40, by + 91)
    // 血蓝数值（原版没有，为了看得清楚）
    val hpText = s"$hp/${s.maxHp}"
    val mpText = s"${st.mp.value}/${s.maxMp}"
    g.text(hpText, bx + 86 - g.width(hpText) / 2, by + 186, "#fff", bold = true)
    g.text(mpText, bx + 86 - g.width(mpText) / 2, by + 200, "#9fc6ff", bold = true)
    // 地图名和自己的坐标（原版 DrawScrn.pas：左下角 8, SCREENHEIGHT-20）
    val title = m.view.map.flatMap(ui.catalog.map).fold("")(_.title)
    val here  = m.actor.cell
    g.text(s"$title ${here.x}:${here.y}".trim, bx + 8, ui.H - 20, "#fff", bold = true)
    g.text(st.level.toString, bx + 660, ui.H - 104, "#fff", bold = true)
    g.size(Gfx.Main, 7).foreach { (bw, bh) =>
      val er = st.exp.value.toDouble / math.max(1L, st.expToNext.value)
      g.imgPart(Gfx.Main, 7, bx + 666, ui.H - 73, 0, 0, math.round(bw * math.min(1, er)).toDouble, bh)
      // 原版这里还有一条负重条；不限重量后不画
    }
    drawChat()
    // 功能按钮：状态、包裹、技能、设置
    ui.button(Button(Rect(bx + 643, by + 61, 24, 24), () => ui.run(UiAction.State(StatePage.Equip)), img = Some(8)))
    ui.button(Button(Rect(bx + 682, by + 41, 24, 22), () => ui.run(UiAction.Bag), img = Some(9)))
    ui.button(Button(Rect(bx + 722, by + 21, 24, 23), () => ui.run(UiAction.State(StatePage.Magic)), img = Some(10)))
    settingsButton(Rect(bx + 764, by + 11, 24, 23))
    // 快捷栏（只放药和卷轴，1-6 键或点一下就用）
    beltRects.zipWithIndex.foreach { (r, i) =>
      val place = ItemPlace.Belt(i)
      val it    = m.view.belt.lift(i).flatten
      it.filterNot(_ => ui.handFrom(place)).foreach { i =>
        ui.catalog.item(i.name).foreach(d => g.item(d.look, i.count, r))
        if ui.deal.offers(i.uid) then g.rect(r.x, r.y, r.w, r.h, DealWindow.Dim)
      }
      g.text((i + 1).toString, r.x + 13, r.y + 19, "#fff", bold = true)
      ui.itemHit(r)(beltClicked(i, r))
    }
    // 底栏小按钮：小地图、交易（#1222）、行会（#1603）、组队、好友、退出
    ui.button(Button(Rect(bx + 219, by + 104, 28, 13), () => ui.run(UiAction.MiniMap), img = Some(130), always = true))
    ui.button(Button(Rect(bx + 249, by + 104, 28, 13), () => ui.run(UiAction.Trade), img = Some(132), always = true))
    ui.button(Button(Rect(bx + 279, by + 104, 28, 13), () => ui.run(UiAction.Guild), img = Some(134), always = true))
    ui.button(Button(Rect(bx + 309, by + 104, 28, 13), () => ui.run(UiAction.Group), img = Some(128), always = true))
    friendsButton(Rect(bx + 339, by + 104, 28, 13))
    ui.button(Button(Rect(bx + 530, by + 104, 28, 13), () => ui.logout(), img = Some(136), always = true))
    ui.button(Button(Rect(bx + 560, by + 104, 28, 13), () => ui.logout(), img = Some(138), always = true))

  /**
   * 设置按钮：原版这个位置是声音开关（底栏图上画着喇叭），用户 11-24 嫌联想不到设置，
   * 在喇叭上盖一块同色圆底、画齿轮；颜色取自原版按钮（平时暗蓝底灰蓝图案，按下亮蓝底白图案）。
   */
  private def settingsButton(r: Rect): Unit =
    ui.button(Button(r, () => ui.run(UiAction.Settings)))
    val down       = ui.isPressed(r)
    val (cx, cy)   = (r.x + 12.5, r.y + 11.5)
    g.circle(cx, cy, 9.5, if down then "#104284" else "#0c2142")
    g.gear(cx, cy, 7.5, if down then "#fffbf0" else "#6070a8")

  /**
   * 好友按钮（#1221）：后来的原版客户端把好友键放在组队键右边第二格（DBotFriend），1.76 素材里没有这张图；
   * 放在组队键紧右边，照旁边小按钮的颜色画一个写「友」的键。
   */
  private def friendsButton(r: Rect): Unit =
    ui.button(Button(r, () => ui.run(UiAction.Friends)))
    val down = ui.isPressed(r)
    g.frame(r, if down then "#104284" else "#0c2142", "#3a4a78")
    g.text("友", r.x + (r.w - g.width("友")) / 2, r.y + 0.5, if down then "#fffbf0" else "#8090c0")

  /**
   * 聊天、系统消息；点聊天框说话，点私聊那行就私聊回对方（原版点聊天行填「/名字 」）。
   * 往回翻着时（#1364）右下角一个「↓ 最新」键，有没看的新消息写条数，点一下回到最底下。
   */
  private def drawChat(): Unit =
    val cr  = chatRect
    val log = ui.chatLog
    val rowHits = log.visible.zipWithIndex.flatMap { (l, i) =>
      val y = cr.y + i * ChatRowH
      if l.bg != "transparent" then g.rect(cr.x, y, g.width(l.text), ChatRowH, l.bg)
      g.text(l.text, cr.x, y, l.fg)
      l.replyTo.map(peer => Rect(cr.x, y, cr.w, ChatRowH) -> (() => ui.whisperTo(peer)))
    }
    val latest = Option.when(log.scrolledBack > 0) {
      val label = if log.unseenCount > 0 then s"↓ ${log.unseenCount} 条新消息" else "↓ 最新"
      val w     = g.width(label) + 10
      val r     = Rect(cr.x + cr.w - w, cr.y + cr.h - ChatRowH - 4, w, ChatRowH + 4)
      g.frame(r, if ui.isPressed(r) then "rgba(90,70,30,.95)" else "rgba(10,7,3,.85)", "#c9a060")
      g.text(label, r.x + 5, r.y + 2, if log.unseenCount > 0 then "#ffe08a" else "#ddd")
      r -> (() => log.toBottom())
    }
    val all = (cr -> (() => ui.openChat())) +: (rowHits ++ latest)
    all.foreach((r, act) => ui.hit(r)(act()))
    chatHits = all.map(_._1).toSet

  /**
   * 点快捷栏：拿着东西就放上去；包裹关着时点一下就用；包裹开着时和包裹格子一样
   * （电脑拿起来能放回包裹、双击用；手机弹菜单）。
   */
  private def beltClicked(i: Int, r: Rect): Unit =
    val place = ItemPlace.Belt(i)
    val there = ui.client.view.belt.lift(i).flatten
    if ui.hand.isEmpty && !ui.bag.isOpen then there.foreach(it => ui.send(GameCmd.UseItem(it.uid)))
    else ui.clickPlace(place, there, r)

  /** 原版血蓝球（左半血、右半蓝，按比例从上往下空）。 */
  private def drawOrb(m: Me, x: Double, y: Double): Unit = g.size(Gfx.Main, 4).foreach { (w, h) =>
    val s    = m.stats.stats
    val half = w / 2
    val top  = math.round(h.toDouble / s.maxHp * (s.maxHp - m.stats.hp.value)).toDouble
    g.imgPart(Gfx.Main, 4, x, y + top, 0, top, half - 1, h - top)
    val mtop = math.round(h.toDouble / math.max(1, s.maxMp) * (s.maxMp - m.stats.mp.value)).toDouble
    g.imgPart(Gfx.Main, 4, x + half + 1, y + mtop, half + 1, mtop, w - half - 2, h - mtop)
  }

  /**
   * 左上角的键（TopKeys：传送菜单 #1139、怪物图鉴 #1384、留言板 #1280、更新日志）。
   * 有宝宝时末尾再加一个宝宝模式键（#1386，原版 Ctrl+A，手机没键盘靠它）：写着现在的模式，点一下切换；休息时绿色。
   * 宝宝不在身边（设了休息人走远了）也要切得回来，所以休息时总显示。
   * 攻击模式键（#1438，原版 Ctrl+H，手机没键盘靠它）总在宝宝键前面：写着现在的模式，点一下换下一档；和平时绿色。
   */
  private def topKeys(m: Me): List[TopKey] =
    val mode   = m.view.petMode
    val petKey = Option.when(mode == PetMode.Rest || hasPet(m) || m.view.status.hirelings.nonEmpty)(TopKey(s"宝宝${mode.label}", UiAction.PetMode, mode == PetMode.Rest))
    val attack = m.view.attackMode
    val atkKey = TopKey(s"${attack.short}模式", UiAction.AttackMode, attack == AttackMode.Peace)
    TopKeys.map((label, action) => TopKey(label, action, lit = false)) ++ (atkKey +: petKey.toList)

  /** 左上角的键一样宽（取最宽的字），每行 TopKeysPerRow 个（用户 12-09 #1866：6 个键分两行）；按触屏操作件的倍数放大 */
  private def drawTopKeys(keys: List[TopKey]): Unit =
    val s = ui.ctlScale
    val w = keys.map(k => keyWidth(k.label)).max
    keys.grouped(TopKeysPerRow).zipWithIndex.foreach { (row, j) =>
      row.zipWithIndex.foreach { (k, i) =>
        drawKey(Rect(ui.safe.left + 6 + i * (w + KeyGap) * s, ui.safe.top + 6 + j * (TopKeyH + KeyGap) * s, w * s, TopKeyH * s), k)
      }
    }

  /** 左上角那几行键一共多高（未放大） */
  private def topKeysHeight(keys: List[TopKey]): Double =
    val rows = (keys.size + TopKeysPerRow - 1) / TopKeysPerRow
    rows * TopKeyH + (rows - 1) * KeyGap

  /** 一个 HUD 键（左上角、小地图下面）的宽（未放大）：按字宽，不小于 TopKeyW */
  private def keyWidth(label: String): Double = math.max(TopKeyW, g.width(label) + 16)

  /** 画一个 HUD 键（r 是放大后的位置）并登记点击 */
  private def drawKey(r: Rect, k: TopKey): Unit =
    val s = ui.ctlScale
    val w = r.w / s
    val (bg, border, fg) =
      if ui.isPressed(r) then ("rgba(90,70,30,.9)", "#c9a060", "#ffe08a")
      else if k.lit then ("rgba(20,60,20,.75)", "#7ccf6a", "#b8ff9a")
      else ("rgba(0,0,0,.6)", "#c9a060", "#ffe08a")
    g.scaled(r.x, r.y, s) {
      g.frame(Rect(0, 0, w, TopKeyH), bg, border)
      g.text(k.label, (w - g.width(k.label)) / 2, 8, fg, bold = true)
    }
    ui.area(r)
    ui.button(Button(r, () => ui.run(k.action)))

  /** 小地图下面一排键（用户 12-09 #1866）：排行榜、数值表，网址在 links.tsv，写「无」的不显示 */
  private def linkKeys: List[TopKey] =
    val t = Tuning.current(LinkParams)
    List("排行榜" -> t(LinkParams.rankPageUrl), "数值表" -> t(LinkParams.tablesPageUrl)).collect { case (label, Some(url)) =>
      TopKey(label, UiAction.OpenUrl(url), lit = false)
    }

  /** 小地图下面那排键占的宽、高（放大后；没有键是 0×0），小地图按它和自己一起摆位置 */
  def linkKeysSize: (Double, Double) = linkKeys match
    case Nil  => (0, 0)
    case keys => ((keys.map(k => keyWidth(k.label)).sum + (keys.size - 1) * KeyGap) * ui.ctlScale, TopKeyH * ui.ctlScale)

  /** 画小地图下面那排键：右边对齐 right、上沿 top（放大后的坐标） */
  def drawLinkKeys(right: Double, top: Double): Unit =
    val s = ui.ctlScale
    linkKeys.foldRight(right) { (k, x) =>
      val w = keyWidth(k.label) * s
      drawKey(Rect(x - w, top, w, TopKeyH * s), k)
      x - w - KeyGap * s
    }: Unit

  /**
   * 雇佣兵（#1712）：左上角那几行键下面一个一行，名字、还剩多久、血条（在外面等的灰色、没血条）；按触屏操作件的倍数放大。
   * 只是看的，不能点（攻击/休息跟宝宝一起用宝宝模式键切）。keysH 是左上角那几行键的高（未放大）。
   */
  private def drawHirelings(m: Me, keysH: Double): Unit =
    val s   = ui.ctlScale
    val now = ui.client.serverNow
    m.view.status.hirelings.zipWithIndex.foreach { (h, i) =>
      val r = Rect(ui.safe.left + 6, ui.safe.top + 6 + (keysH + 4 + i * (HireRowH + 3)) * s, HireRowW * s, HireRowH * s)
      val away = h.endsAt.isEmpty
      g.scaled(r.x, r.y, s) {
        g.frame(Rect(0, 0, HireRowW, HireRowH), "rgba(0,0,0,.6)", if away then "#666" else "#5a8a5a")
        g.text(h.name, 5, 3, if away then "#aaa" else "#9cff8a", bold = true)
        val left = HireInfo.leftText(h, now)
        g.text(left, HireRowW - 5 - g.width(left), 3, if away then "#aaa" else "#ffe08a")
        if !away then
          val ratio = math.max(0, math.min(1, h.hp.toDouble / math.max(1, h.maxHp)))
          g.rect(5, HireRowH - 8, HireRowW - 10, 4, "#300")
          g.rect(5, HireRowH - 8, math.round((HireRowW - 10) * ratio).toDouble, 4, "#2ecc71")
      }
    }

  /** 视野里有自己的宝宝 */
  private def hasPet(m: Me): Boolean =
    m.view.actors.values.exists(a => a.look match
      case mon: Look.Monster => mon.pet.exists(_.master == m.actor.id)
      case _                 => false
    )

  // ---------------- 触屏操作件（用户 #1140） ----------------

  /**
   * 锁定对象的信息卡：怪是名字、等级、攻防、经验（倍率后），中了毒或麻痹再加一行；宝宝绿框；别的玩家是名字、职业、灰/黄/红名
   * （#1225；安全区外打得到时红框，提醒攻击键会打他），下面一排键：组队（#1220：没组队「组队」、自己是队长时「加入小组」/「踢出小组」，队员没有）、
   * 「私聊」（聊天框填好「/名字 」）、「加好友」/「删好友」（#1221）、「交易」（#1222）、「装备」（#1263，看他身上穿的）。都有血条，右上角 × 取消锁定。
   */
  private def drawTarget(m: Me, top: Double): Unit =
    for
      id   <- ui.client.locked
      a    <- ui.client.actor(id)
      base <- targetCard(a.look, m.actor.id)
    do
      // 人机一边一直按敌人色（#1747：原来城里锁定城外的人机按「打不着」变绿、像友军），停战时另标一行；别的人物按此刻打不打得着
      val side = a.look match
        case l if l.botSide => base.copy(lines = base.lines ++ Option.when(ui.client.truced(a))(Board.TruceLine))
        case _: Look.Human  => base.copy(friend = !ui.client.canAttack(a))
        case _              => base
      val card = side.copy(lines = side.lines ++ afflictionLine(a.afflictions))
      val sickColor = Affliction.tint(a.afflictions).map(tintColor)
      val x = math.round((ui.W - TargetW) / 2).toDouble
      val r = Rect(x, top, TargetW, 37 + 15 * card.lines.size)
      ui.area(r)
      g.frame(r, "rgba(10,7,3,.8)", if card.friend then "#5a8a5a" else "#8a3a2a")
      g.text(card.title, x + 6, top + 5, if card.friend then "#9cff8a" else "#ffe08a", bold = true)
      val ratio = math.max(0, math.min(1, a.hp.value.toDouble / math.max(1, a.maxHp.value)))
      g.rect(x + 6, top + 22, TargetW - 12, 10, "#300")
      g.rect(x + 6, top + 22, math.round((TargetW - 12) * ratio).toDouble, 10, if card.friend then "#2ecc71" else "#d33")
      val hp = s"${a.hp.value}/${a.maxHp.value}"
      g.text(hp, x + (TargetW - g.width(hp)) / 2, top + 21, "#fff", bold = true)
      // 中毒、麻痹那行（有的话是最后一行）按身子的染色上色
      card.lines.zipWithIndex.foreach { (line, i) =>
        val color = if i >= side.lines.size then sickColor.getOrElse("#c0c0c0") else if i == 0 then "#ddd" else "#c0c0c0"
        g.text(line, x + 6, top + 37 + 15 * i, color)
      }
      val close = Rect(x + TargetW - 30, top, 30, 22)
      g.text("×", close.x + 11, close.y + 4, "#f88", bold = true)
      ui.button(Button(close, () => ui.ctl.unlock()))
      a.look match
        // 人机（#1440）不组队、不私聊、不交易
        case h: Look.Human if h.name != m.name && h.isPerson => drawPlayerKeys(m, a.id, h.name, Rect(x, r.y + r.h + 2, TargetW, 24))
        case _                                 => ()

  /** 锁定别的玩家时信息卡下面的一排键，平分 row 的宽。 */
  private def drawPlayerKeys(m: Me, id: ActorId, other: String, row: Rect): Unit =
    val isFriend = m.view.friends.exists(_.name == other)
    val keys =
      groupAction(m.view.group, m.name, other).map((label, cmd) => label -> (() => ui.social(cmd))).toList ++
        List(
          "私聊" -> (() => ui.whisperTo(other)),
          (if isFriend then "删好友" -> (() => ui.social(SocialCmd.RemoveFriend(other)))
           else "加好友" -> (() => ui.social(SocialCmd.AddFriend(other)))),
          // 交易（#1222）：对方也对我点了就打开交易窗口
          "交易" -> (() => ui.send(GameCmd.DealTry(id))),
          // 看他身上的装备（#1263，原版 Ctrl+右键点人）
          "装备" -> (() => ui.send(GameCmd.Inspect(id)))
        )
    // 各键宽 = 字宽 + 平分剩下的空（5 个键时「踢出小组」这种长字也放得下）
    val gap   = 3.0
    val texts = keys.map((label, _) => g.width(label))
    val pad   = (row.w - gap * (keys.size - 1) - texts.sum) / keys.size
    keys.zip(texts).foldLeft(row.x) { case (x, ((label, act), tw)) =>
      drawCardKey(Rect(x, row.y, tw + pad, row.h), label, act)
      x + tw + pad + gap
    }: Unit

  /** 锁定玩家时信息卡下面的组队键：能做什么由自己的组队状态决定（队员不能拉人踢人，没有键）。 */
  private def groupAction(group: GroupView, me: String, other: String): Option[(String, SocialCmd)] =
    if group.members.isEmpty then Some("组队" -> SocialCmd.CreateGroup(other))
    else if !group.isLeader(me) then None
    else if group.has(other) then Some("踢出小组" -> SocialCmd.RemoveMember(other))
    else Some("加入小组" -> SocialCmd.AddMember(other))

  private def drawCardKey(r: Rect, label: String, act: () => Unit): Unit =
    ui.area(r)
    g.frame(r, if ui.isPressed(r) then "rgba(90,70,30,.9)" else "rgba(10,7,3,.8)", "#c9a060")
    g.text(label, r.x + (r.w - g.width(label)) / 2, r.y + 6, "#ffe08a", bold = true)
    ui.button(Button(r, act))

  /** 锁定卡上中毒、麻痹那一行（没有就不加） */
  private def afflictionLine(as: Set[Affliction]): List[String] =
    val names = Affliction.values.toList.filter(as).map {
      case Affliction.GreenPoison => "绿毒"
      case Affliction.RedPoison   => "红毒"
      case Affliction.Paralyzed   => "麻痹"
      case Affliction.Slowed      => "减速"
    }
    Option.when(names.nonEmpty)("中了：" + names.mkString("、")).toList

  private def tintColor(t: BodyTint): String = t match
    case BodyTint.Green => "#7cff6a"
    case BodyTint.Red   => "#ff7a6a"
    case BodyTint.Gray  => "#d0d0d0"
    case BodyTint.Ice   => "#8fd8ff"

  /**
   * 信息卡的标题和文字行；野怪按怪物表显示攻防和经验，宝宝显示服务端发来的实际攻防（#1232，召唤的按技能等级和道术放大过），
   * 自己召唤的再提醒属性在召唤那一刻定下（#1827；#1406 时是跟着道术变）。
   */
  private def targetCard(look: Look, me: ActorId): Option[TargetCard] = look match
    // 有主人的人机（雇佣兵）照宝宝（#1737：原来也写「主动打人」，实际打它会变灰、什么都不掉）
    case h @ Look.Human(liege = Some(l)) =>
      Some(TargetCard(Board.humanTitle(h, Some(l.name)), friend = !h.botSide, List(s"${l.name} 的雇佣兵：打它和打宝宝一样（会变灰），死了什么都不掉")))
    case h: Look.Human if h.botSide =>
      Some(TargetCard(Board.humanTitle(h), friend = false, List("人机：主动打人，杀它不算 PK，只掉身上穿的装备")))
    case h: Look.Human => Some(TargetCard(Board.humanTitle(h), friend = true, h.guild.map(t => s"行会：${t.label}").toList ++ Describe.pkStandingLine(h.pk).toList))
    case m: Look.Monster =>
      ui.catalog.monster(m.kind).map { d =>
        def stats(dc: Span, ac: Span, mac: Span) = s"攻击 ${dc.lo}-${dc.hi}  防御 ${ac.lo}-${ac.hi}  魔防 ${mac.lo}-${mac.hi}"
        val kind = ui.catalog.displayName(d.name).value
        val name = s"$kind  ${d.level} 级"
        m.pet match
          case Some(pet) =>
            val resummon = pet.master == me && SpellRules.isSummoned(m.kind)
            TargetCard(
              s"${Renderer.petName(pet, kind)._1}  ${d.level} 级",
              friend = !look.botSide, // 人机的宝宝是敌人（#1445）
              stats(pet.dc, pet.ac, pet.mac) :: Option.when(resummon)("属性按召唤时你的道术和技能等级定下，重新召唤才变").toList
            )
          case None =>
            val tag = if SpellRules.kindOf(d) == mir.model.MonsterKind.Undead then "（不死系）" else ""
            TargetCard(s"$name$tag", friend = false, List(stats(d.dc, d.ac, d.mac), s"经验 ${d.exp.toLong * Rates.exp}"))
      }
    case _: Look.Npc => None

  private def drawStick(home: Pt): Unit =
    val js = ui.joystick
    val s  = ui.ctlScale
    js.radius = Joystick.Radius * s
    val base = if js.active then js.base else home
    val knob = if js.active then js.knob else base
    g.circle(base.x, base.y, js.radius, if js.active then "rgba(0,0,0,.4)" else "rgba(0,0,0,.35)", Some("rgba(216,162,74,.85)"))
    g.circle(knob.x, knob.y, 22 * s, if js.active then "rgba(216,162,74,.8)" else "rgba(216,162,74,.55)", Some("#d8a24a"))
    if !js.active then g.text("摇杆", base.x - g.width("摇杆") / 2, base.y - 6, "#fff", bold = true)
    // 电脑端在底盘上下左右标 W/S/A/D，提示键盘也能走（用户 11-26 #1344；键盘走路见 #1189）；触屏不标
    if !ui.touch then
      val off = js.radius * 0.72
      List(("W", 0.0, -off), ("S", 0.0, off), ("A", -off, 0.0), ("D", off, 0.0)).foreach { (k, dx, dy) =>
        g.text(k, base.x + dx - g.width(k) / 2, base.y + dy - 6, "#ffe08a", bold = true)
      }

  private def drawAttack(c: Pt): Unit =
    val ar = AttackR * ui.ctlScale
    val r  = Rect(c.x - ar, c.y - ar, ar * 2, ar * 2)
    g.circle(c.x, c.y, ar, if ui.isPressed(r) then "rgba(140,40,20,.85)" else "rgba(60,20,10,.7)", Some("#d8a24a"))
    g.text("攻击", c.x - g.width("攻击") / 2, c.y - 6, "#ffe08a", bold = true)
    ui.area(r)
    ui.button(Button(r, () => ui.ctl.attack()))

  /** 这一帧画出的技能键（电脑悬停说明用） */
  private var skillKeys = List.empty[SkillKey]

  /** 鼠标下技能键的说明（电脑悬停，#1830）：只在鼠标下最上层的按钮就是这个技能键时给，被窗口盖住不给（#1832） */
  def hover(m: Me, p: Pt): Option[List[Line]] =
    val top = ui.hits.buttonAt(p.x, p.y, 0).map(_.rect)
    skillKeys.collectFirst { case SkillKey(_, ls, d, r) if top.contains(r) => Describe.skillLines(ui.catalog, d, ls, m.stats) }

  /** 设了 F1–F8 快捷键的技能，按 F 几排（取消快捷键即消失，#1164） */
  private def keyedSkills: List[(Int, LearnedSkill, SkillDef)] =
    (for
      ls <- ui.ctl.activeSkills
      k  <- ls.key.filter(k => k >= 1 && k <= 8).toList
      d  <- ui.catalog.skill(ls.id).toList
    yield (k, ls, d)).sortBy(_._1)

  /** 技能环：摆在环心（攻击键）左上的两圈，F1-F4 内圈、F5-F8 外圈 */
  private def layoutRing(center: Pt): List[SkillKey] =
    val s  = ui.ctlScale
    val sr = SkillR * s
    keyedSkills.map { (k, ls, d) =>
      val ring = Rings(if k <= 4 then 0 else 1) * s
      val ang  = Angles((k - 1) % 4) * math.Pi / 180
      val cx   = center.x + ring * math.cos(ang)
      val cy   = center.y + ring * math.sin(ang)
      SkillKey(k, ls, d, Rect(cx - sr, cy - sr, sr * 2, sr * 2))
    }

  /**
   * 原版操作的两列（用户 12-09 #1866：只为看冷却、不用点）：贴屏幕右边、底下对齐操作件的上沿，
   * 设了的键按 F 几挨个排、一行两个（F1 F2 / F3 F4 …），没设的不留空。
   * 窗口矮、会叠到右上角小地图那一块时，整体挪到那一块的左边。
   */
  private def layoutColumns: List[SkillKey] =
    val s     = ui.ctlScale
    val d     = ColumnR * 2 * s
    val keys  = keyedSkills
    val rows  = (keys.size + 1) / 2
    val width = d * 2 + ColumnGapX * s
    val top   = controlsTop - rows * d - (rows - 1) * ColumnGapY * s
    val edge  = ui.W - ui.safe.right - ColumnEdge * s
    val block = ui.miniMap.block
    val left  = if block.w > 0 && top < block.y + block.h + ColumnGapY * s then math.min(edge, block.x - ColumnEdge * s) - width else edge - width
    keys.zipWithIndex.map { case ((k, ls, sd), i) =>
      SkillKey(k, ls, sd, Rect(left + (i % 2) * (d + ColumnGapX * s), top + (i / 2) * (d + ColumnGapY * s), d, d))
    }

  /**
   * 技能环：画法同 drawSkillFace，另外点一下同按那个 F 键、打锁定的（不往鼠标指，鼠标这时在环上）；
   * 按住看说明（触屏），电脑悬停也看说明（hover）。
   */
  private def drawRing(m: Me, keys: List[SkillKey]): Unit =
    skillKeys = keys
    keys.foreach { key =>
      val SkillKey(_, ls, d, r) = key
      drawSkillFace(m, key, ui.isPressed(r))
      ui.area(r)
      ui.button(Button(r, () => ui.ctl.castSkill(ls.id), leftOnly = true, onHold = Some(() =>
        ui.itemMenu.show(ItemMenu(Describe.skillLines(ui.catalog, d, ls, m.stats), Nil, r))
      )))
    }

  /** 画一个技能键（只画，不登记点击）：图标、冷却读秒、蓝不够变暗、左上角写 F 几；pressed 画成按下的颜色 */
  private def drawSkillFace(m: Me, key: SkillKey, pressed: Boolean): Unit =
    val SkillKey(k, ls, d, r) = key
    val (cx, cy) = (r.x + r.w / 2, r.y + r.h / 2)
    val sr       = r.w / 2
    g.circle(cx, cy, sr, if pressed then "rgba(90,70,30,.9)" else "rgba(0,0,0,.6)", Some("#8a6a3a"))
    g.imgCenter("magicon", d.effect * 2, r)
    val cd = m.view.cooldowns.get(ls.id).fold(0L)(t => t.value - ui.client.serverNow.value)
    if cd > 0 then
      g.circle(cx, cy, sr, "rgba(0,0,0,.6)")
      val t = if cd < 10000 then f"${cd / 1000.0}%.1f" else (cd / 1000).toString
      g.text(t, cx - g.width(t) / 2, cy - 6, "#fff", bold = true)
    else if m.stats.mp.value < SkillCost.mana(d, ls.level) then g.circle(cx, cy, sr, "rgba(0,0,80,.45)")
    g.text(s"F$k", r.x - 2, r.y - 4, "#ff0", bold = true)

object Board:
  /** 一个画出来的技能键：F 几、哪个技能、在哪 */
  final case class SkillKey(key: Int, skill: LearnedSkill, d: SkillDef, rect: Rect)

  /** F1–F8 技能键的摆法：Ring 攻击键左上的两圈、能点（触屏操作）；Columns 贴右边的两列、只看冷却（原版操作，#1866） */
  enum SkillLayout:
    case Ring, Columns
  /** 原版操作两列里技能键的半径、离屏幕右边多远、左右和上下的间隔（未放大；左右宽些，留出右列键左上角写的 F 几） */
  val ColumnR    = 16.0
  val ColumnEdge = 8.0
  val ColumnGapX = 10.0
  val ColumnGapY = 8.0
  /** 锁定人机一边时、我或它在安全区里（Look.truce，#1740）：卡上加这一行 */
  val TruceLine = "安全区内停战：你或它在安全区里，互相打不着"
  val Width     = 800.0
  val Height    = 251.0
  val ChatLines = 9
  /** 聊天框字宽（原版 BOXWIDTH 374，这里到框内右边）和行高 */
  val ChatWidth = 387.0
  val ChatRowH  = 12.0
  /** 左下角摇杆区宽度：聊天框从 208 起，留 8 像素不挨着 */
  val OrbStickWidth = 200.0
  val AttackR   = 38.0
  val SkillR    = 22.0
  /** 技能键离攻击键中心的距离：F1-F4 内圈，F5-F8 外圈 */
  val Rings  = Vector(92.0, 152.0)
  val Angles = Vector(180.0, 210.0, 240.0, 270.0)
  val TargetW = 210.0
  /**
   * 左上角的键（原版没有）：「留言」「更新日志」盖在游戏上打开网页，游戏不断。
   * 排法（用户 12-09 22:50 #1866）：「更新日志」和「传送」对调，第一行放游戏外的，第二行起是传送、攻击模式、宝宝模式这些游戏内功能。
   */
  val TopKeys: List[(String, UiAction)] = List(
    "更新日志" -> UiAction.OpenPage(WebPage.Changelog),
    "图鉴" -> UiAction.Bestiary,
    "留言" -> UiAction.OpenPage(WebPage.MessageBoard),
    "传送" -> UiAction.Teleport
  )
  /** 左上角一行几个键（用户 12-09 #1866：6 个分两行） */
  val TopKeysPerRow = 3
  val TopKeyW = 52.0
  val TopKeyH = 28.0
  /** HUD 键之间的空（未放大） */
  val KeyGap = 6.0
  /** 雇佣兵一行（#1712）的宽高（未放大） */
  val HireRowW = 168.0
  val HireRowH = 24.0
  /** 画出来的一个左上角键：lit 是亮着（宝宝休息时绿色） */
  final case class TopKey(label: String, action: UiAction, lit: Boolean)

  /** 锁定信息卡的内容：friend 是自己人（绿框绿血条），lines 是血条下面的几行 */
  final case class TargetCard(title: String, friend: Boolean, lines: List[String])

  /** 锁定人物（真人、人机）时信息卡的标题：「名字  职业  N 级」，跟怪的「名字  N 级」一样写在血条上方（#1623）；人机名字不加前缀（#1720） */
  def humanTitle(h: Look.Human, master: Option[String] = None): String =
    s"${h.name}${master.fold("")(n => s"($n)")}  ${h.job.label}  ${h.level} 级"
