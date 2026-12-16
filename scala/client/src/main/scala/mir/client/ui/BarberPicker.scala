package mir.client.ui

import mir.client.render.Frames
import mir.model.EquipSlot
import mir.rules.Barber
import mir.tuning.Hairstyle

/**
 * 理发师的挑发型面板（#2095）：画在对话框下面（和商店的物品列表同一个位置），hairstyles.tsv 的每款一格，
 * 格子里是自己（同性别、穿着身上的衣服）朝下站着、换上这款的上半身，下面写名字和价钱；现在的那款金框、写「现在」。
 * 点一格交给 pick（MerchantPanel 弹确认框）。
 */
object BarberPicker:
  val Cols   = 6
  val CellW  = 68
  val CellH  = 88
  /** 格子里人像那一块的高（下面两行字） */
  private val FaceH = 60
  private val TitleH = 20
  val Width  = Cols * CellW + 8
  def height(n: Int): Int = TitleH + ((n + Cols - 1) / Cols) * CellH + 6
  /** 人像的脚下格子相对格子左上角：身子图的偏移以格子左上角为原点（同地图上画人），这样摆头在格子上部 */
  private val FootX = (CellW - mir.client.assets.MapData.UnitX) / 2
  private val FootY = 62

  def draw(ui: ClassicUi, m: Me, x: Double, y: Double, close: () => Unit, pick: Hairstyle => Unit): Unit =
    import ui.{catalog, g}
    val styles = Barber.styles
    val panel  = Rect(x, y, Width, height(styles.size))
    ui.area(panel)
    g.frame(panel, "rgba(16,12,8,.92)", "#8a7650")
    g.text(s"挑一款发型（身上 ${Gfx.gold(m.stats.gold.value.toLong)} 金币）", x + 8, y + 5, "#ff0", bold = true)
    val shut = "收起"
    val sw   = g.textW(shut, x + Width - g.width(shut) - 8, y + 5, "#ff0", bold = true)
    g.rect(x + Width - sw - 8, y + 18, sw, 1, "#ff0")
    ui.hit(Rect(x + Width - sw - 12, y, sw + 12, TitleH))(close())
    val sex   = m.sex
    val dress = m.view.worn.get(EquipSlot.Dress).flatMap(i => catalog.item(i.name)).fold(0)(_.shape) * 2 + sex.code
    val frame = Frames.standing(mir.core.Dir.Down)
    styles.zipWithIndex.foreach { (st, i) =>
      val cell = Rect(x + 4 + (i % Cols) * CellW, y + TitleH + (i / Cols) * CellH, CellW, CellH)
      val now  = st.id == m.hair
      g.frame(Rect(cell.x + 1, cell.y + 1, cell.w - 2, cell.h - 2), if now then "rgba(90,70,20,.6)" else "rgba(0,0,0,.4)", if now then "#ffd040" else "#554a36")
      g.clipped(Rect(cell.x + 2, cell.y + 2, cell.w - 4, FaceH)) {
        val (fx, fy) = (cell.x + FootX, cell.y + FootY)
        val body = g.sprite("hum", dress * Frames.HumanFrames + frame).orElse(g.sprite("hum", sex.code * Frames.HumanFrames + frame))
        body.foreach(b => g.ctx.drawImage(b.img, b.sx, b.sy, b.w, b.h, fx + b.ox, fy + b.oy, b.w, b.h))
        g.sprite(st.lib.label, st.set(sex) * Frames.HumanFrames + frame)
          .foreach(h => g.ctx.drawImage(h.img, h.sx, h.sy, h.w, h.h, fx + h.ox, fy + h.oy, h.w, h.h))
      }
      g.text(st.name, cell.x + (cell.w - g.width(st.name)) / 2, cell.y + FaceH + 4, if now then "#ffd040" else "#fff")
      val price = if now then "现在的" else s"${TrialInfo.wan(st.price.value.toLong)}金币"
      g.text(price, cell.x + (cell.w - g.width(price)) / 2, cell.y + FaceH + 17, if now then "#ffd040" else "#ff0")
      ui.hit(cell)(pick(st))
    }
