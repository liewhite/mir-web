package mir.client.ui

import mir.core.ItemUid
import mir.data.Catalog
import mir.model.ItemInstance
import mir.rules.{Forge, RandomUpgrade}
import mir.tuning.{EconomyParams as K, ForgeTable, Tuning, UpgradeStat}
import mir.view.ViewState

/**
 * 铁匠强化装备的说明（#1661）：先列各项属性的成功率和金币让玩家挑一项，再弹确认框列出会收走的首饰、金币、成功率怎么来的。
 * 纯函数，数值全部从 shared 的 Forge 现算（和服务端同一套）。
 */
object ForgeInfo:
  /** 身上（穿着的、包裹里的）这件装备此刻的样子；找不到为 None */
  def find(view: ViewState, uid: ItemUid): Option[ItemInstance] =
    view.bag.flatten.find(_.uid == uid).orElse(view.worn.values.find(_.uid == uid))

  def quote(catalog: Catalog, view: ViewState, it: ItemInstance, s: UpgradeStat): Forge.Quote =
    Forge.quote(it, s, view.bag.flatten, catalog.item)

  private def econ = Tuning.current.economy

  private def gold(n: Int): String = s"$n 金币"

  /** 百分之几的倍数给人看：60 → 「0.6」 */
  private def times(hundredths: Int): String = (BigDecimal(hundredths) / 100).bigDecimal.stripTrailingZeros.toPlainString

  /** 选属性的说明：每项一行「攻击 +0→+1　80%　20000 金币」 */
  def pickLines(catalog: Catalog, view: ViewState, it: ItemInstance): List[Line] =
    Line(s"强化 ${RandomUpgrade.shownName(it)}：选一项属性", Tint.Title) ::
      Line("成功这项 +1；失败装备不变（不会碎），金币和首饰成败都收走", Tint.Dim) ::
      UpgradeStat.values.toList.map { s =>
        val q = quote(catalog, view, it, s)
        val js = if q.jewels.isEmpty then "无首饰" else s"首饰 ${q.jewels.size} 件"
        Line(s"${s.label} +${q.over}→+${q.over + 1}　成功率 ${Forge.shownPct(q.chance)}　${gold(q.gold)}　$js", if q.chance > 0 then Tint.Plain else Tint.Dim)
      }

  /** 确认框各行和（能强化时）要发的报价 */
  def confirm(catalog: Catalog, view: ViewState, money: Int, it: ItemInstance, s: UpgradeStat): (List[Line], Option[Forge.Quote]) =
    val q    = quote(catalog, view, it, s)
    val rule = Tuning.current(ForgeTable)(s)
    val why  = catalog.item(it.name).fold(Some("数据表里没有这件物品"))(Forge.refusal(_, q, money))
    val jewels =
      if q.jewels.isEmpty then Line(s"首饰：包裹里没有带${s.label}的项链、手镯、戒指（不带也能强化，成功率低）", Tint.Dim)
      else Line(s"收走首饰：${q.jewels.map(j => s"${RandomUpgrade.shownName(j.item)}（${s.label} ${j.points}）").mkString("、")}")
    val lines = List(
      Line(s"强化 ${RandomUpgrade.shownName(it)} 的「${s.label}」：+${q.over} → +${q.over + 1}", Tint.Title),
      Line(s"金币：${gold(q.gold)}（你有 $money）", if money >= q.gold then Tint.Plain else Tint.Bad),
      jewels,
      Line(s"成功率 ${Forge.shownPct(q.chance)}", Tint.Good),
      Line(
        s"= 基础 ${Forge.shownPct(q.base)}（首次 ${Forge.shownPct(rule.firstChance)}，每高 1 点 ×${times(rule.chanceDecay)}）" +
          s" × (1 + 首饰 ${q.jewelPoints} 点加成 ${Forge.shownPct(q.jewelBonus)}，每点 ${Forge.shownPct(rule.jewelPerPoint)}、最多 ${econ(K.forgeJewelCapPct)}%)" +
          s"，最高 ${econ(K.forgeMaxChancePct)}%",
        Tint.Dim
      ),
      Line("包裹里这项最高的首饰会自动收走，不想用的先存仓库", Tint.Dim),
      Line("失败：装备不变（不会碎），金币和首饰照样收走", Tint.Bad)
    ) ++ why.map(Line(_, Tint.Bad))
    (lines, Option.when(why.isEmpty)(q))
