package mir.client.ui

import mir.data.Catalog
import mir.model.ItemInstance
import mir.rules.{Forge, RandomUpgrade}
import mir.tuning.UpgradeStat
import mir.view.ViewState

/**
 * 铁匠强化武器的说明（#1661）：先列各项属性的门槛、成功率和金币让玩家挑一项，再弹确认框列出会收走的首饰、金币、成功率怎么来的。
 * 纯函数，数值全部从 shared 的 Forge 现算（和服务端同一套）。
 */
object ForgeInfo:
  def quote(catalog: Catalog, view: ViewState, it: ItemInstance, s: UpgradeStat): Forge.Quote =
    Forge.quote(it, s, view.bag.flatten, catalog.item)

  private def gold(n: Int): String =
    if n >= 10_000 && n % 10_000 == 0 then s"${n / 10_000} 万金币" else s"$n 金币"

  /** 选属性的说明：每项一行「攻击 +0→+1　首饰 13/门槛 8　成功率 67.5%　100 万金币」 */
  def pickLines(catalog: Catalog, view: ViewState, it: ItemInstance): List[Line] =
    Line(s"强化 ${RandomUpgrade.shownName(it)}：选一项属性", Tint.Title) ::
      Line("首饰这项点数到门槛才能强化，越多成功率越高；成功这项 +1，失败可能倒退 −1（不会碎），金币和首饰成败都收走", Tint.Dim) ::
      UpgradeStat.values.toList.map { s =>
        val q = quote(catalog, view, it, s)
        q.step match
          case None => Line(s"${s.label} +${q.over}　已经强化到头", Tint.Dim)
          case Some(st) =>
            Line(
              s"${s.label} +${q.over}→+${q.level}　首饰 ${q.jewelPoints}/门槛 ${st.minPoints}　成功 ${Forge.shownPct(q.chance)}　倒退 ${Forge.shownPct(q.back)}　${gold(q.gold)}",
              if q.chance > 0 then Tint.Plain else Tint.Dim
            )
      }

  /** 确认框各行和（能强化时）要发的报价 */
  def confirm(catalog: Catalog, view: ViewState, money: Long, it: ItemInstance, s: UpgradeStat): (List[Line], Option[Forge.Quote]) =
    val q   = quote(catalog, view, it, s)
    val why = Forge.refusal(q, money)
    val jewels =
      if q.jewels.isEmpty then Line(s"首饰：包裹里没有带${s.label}的项链、手镯、戒指", Tint.Bad)
      else Line(s"收走首饰：${q.jewels.map(j => s"${RandomUpgrade.shownName(j.item)}（${s.label} ${j.points}）").mkString("、")}")
    val rule = q.step.toList.flatMap { st =>
      List(
        Line(s"成功 ${Forge.shownPct(q.chance)}　倒退 ${Forge.shownPct(q.back)}　不进不退 ${Forge.shownPct(mir.tuning.Percent.Basis - q.chance - q.back)}", Tint.Good),
        Line(
          s"升到 +${q.level}：首饰${s.label}至少 ${st.minPoints} 点（${Forge.shownPct(st.minChance)}），" +
            s"${st.fullPoints} 点及以上 ${Forge.shownPct(st.fullChance)}，中间按点数算；你的首饰 ${q.jewelPoints} 点。倒退：这项 −1",
          Tint.Dim
        )
      )
    }
    val lines = List(
      Line(s"强化 ${RandomUpgrade.shownName(it)} 的「${s.label}」：+${q.over} → +${q.level}", Tint.Title),
      Line(s"金币：${gold(q.gold)}（你有 $money）", if money >= q.gold then Tint.Plain else Tint.Bad),
      jewels
    ) ++ rule ++ List(
      Line("包裹里这项最高的首饰会自动收走，不想用的先存仓库", Tint.Dim),
      Line("失败：可能倒退（这项 −1）或不进不退，武器不会碎；金币和首饰照样收走", Tint.Bad)
    ) ++ why.map(Line(_, Tint.Bad))
    (lines, Option.when(why.isEmpty)(q))
