package mir.client.ui

import mir.core.{Gold, ItemUid}
import mir.data.Catalog
import mir.model.{GearTier, Job, Sex}
import mir.rules.TrialRules
import mir.view.ViewState

/**
 * 试炼使者选了一档之后的确认说明（#1515）：门票要什么、包裹里会收走哪几件（和服务端同一个 TrialRules.ticket 配出来的）、
 * 对手、奖励、规矩。纯函数，数值全部从 shared 的 TrialRules 和数值表现算。
 */
object TrialInfo:
  /** 说明各行，和（门票够时）要给服务端核对的装备 */
  def apply(catalog: Catalog, view: ViewState, gold: Gold, sex: Sex, tier: GearTier): (List[Line], Option[Set[ItemUid]]) =
    val t      = TrialRules.tierOf(tier)
    val ticket = TrialRules.ticket(tier, view.bag.flatten, gold, catalog.item)
    val upgrade = tier.next match
      case Some(up) if t.upgradePerMille > 0 =>
        val counts = Job.values.toList.map(j => s"${j.label} ${TrialRules.upgradeChoices(tier, j, sex, catalog.item).size}")
        List(Line(s"另有 ${decimal(t.upgradePerMille / 10.0)}% 机会得一件${up.label}装备（对手职业的或谁都能穿的，随机一件；候选件数：${counts.mkString("、")}）", Tint.Good))
      case _ => Nil
    val lines =
      List(
        Line(s"${tier.label}档试炼：单挑一个${tier.label}档人机（${mir.rules.BotSquads.tierOf(tier).level} 级、穿${tier.label}档整套、技能 3 级）", Tint.Title),
        Line(s"门票：${TrialRules.ticketText(tier)}", Tint.Plain)
      ) ++
        (ticket match
          case Right(tk) => List(Line(s"会收走：${tk.pieces.map(_.name.value).mkString("、")}", Tint.Plain))
          case Left(why) => List(Line(why, Tint.Bad))) ++
        List(Line(s"打赢必得：${t.prize.value}", Tint.Good)) ++ upgrade ++
        List(
          Line(s"限时 ${t.limitMs / 60_000} 分钟；房里只能喝魔法药（回血的药不许喝，人机也只带魔法药），回城卷可以随时认输离开", Tint.Dim),
          Line(s"输了、超时、认输门票都不退；死在房里${deathText(catalog)}，点「回城复活」出来", Tint.Dim),
          Line("下面选对手的职业：", Tint.Plain)
        )
    (lines, ticket.toOption.map(_.uids))

  /** 死在房里掉不掉：试炼房在地图表写了「死了不掉」就不掉（#1578），否则照死亡掉落表「人机」那行 */
  private def deathText(catalog: Catalog): String =
    import mir.rules.DeathDrop
    if TrialRules.rooms(catalog.data).forall(DeathDrop.sparedOn) then "不掉东西"
    else s"照普通死亡（${DeathDrop.summary(DeathDrop.slainBy(mir.model.KillerKind.Bot))}）"

  private def decimal(x: Double): String = BigDecimal(x).bigDecimal.stripTrailingZeros.toPlainString
