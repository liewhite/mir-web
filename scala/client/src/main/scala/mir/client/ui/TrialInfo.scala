package mir.client.ui

import mir.core.{Gold, ItemUid}
import mir.data.Catalog
import mir.model.{GearTier, Job, Sex}
import mir.rules.TrialRules
import mir.tuning.{TrialRoomParams, Tuning}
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
        Line(s"${tier.label}档试炼：单挑一个${tier.label}档人机（和你同级、${outfitText(t.foe)}技能 ${mir.rules.BotSquads.SkillLevel} 级）", Tint.Title),
        Line(s"门票：${TrialRules.ticketText(tier)}", Tint.Plain)
      ) ++
        (ticket match
          case Right(tk) => List(Line(s"会收走：${tk.pieces.map(_.name.value).mkString("、")}", Tint.Plain))
          case Left(why) => List(Line(why, Tint.Bad))) ++
        List(Line(s"打赢必得：${t.prize.value}${expText(t.exp)}", Tint.Good)) ++ upgrade ++
        List(
          Line(s"限时 ${t.limitMs / 60_000} 分钟；${drugsText(long = true)}，回城卷可以随时认输离开", Tint.Dim),
          Line(s"输了、超时、认输门票都不退；死在房里${deathText(catalog)}，点「回城复活」出来", Tint.Dim),
          Line("下面选对手的职业：", Tint.Plain)
        )
    (lines, ticket.toOption.map(_.uids))

  /** 打赢给的经验：「、经验 100 万」（trial.tsv「经验」，#1658；0 不写） */
  private def expText(exp: mir.core.Exp): String =
    val n = exp.value
    if n <= 0 then ""
    else if n % 10_000 == 0 then s"、经验 ${n / 10_000} 万"
    else s"、经验 $n"

  /** 对手穿什么：「穿祖玛整套装备、」（对手那一档的套装，bot-ranks.tsv；表里查不到就不写） */
  private def outfitText(foe: String): String = mir.rules.BotSquads.rank(foe).fold("")(rk => s"穿${rk.outfit}整套装备、")

  /** 房里许喝哪些药（trial-room.tsv 的 drugs）；long 时把为什么、人机带什么药也写上 */
  def drugsText(long: Boolean): String =
    import mir.data.DrugRule
    val rule = Tuning.current.trialRoom(TrialRoomParams.drugs)
    val more = rule match
      case DrugRule.Any      => ""
      case DrugRule.ManaOnly => "（回血的药不许喝，人机也只带魔法药）"
      case DrugRule.Banned   => "（人机也不带药）"
      case DrugRule.NoInstant => "（一次回满的药不许喝，人机也不带）"
    rule.inRoom + (if long then more else "")

  /** 打赢必得什么（trial.tsv 的「必掉」）：多数档一样的写在前面，不一样的档括号里补上，如「祝福油（终极档是超级祝福油）」 */
  def prizeText: String =
    val byPrize = GearTier.values.toList.groupBy(TrialRules.tierOf(_).prize.value)
    val (main, _) = byPrize.maxBy((p, ts) => (ts.size, -ts.map(_.ordinal).min))
    val others = byPrize.removed(main).toList.sortBy(_._2.map(_.ordinal).min).map((p, ts) => s"${ts.map(_.label).mkString("、")}档是$p")
    main + (if others.isEmpty then "" else others.mkString("（", "，", "）"))

  /** 有哪一档打赢还有机会得高一档的装备（trial.tsv「高一档装备掉率%」）就补一句（句号结尾），都没有为空 */
  def upgradeHint: String =
    if GearTier.values.exists(t => t.next.isDefined && TrialRules.tierOf(t).upgradePerMille > 0) then "还有机会得一件高一档的装备。" else ""

  /** 死在房里（被人机打死）掉什么：查死亡掉落表（#1578 表里试炼房写的不掉）；各间写得不一样就都列出来 */
  private def deathText(catalog: Catalog): String =
    import mir.rules.DeathDrops
    import mir.model.DeathDrop
    TrialRules.rooms(catalog.data).map(r => DeathDrop.summary(DeathDrops.slainBy(r, mir.model.KillerKind.Bot))).distinct.mkString("或")

  private def decimal(x: Double): String = BigDecimal(x).bigDecimal.stripTrailingZeros.toPlainString
