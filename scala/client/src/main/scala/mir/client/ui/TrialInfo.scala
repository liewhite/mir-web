package mir.client.ui

import mir.core.{Gold, ItemUid}
import mir.data.Catalog
import mir.model.{GearTier, Job, Sex}
import mir.rules.TrialRules
import mir.tuning.{BotParams, TrialRoomParams, TrialTier, Tuning}
import mir.view.ViewState

/**
 * 试炼使者选了一档之后的确认说明（#1515）：门票要什么、包裹里会收走哪几件（和服务端同一个 TrialRules.ticket 配出来的）、
 * 对手、奖励、规矩。纯函数，数值全部从 shared 的 TrialRules 和数值表现算。
 */
object TrialInfo:
  /** 说明各行，和（门票够时）要给服务端核对的装备 */
  def apply(catalog: Catalog, view: ViewState, gold: Gold, sex: Sex, tier: GearTier): (List[Line], Option[Set[ItemUid]]) =
    TrialRules.tierOf(tier) match
      case None    => (List(Line(TrialRules.closed(tier), Tint.Bad)), None) // 换表后那一档不开了（#1705）
      case Some(t) => open(catalog, view, gold, tier, t)

  private def open(catalog: Catalog, view: ViewState, gold: Gold, tier: GearTier, t: TrialTier): (List[Line], Option[Set[ItemUid]]) =
    val ticket = TrialRules.ticket(tier, view.bag.flatten, gold, catalog.item)
    val rewards = Job.values.toList.map(j => j -> TrialRules.reward(t, j))
    val lines =
      List(
        Line(s"${tier.label}档试炼：单挑一个${tier.label}档人机（和你同级、${outfitText(t)}技能 ${skillText(t)} 级）", Tint.Title),
        Line(s"门票：${TrialRules.ticketText(tier, t)}", Tint.Plain)
      ) ++
        (ticket match
          case Right(tk) => List(Line(s"会收走：${tk.pieces.map(_.name.value).mkString("、")}", Tint.Plain))
          case Left(why) => List(Line(why, Tint.Bad))) ++
        List(Line(s"打赢：${sureText(rewards)}", Tint.Good)) ++ chanceLine(rewards).toList ++
        List(
          Line(s"限时 ${t.limitMs / 60_000} 分钟；${drugsText(long = true)}，回城卷可以随时认输离开", Tint.Dim),
          Line(s"输了、超时、认输门票都不退；死在房里${deathText(catalog)}，点「回城复活」出来", Tint.Dim),
          Line("下面选对手的职业：", Tint.Plain)
        )
    (lines, ticket.toOption.map(_.uids))

  /** 打赢一定得的：「经验 100 万，必掉祝福油」（对手那一档的经验和人机爆率表里必掉的，#1658；各职业不一样时分开写） */
  private def sureText(rewards: List[(Job, TrialRules.Reward)]): String =
    val exp  = byJob(rewards)(r => Option.when(r.exp.value > 0)(s"经验 ${wan(r.exp.value)}"))
    val sure = byJob(rewards)(r => Option.when(r.sure.nonEmpty)(s"必掉${r.sure.map(_.value).mkString("、")}"))
    (exp ++ sure).mkString("，")

  /** 看运气掉的：「另有约 20% 机会掉一件赤月档装备（战士 8 种、法师 8 种、道士 7 种，对手职业的或谁都能穿的）；掉在对手尸体旁，记得捡」 */
  private def chanceLine(rewards: List[(Job, TrialRules.Reward)]): Option[Line] =
    Option.when(rewards.exists(_._2.chancy.nonEmpty)) {
      val pct   = byJob(rewards)(r => Option.when(r.chancy.nonEmpty)(s"${decimal(math.round(r.chancyMean * 1000) / 10.0)}%")).mkString
      val tiers = rewards.flatMap(_._2.chancy).flatMap(l => mir.rules.GearTiers.of(l.item)).distinct
      val what  = tiers match
        case List(t) => s"一件${t.label}档装备"
        case _       => "东西"
      val kinds = rewards.map((j, r) => s"${j.label} ${r.chancy.map(_.item).distinct.size} 种").mkString("、")
      Line(s"另有约 $pct 机会掉$what（$kinds）；装备掉在对手尸体旁，记得捡", Tint.Good)
    }

  /** 三个职业一样就写一份，不一样就「战士 X、法师 Y、道士 Z」；都没有为空 */
  private def byJob(rewards: List[(Job, TrialRules.Reward)])(f: TrialRules.Reward => Option[String]): List[String] =
    val each = rewards.map((j, r) => j -> f(r))
    each.map(_._2).distinct match
      case List(None)    => Nil
      case List(Some(x)) => List(x)
      case _             => List(each.collect { case (j, Some(x)) => s"${j.label} $x" }.mkString("、"))

  /** 「100 万」；不是整万的照写 */
  def wan(n: Long): String = if n % 10_000 == 0 then s"${n / 10_000} 万" else n.toString

  /** 对手穿什么：「穿祖玛整套装备、」（对手那一档的套装，bot-ranks.tsv；各职业的套装不一样或查不到就不写） */
  private def outfitText(t: TrialTier): String =
    Job.values.toList.map(j => TrialRules.foeRank(t, j).map(_.outfit)).distinct match
      case List(Some(o)) => s"穿${o}整套装备、"
      case _             => ""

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

  /** 打赢必得什么（各档对手的人机爆率表里必掉的，#1658）：多数档一样的写在前面，不一样的档括号里补上，如「祝福油（终极档是超级祝福油）」 */
  def prizeText: String =
    val byPrize = TrialRules.offered.groupMap((_, t) => Job.values.toList.flatMap(TrialRules.reward(t, _).sure).distinct.map(_.value).mkString("、"))(_._1)
    val (main, _) = byPrize.maxBy((p, ts) => (ts.size, -ts.map(_.ordinal).min))
    val others = byPrize.removed(main).toList.sortBy(_._2.map(_.ordinal).min).map((p, ts) => s"${ts.map(_.label).mkString("、")}档是${if p.isEmpty then "什么都没有" else p}")
    "经验和" + main + (if others.isEmpty then "" else others.mkString("（", "，", "）"))

  /** 有哪一档的对手可能掉比这档高的装备（人机爆率表，#1658）就补一句（句号结尾），都没有为空 */
  def upgradeHint: String =
    val higher = TrialRules.offered.exists((g, t) =>
      Job.values.exists(j => TrialRules.reward(t, j).chancy.exists(l => mir.rules.GearTiers.of(l.item).exists(_.ordinal > g.ordinal)))
    )
    if higher then "还有机会掉一件高一档的装备。" else ""

  /** 死在房里（被人机打死）掉什么：查死亡掉落表（#1578 表里试炼房写的不掉）；各间写得不一样就都列出来 */
  private def deathText(catalog: Catalog): String =
    import mir.rules.DeathDrops
    import mir.model.DeathDrop
    TrialRules.rooms(catalog.data).map(r => DeathDrop.summary(DeathDrops.slainBy(r, mir.model.KillerKind.Bot))).distinct.mkString("或")

  private def decimal(x: Double): String = BigDecimal(x).bigDecimal.stripTrailingZeros.toPlainString

  /** 对手学会的技能等级（各职业对手那档的风格里的 skillLevel，#1707）：都一样写一个数，不一样按职业列 */
  private def skillText(t: mir.tuning.TrialTier): String =
    val levels = Job.values.toList.map(j => j -> mir.rules.BotSquads.tactics(t.foe(j))(BotParams.skillLevel))
    if levels.map(_._2).distinct.size == 1 then levels.head._2.toString else levels.map((j, n) => s"${j.label} $n").mkString("、")
