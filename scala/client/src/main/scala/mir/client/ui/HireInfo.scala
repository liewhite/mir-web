package mir.client.ui

import mir.core.{Gold, Millis}
import mir.model.{GearTier, Job}
import mir.protocol.HirelingView
import mir.rules.{BotSquads, BotTactics, HireRules}
import mir.tuning.{BotParams, HireTier}

/**
 * 雇佣兵（#1712）在界面上的话：头领的对话、选了一档后的确认说明、身上雇着的还剩多久。
 * 纯函数，数值全部从 shared 的 HireRules 和数值表现算（价钱、时长、等级、套装、出招都看表）。
 */
object HireInfo:
  /** 头领对话：规矩和各档链接（link：档 → 链接命令） */
  def talk(name: String, link: GearTier => String): String =
    val tiers = HireRules.offered.map((t, row) => s"<${t.label} ${TrialInfo.wan(row.price.value.toLong)}/${link(t)}>").mkString("  ")
    val span  = HireRules.offered.map(_._1.label).distinct match
      case Nil       => ""
      case List(one) => one
      case all       => s"${all.head}到${all.last}"
    s"$name：\\我手下有${span}各档的好手，战法道都有，不看你的等级，\\按档收钱，药符我包了。雇来跟着你打怪、护着你，\\只算你在线的时间，最多同时雇 ${HireRules.max} 个。挑一档看看：\\$tiers\\ \\<离开/@exit>"

  /** 选了一档的确认说明，和（雇得了时）要给服务端核对的价钱 */
  def apply(hired: Int, gold: Gold, tier: GearTier): (List[Line], Option[Gold]) =
    HireRules.open(tier) match
      case Left(why) => (List(Line(why, Tint.Bad)), None)
      case Right(row) =>
        val refusal = HireRules.refusal(hired, gold, row)
        val lines =
          List(
            Line(s"${tier.label}档雇佣兵：${bodyText(row)}，跟你 ${HireRules.termText(row)}", Tint.Title),
            Line(s"价钱：${TrialInfo.wan(row.price.value.toLong)}金币一个（带的药符包在里面）；你已雇 $hired 个，最多 ${HireRules.max} 个", Tint.Plain)
          ) ++ refusal.map(Line(_, Tint.Bad)).toList ++
            Job.values.toList.map(j => Line(s"${j.label}：${movesText(row, j)}", Tint.Plain)) ++
            List(
              Line("打怪护你，杀怪经验归你；你和队友打不到它；它杀人算你的 PK；你死它跟着走", Tint.Dim),
              Line("只算你在线的时间：你下线它走，上线回来接着算；进试炼房时在外面等（不计时）；攻击/休息跟宝宝一起切", Tint.Dim),
              Line("下面选职业：", Tint.Plain)
            )
        (lines, Option.when(refusal.isEmpty)(row.price))

  /** 「50 级，穿赤月套」（三个职业一样就写一份） */
  private def bodyText(row: HireTier): String =
    Job.values.toList.flatMap(j => BotSquads.rank(row.rank(j)).map(rk => s"${rk.level.fold("")(l => s"$l 级，")}穿${rk.outfit}套")).distinct.mkString("；")

  /** 出招先后：「魔法盾、雷电（打怪）、冰咆哮（打人）」 */
  private def movesText(row: HireTier, job: Job): String =
    BotSquads.rank(row.rank(job)).fold("")(rk => BotTactics.of(rk)(BotParams.moves(job)).map(p => p.move.label + p.on.fold("")(c => s"（打${c.label}）")).mkString("、"))

  /** 一个雇佣兵还剩多久：「1小时05分」「12分30秒」「45秒」；在外面等的加「（在外面等）」 */
  def leftText(h: HirelingView, now: Millis): String =
    val s = h.left(now) / 1000
    val (hh, mm, ss) = (s / 3600, s % 3600 / 60, s % 60)
    val t = if hh > 0 then f"${hh}小时${mm}%02d分" else if mm > 0 then f"${mm}分${ss}%02d秒" else s"${ss}秒"
    if h.endsAt.isEmpty then s"$t（在外面等）" else t
