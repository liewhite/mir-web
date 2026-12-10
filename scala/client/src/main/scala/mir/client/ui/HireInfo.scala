package mir.client.ui

import mir.core.{Gold, Millis}
import mir.model.{GearTier, Job}
import mir.protocol.HirelingView
import mir.rules.{BotSquads, BotTactics, HireRules}
import mir.tuning.{BotParams, BotTerms}

/**
 * 雇佣兵（#1712）在界面上的话：头领的对话、选了一档后的说明和可挑的时长（#1744）、选了时长后的总价、身上雇着的还剩多久。
 * 纯函数，数值全部从 shared 的 HireRules 和数值表现算（价钱及其管多久、可挑的时长、等级、套装、出招都看表）。
 */
object HireInfo:
  /** 头领对话：head（名字和开场白，npcs.tsv，#1829）后面接各档链接（link：档 → 链接命令），各档写表里的价钱（hirePriceMinutes 那么久的，#1891） */
  def talk(head: String, link: GearTier => String): String =
    val tiers = HireRules.offered.map((t, row) => s"<${t.label} ${money(row.price.value.toLong)}/${link(t)}>").mkString("  ")
    s"$head\\$tiers\\ \\<离开/@exit>"

  /** 开场白的 {雇佣档次}：开了的档从低到高，如「沃玛到赤月」，只开一档写那一档 */
  def tierSpan: String = HireRules.offered.map(_._1.label).distinct match
    case Nil       => ""
    case List(one) => one
    case all       => s"${all.head}到${all.last}"

  /** 开场白的 {雇佣时长}：能挑的时长，顿号分开 */
  def termsText: String = HireRules.terms.map(HireRules.termText).mkString("、")

  /**
   * 选了一档的说明，和（名额没满时）可以挑的时长（分钟）及各自的总价：表里的时长都列，钱不够的选了再提示金币不足（#1744）。
   */
  def apply(hired: Int, tier: GearTier): (List[Line], List[(Int, Long)]) =
    HireRules.open(tier) match
      case Left(why) => (List(Line(why, Tint.Bad)), Nil)
      case Right(row) =>
        val full = HireRules.full(hired)
        val lines =
          List(
            Line(s"${tier.label}档雇佣兵：${bodyText(row)}", Tint.Title),
            Line(s"价钱：每${HireRules.priceSpanText} ${money(row.price.value.toLong)}金币一个（带的药符包在里面）；你已雇 $hired 个，最多 ${HireRules.max} 个", Tint.Plain)
          ) ++ full.map(Line(_, Tint.Bad)).toList ++
            Job.values.toList.map(j => Line(s"${j.label}：${movesText(row, j)}", Tint.Plain)) ++
            List(
              Line("打怪护你，杀怪经验归你；你和队友打不到它；它杀人算你的 PK；你死它跟着死", Tint.Dim),
              Line(HireRules.ForfeitText, Tint.Bad),
              Line("只算你在线的时间：你下线它走，上线回来接着算；进试炼房时在外面等（不计时）；攻击/休息跟宝宝一起切", Tint.Dim)
            ) ++ (if full.isEmpty then List(Line("下面选雇多久：", Tint.Plain)) else Nil)
        (lines, if full.isEmpty then HireRules.terms.map(m => m -> HireRules.price(row, m)) else Nil)

  /** 选了时长后的说明（选职业那一步），和（钱够时）要给服务端核对的总价；钱不够（含总价超过身上金币上限）写金币不足 */
  def term(gold: Gold, tier: GearTier, minutes: Int): (List[Line], Option[Long]) =
    HireRules.open(tier) match
      case Left(why) => (List(Line(why, Tint.Bad)), None)
      case Right(row) =>
        val cost  = HireRules.price(row, minutes)
        val short = HireRules.short(gold, cost)
        val lines = List(
          Line(s"雇${tier.label}档雇佣兵 ${HireRules.termText(minutes)}（只算你在线的时间）：一个 ${money(cost)}金币", Tint.Title),
          Line(HireRules.ForfeitText, Tint.Bad),
          short.fold(Line("下面选职业：", Tint.Plain))(Line(_, Tint.Bad))
        )
        (lines, Option.when(short.isEmpty)(cost))

  /** 金币给人看：整万写「300 万」，上亿写「10.08 亿」（舍到两位小数） */
  def money(n: Long): String =
    if n >= Yi then s"${(BigDecimal(n) / Yi).setScale(2, BigDecimal.RoundingMode.DOWN).bigDecimal.stripTrailingZeros.toPlainString} 亿"
    else TrialInfo.wan(n)
  private val Yi = 100_000_000L

  /** 「50 级，穿赤月套」 */
  private def bodyText(row: BotTerms[?]): String =
    BotSquads.rank(row.rank).fold("")(rk => s"${rk.level.fold("")(l => s"$l 级，")}穿${rk.outfit}套")

  /** 出招：「魔法盾、雷电（打怪）、冰咆哮（打人）」——先做的事在前，攻击招池（#1851 按情况挑）在后 */
  private def movesText(row: BotTerms[?], job: Job): String =
    BotSquads.rank(row.rank).fold("") { rk =>
      val t = BotTactics.of(rk)
      (t(BotParams.moves(job)) ++ BotParams.spells(job).fold(Vector.empty)(t(_))).map(p => p.move.label + p.on.fold("")(c => s"（打${c.label}）")).mkString("、")
    }

  /** 一个雇佣兵还剩多久：「6天23小时」「1小时05分」「12分30秒」「45秒」；在外面等的加「（在外面等）」 */
  def leftText(h: HirelingView, now: Millis): String =
    val s = h.left(now) / 1000
    val (dd, hh, mm, ss) = (s / 86400, s % 86400 / 3600, s % 3600 / 60, s % 60)
    val t =
      if dd > 0 then s"${dd}天${hh}小时"
      else if hh > 0 then f"${hh}小时${mm}%02d分"
      else if mm > 0 then f"${mm}分${ss}%02d秒"
      else s"${ss}秒"
    if h.endsAt.isEmpty then s"$t（在外面等）" else t
