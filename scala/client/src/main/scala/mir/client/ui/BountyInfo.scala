package mir.client.ui

import mir.core.{Gold, Millis}
import mir.model.{GearTier, Job}
import mir.protocol.{BountyBoardView, BountyOutcome}
import mir.rules.{BotSquads, BountyRules}
import mir.tuning.BountyTier

/**
 * 赏金猎人（#1723）在界面上的话：赏金使者的对话、下单的确认说明、公告板。
 * 纯函数，数值全部从 shared 的 BountyRules 和数值表现算（价钱、时长、个数上限、等级、套装都看表）。
 */
object BountyInfo:
  /** 每行最多列几档的链接（对话框 416 宽） */
  private val TiersPerLine = 3

  /** 使者对话：规矩、各档链接（link：档 → 链接命令）、公告板链接 */
  def talk(name: String, link: GearTier => String, boardLink: String): String =
    val tiers = BountyRules.offered.map((t, row) => s"<${t.label} ${TrialInfo.wan(row.price.value.toLong)}/${link(t)}>").grouped(TiersPerLine).map(_.mkString("  ")).mkString("\\")
    s"$name：\\出钱雇赏金猎人追杀一个人：只算他在线的时间，\\杀死他一次就收工；猎人进不了城，在城外等。\\谁悬赏了谁、结果如何，「最近悬赏动态」里谁都看得到。\\挑一档（一个猎人的价钱）：\\$tiers\\<最近悬赏动态/$boardLink>   <离开/@exit>"

  /** 一档的说明（选职业那一步）：几级、穿什么、追多久、价钱、规矩 */
  def tierLines(tier: GearTier, target: String): List[Line] =
    BountyRules.open(tier) match
      case Left(why) => List(Line(why, Tint.Bad))
      case Right(row) =>
        List(
          Line(s"悬赏 $target：${tier.label}档赏金猎人（${bodyText(row)}）", Tint.Title),
          Line(s"一个 ${TrialInfo.wan(row.price.value.toLong)}金币，追 ${BountyRules.termText(row)}（只算他在线的时间），一份最多雇 ${BountyRules.maxPerOrder} 个", Tint.Plain),
          Line(s"结束：他被猎人杀死一次、猎人全被打死、到时间，先到为准", Tint.Dim),
          Line(s"他不在线也能下单，上线后猎人追过去；他在城里猎人在城外等；进试炼房不跟、不计时", Tint.Dim),
          Line(s"目标至少 ${BountyRules.minLevel} 级，身上最多 ${BountyRules.maxOnTarget} 个猎人；你最多同时挂 ${BountyRules.maxOrders} 份", Tint.Dim),
          Line("下面选职业：", Tint.Plain)
        )

  /** 选个数那一步：每种个数一个键（金币不够的不列），和要给服务端核对的总价 */
  def counts(tier: GearTier, gold: Gold): List[(Int, Long)] =
    BountyRules.open(tier).toOption.toList.flatMap { row =>
      (1 to BountyRules.maxPerOrder).toList.map(n => n -> BountyRules.price(row, n)).filter(_._2 <= gold.value.toLong)
    }

  /** 选个数那一步的说明 */
  def countLines(tier: GearTier, job: Job, target: String, gold: Gold): List[Line] =
    val can = counts(tier, gold)
    List(Line(s"悬赏 $target：雇几个${BountyRules.nameOf(tier, job)}？", Tint.Title)) ++
      (if can.isEmpty then List(Line("金币不够雇一个", Tint.Bad)) else Nil)

  /** 「50 级，穿赤月套」（三个职业一样就写一份） */
  private def bodyText(row: BountyTier): String =
    Job.values.toList.flatMap(j => BotSquads.rank(row.rank(j)).map(rk => s"${rk.level.fold("")(l => s"$l 级，")}穿${rk.outfit}套")).distinct.mkString("；")

  /** 公告板：还在追的（目标、雇主、几个猎人还活几个、还剩多久），最近的结果 */
  def boardLines(b: BountyBoardView, now: Millis): List[Line] =
    val open =
      if b.open.isEmpty then List(Line("现在没有在追的悬赏", Tint.Dim))
      else
        b.open.map { o =>
          val clock = if o.running then s"还剩 ${BountyRules.leftText(o.leftMs)}" else s"他不在线，停在 ${BountyRules.leftText(o.leftMs)}"
          Line(s"${o.employer} 悬赏 ${o.target}：${o.tier.label}${o.job.label} ${o.alive}/${o.count} 个，$clock", Tint.Plain)
        }
    val done = b.done.map { d =>
      val tint = d.outcome match
        case BountyOutcome.Caught(_) => Tint.Bad
        case BountyOutcome.Routed    => Tint.Good
        case _                       => Tint.Dim
      Line(s"${ago(d.at, now)}：${d.employer} 悬赏 ${d.target}（${d.tier.label}${d.job.label} ${d.count} 个）—— ${d.target}${d.outcome.label}", tint)
    }
    List(Line("最近悬赏动态", Tint.Title)) ++ open ++ (if done.isEmpty then Nil else Line("已结束的", Tint.Title) :: done)

  /** 「刚才」「5 分钟前」「3 小时前」「2 天前」 */
  private def ago(at: Millis, now: Millis): String =
    val m = math.max(0L, now - at) / 60_000
    if m < 1 then "刚才" else if m < 60 then s"$m 分钟前" else if m < 24 * 60 then s"${m / 60} 小时前" else s"${m / (24 * 60)} 天前"
