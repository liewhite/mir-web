package mir.rules

import mir.core.*
import mir.tuning.{BotTerms, BotTermsRows, HireParams, PaidUse, PerSpan, TrialRoomParams, Tuning}

/**
 * 雇佣兵（#1712，用户 12-07 #1708 定，原版没有）：在盟重找「雇佣兵头领」，挑一档（bot-hire.tsv 用途「雇佣兵」写了的档）和职业，交金币雇一个人机跟着自己打怪护主。
 *
 * - 不限玩家等级，按档收钱（bot-hire.tsv 的价钱是 hirePriceMinutes 那么久的单价，药符包在里面；用户 12-10 #1891 定每 3 小时）；时长雇时在 hireTerms 里挑
 *   （用户 12-07 #1744 定，12-10 #1891 定 3 小时起租），总价 = 单价 × 雇的分钟 ÷ hirePriceMinutes，钱不够（含超过身上金币上限）提示金币不足。一人最多同时 hireMax 个（hire-rules.tsv，用户 12-07 13:31 定 3）。
 *   上限改小了已雇的不赶走，只是不能再雇。
 * - 雇的是人机档表 bot-ranks.tsv 里的一档（bot-hire.tsv 引用，职业由雇主挑）：等级、装备、药符、打法照那一档，挑目标用护主（#1710）。
 * - 时长只算主人在线的时间：主人下线它消失，上线回到身边接着算剩下的；进试炼房时在外面等、不计时（同诱惑宝宝，trial-room.tsv 的 hirelings）；
 *   能进卧龙山庄；换图跟着；主人在城里它跟进城（安全区里本来就打不了人）。
 * - 其余照宝宝规矩（#1709 的随从通用化）：打不打得到看主人的攻击模式（和平、编组模式碰不到，全体模式会误伤，同宝宝；#1737 改正原来「主人和队友打不到」的说法）、杀怪经验给主人、杀人 PK 记主人、被它杀照「被玩家杀」掉落、
 *   死了谁也不给东西、主人死它跟着死。攻击/休息跟着主人的宝宝模式（#1386）。
 * 开了哪些档、时长和名字给人看、试炼房进不进和赏金猎人共用（PaidBots，#1738）。
 * 世界那边（刷出、到期、跟着换图、下线上线）在 mir.world.Bots、Roster。
 */
object HireRules extends PaidBots[PerSpan.type](PaidUse.Hire):
  protected def table: BotTermsRows[PerSpan.type] = Tuning.current.botHire.hire
  protected def inTrial: Boolean                  = Tuning.current.trialRoom(TrialRoomParams.hirelings)

  /** 一人最多同时几个 */
  def max: Int = Tuning.current.hireRules(HireParams.hireMax)

  /** 可以挑的时长（分钟，按表里写的先后；#1744） */
  def terms: List[Int] = Tuning.current.hireRules(HireParams.hireTerms).toList

  /** minutes 是不是表里能挑的时长 */
  def offersTerm(minutes: Int): Boolean = terms.contains(minutes)

  /** 表里的价钱管多少分钟（#1891） */
  def priceMinutes: Int = Tuning.current.hireRules(HireParams.hirePriceMinutes)

  /** 表里的价钱管多久给人看：「3小时」 */
  def priceSpanText: String = termText(priceMinutes)

  /**
   * 雇一个跟 minutes 分钟的总价：单价 × 分钟 ÷ hirePriceMinutes（不满按比例，不足一枚金币进一；#1744、#1891）。
   * 算成 Long：1 周的高档总价会超过身上金币的上限（Int），那样的就是付不起（#1744）。
   */
  def price(row: BotTerms[PerSpan.type], minutes: Int): Long =
    val cost = row.price.value.toLong * minutes
    val per  = priceMinutes.toLong
    cost / per + (if cost % per == 0 then 0L else 1L)

  /** 时长给人看：「1小时」「1天」「1周」 */
  def termText(minutes: Int): String = Minutes.text(minutes.toLong)

  /** 名额满了的理由；没满为 None（have：已经雇着几个，含在试炼房外面等的） */
  def full(have: Int): Option[String] =
    Option.when(have >= max)(s"最多同时雇 $max 个雇佣兵，你已经雇了 $have 个")

  /** 总价超过身上金币上限（TradeRules.GoldMax）：钱再多也付不起，按钮上标出来（#1747） */
  def overCap(cost: Long): Boolean = cost > TradeRules.GoldMax

  /** 金币不够付 cost 的理由（含总价超过身上金币上限的）；够为 None */
  def short(gold: Gold, cost: Long): Option[String] =
    if overCap(cost) then Some(s"金币不足：要 $cost 金币，超过身上金币上限 ${TradeRules.GoldMax}，雇不了这么久")
    else Option.when(gold.value.toLong < cost)(s"金币不足：要 $cost 金币，你身上只有 ${gold.value}")

  /** 契约作废的规矩（用户 12-07 #1747：照现在、写明白）：雇佣确认和选时长处都写 */
  val ForfeitText = "你死或它战死，契约作废、不退钱"

  /** 雇不了的理由：满了、金币不够；雇得了为 None */
  def refusal(have: Int, gold: Gold, row: BotTerms[PerSpan.type], minutes: Int): Option[String] =
    full(have).orElse(short(gold, price(row, minutes)))
