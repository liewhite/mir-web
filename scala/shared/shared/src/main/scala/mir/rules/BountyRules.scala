package mir.rules

import mir.core.*
import mir.tuning.{BotTerms, BotTermsRows, BountyParams, PaidUse, TrialRoomParams, Tuning}

/**
 * 赏金猎人（#1723，用户 12-07 #1721 定，原版没有）：在盟重找「赏金使者」，输入要追杀的角色名、挑一档（bot-hire.tsv 用途「赏金猎人」写了的档）、职业和个数，
 * 交金币雇赏金猎人（人机）追杀他。
 *
 * - 三件事先到为准就结束：目标被猎人杀死一次（他身上的悬赏全部结束、猎人都走）、这一份的猎人全被打死、到时间。
 * - 时间只算目标在线的时间：目标下线猎人消失、上线追回来接着算；目标在城里也算（猎人进不了安全区，在外面等）；
 *   目标进试炼房猎人不跟、不计时（trial-room.tsv 的 hunters）。目标不在线也能下单，上线后生效。
 * - 猎人追上来：目标进一张图后 bountyCatchUpMs 刷在离他 bountyArriveMin～bountyArriveMax 格的安全区外；换图带着血蓝和剩的药符（不回满）。
 * - 猎人没有主人：杀了目标不给雇主记 PK；目标被它杀照「被人机杀」掉落；目标杀了猎人照档表给经验掉落（悬赏档写 0）。
 * - 公开：赏金使者那里的公告板谁都能看（目标、雇主、几个猎人、剩多久、最近的结果）。
 * 开了哪些档、时长和名字给人看、试炼房进不进和雇佣兵共用（PaidBots，#1738）。
 * 全服的登记和公告板在 mir.social.BountyBoard，猎人在图上追、换图跟着在 mir.world.Bots。
 */
object BountyRules extends PaidBots[Long](PaidUse.Bounty):
  protected def table: BotTermsRows[Long] = Tuning.current.botHire.bounty
  protected def inTrial: Boolean = Tuning.current.trialRoom(TrialRoomParams.hunters)

  private def rules = Tuning.current.bountyRules

  def maxOnTarget: Int = rules(BountyParams.bountyMaxOnTarget)
  def maxPerOrder: Int = rules(BountyParams.bountyMaxPerOrder)
  def maxOrders: Int   = rules(BountyParams.bountyMaxOrders)
  def minLevel: Int    = rules(BountyParams.bountyMinLevel)
  def arriveMin: Int   = rules(BountyParams.bountyArriveMin)
  def arriveMax: Int   = rules(BountyParams.bountyArriveMax)
  def catchUpMs: Long  = rules(BountyParams.bountyCatchUpMs)
  def history: Int     = rules(BountyParams.bountyHistory)

  /** count 个这一档的总价（金币，算成 Long 免得乘爆） */
  def price(row: BotTerms[Long], count: Int): Long = row.price.value.toLong * count

  /** 下单时在世界这边能查的（个数、金币、价钱对不对）；全服才查得到的（目标在不在、几级、上限）在 BountyBoard */
  def refusal(row: BotTerms[Long], count: Int, gold: Gold, seen: Long): Option[String] =
    if count < 1 || count > maxPerOrder then Some(s"一份悬赏雇 1～$maxPerOrder 个猎人")
    else if price(row, count) != seen then Some("悬赏的价钱变了，请重新确认")
    else if gold.value.toLong < price(row, count) then Some(s"雇 $count 个要 ${price(row, count)} 金币，你的不够")
    else None

  /** 一份追多久给人看：「30 分钟」 */
  def termText(row: BotTerms[Long]): String = s"${row.term / Minutes.Ms} 分钟"

  /** 剩多久给人看（不足一分钟算一分钟）：「12 分钟」 */
  def leftText(leftMs: Long): String = s"${(math.max(0L, leftMs) + 59_999) / 60_000} 分钟"
