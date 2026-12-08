package mir.world

import mir.core.*
import mir.protocol.Tone
import mir.rules.{ExchangeRules, TradeRules}

/**
 * 交易所欠本图在线的人的，收进他身上（#1776）：卖出的钱进金币（放不下的留着、只说一次，花掉一些后下一步自动到账），
 * 到期退回的东西进仓库（仓库不限格数）。每步对每个在线真人问一次交易所（没欠的只是一次查表）；收了就存档。
 */
private[world] object Consignments:
  def deliver(w: World): Unit =
    w.players.foreach { p =>
      val dues = w.exchange.dues(p.charName)
      if dues.nonEmpty then
        val got = dues.flatMap(d => Option.when(collect(w, p, d))(d.id)).toSet
        if got.nonEmpty then
          w.exchange.settle(p.charName, got)
          w.out.checkpoint(p)
    }

  /** 收一笔：收进了为真 */
  private def collect(w: World, p: Person, d: Due): Boolean = d match
    case pay: Due.Proceeds =>
      val net = pay.net
      if p.gold.value.toLong + net <= TradeRules.GoldMax then
        p.gold = p.gold + Gold(net.toInt)
        w.out.selfSound(p, Sounds.money)
        w.out.notice(p, s"交易所：你挂的 ${pay.label} 被${pay.buyer}买走了，标价 ${pay.price} 金币，扣手续费 ${pay.fee}，得 $net 金币", Tone.Good)
        true
      else
        if w.exchange.remind(pay.id) then
          w.out.notice(p, s"交易所：你挂的 ${pay.label} 卖出了，$net 金币待领：身上金币放不下（最多 ${TradeRules.GoldMax}），花掉一些后自动到账", Tone.Bad)
        false
    case back: Due.Returned =>
      Inventory.store(w.catalog, p.storage, back.item)
      w.out.notice(p, s"交易所：你挂的 ${ExchangeRules.label(back.item)} 到期没人买，已退回你的仓库", Tone.System)
      true
