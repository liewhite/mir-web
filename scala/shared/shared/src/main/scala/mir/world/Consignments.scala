package mir.world

import mir.core.*
import mir.protocol.Tone
import mir.rules.{ExchangeRules, Purse}

/**
 * 交易所欠本图在线的人的，收进他身上（#1776）：卖出的钱、别处欠的金币（#1779 德州扑克）进金币（放不下的留着、只说一次，花掉一些后下一步自动到账），
 * 到期退回的东西进仓库（仓库不限格数）。每步对每个在线真人问一次交易所（没欠的只是一次查表）；收了就存档。
 * 坐在牌桌上的人金币先不到账（#1779：入座时按身上金币留了赢钱的余量，中途到账会挤掉它，离座时赢的就放不下），离座后下一步再收。
 * 先在交易所销账（写库）再放进身上（#1779）：销账写库失败时什么都没给，下一步重来，不会给了又留着账、下一步再给一次。
 */
private[world] object Consignments:
  def deliver(w: World): Unit =
    w.players.foreach { p =>
      val dues = w.exchange.dues(p.charName)
      if dues.nonEmpty then
        val seated = w.casino.seated(p)
        val (ready, _) = dues.filter(d => !seated || d.gold == 0L).foldLeft((Vector.empty[Due], p.gold)) { case ((ok, gold), d) =>
          Purse.add(gold, d.gold) match
            case Right(more) => (ok :+ d, more)
            case Left(_) =>
              if w.exchange.remind(d.id) then
                w.out.notice(p, s"${source(d)}${d.gold} 金币待领：身上金币放不下（最多 ${mir.core.Digits.grouped(Purse.max)}），花掉一些后自动到账", Tone.Bad)
              (ok, gold)
        }
        if ready.nonEmpty then
          w.exchange.settle(p.charName, ready.map(_.id).toSet)
          ready.foreach(collect(w, p, _))
          w.out.checkpoint(p)
    }

  /** 这一笔从哪来（提示的开头） */
  private def source(d: Due): String = d match
    case pay: Due.Proceeds  => s"交易所：你挂的 ${pay.label} 卖出了，"
    case c: Due.Credit      => s"${c.what}："
    case back: Due.Returned => s"交易所：你挂的 ${ExchangeRules.label(back.item)} "

  /** 收一笔（已销账、已查过放得下） */
  private def collect(w: World, p: Person, d: Due): Unit = d match
    case pay: Due.Proceeds =>
      gold(w, p, pay.net, s"交易所：你挂的 ${pay.label} 被${pay.buyer}买走了，标价 ${pay.price} 金币，扣手续费 ${pay.fee}，得 ${pay.net} 金币")
    case c: Due.Credit =>
      gold(w, p, c.amount, s"${c.what}：${c.amount} 金币到账")
    case back: Due.Returned =>
      p.storage.store(w.catalog, back.item)
      w.out.notice(p, s"交易所：你挂的 ${ExchangeRules.label(back.item)} 到期没人买，已退回你的仓库", Tone.System)

  /** 进钱：deliver 已查过放得下；万一放不下（不该有），多出的重新记成待领，不翻成负数、不丢（#2100） */
  private def gold(w: World, p: Person, amount: Long, text: String): Unit =
    val (g, over) = Purse.addUpTo(p.gold, amount)
    p.gold = g
    w.exchange.credit(p.charName, over, "放不下的金币", held = false): Unit
    w.out.selfSound(p, Sounds.money)
    w.out.notice(p, text, Tone.Good)
