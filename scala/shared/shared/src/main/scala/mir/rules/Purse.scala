package mir.rules

import mir.core.Gold
import mir.tuning.{GlobalRates, Tuning}

/**
 * 身上金币的加钱和扣钱：所有进钱（捡钱、怪掉的钱、卖东西、挖矿换钱、交易、交易所到账、德州扑克离桌，#2100）和
 * 扣钱（买东西、门票、雇佣、悬赏、修理、强化、换衣服性别、理发、行会、交易、牌桌入座和补筹码，#2106）只经这里，
 * 所以身上金币不会超过上限、也不会扣成负数（Gold 没有 + 和 -）。上限只在这里查（rates.tsv goldMax，现查、可热换）。
 * 调用处只决定放不下时怎么办：原版 IncGold 放不下就不给（捡不起留在地上、卖不了、矿石不换），交易所和牌桌多出的记成待领（addUpTo）。
 * 扣钱各处在前面已按自己的说法查过够不够（「建行会要 N 金币，你的不够」等），spend 的「金币不够」只兜底。
 */
object Purse:
  /** 身上金币上限 */
  def max: Long = Tuning.current.rates(GlobalRates.goldMax)

  /** 还放得下多少（表调低后已超过的为 0） */
  def room(g: Gold): Long = (max - g.value).max(0L)

  /** 放不下时的提示 */
  def full: String = s"身上金币太多了（最多 ${mir.core.Digits.grouped(max)}），花掉一些再来"

  /** 加 n（n 不许负数）：放得下返回加完的，放不下返回原因、什么都不加 */
  def add(g: Gold, n: Long): Either[String, Gold] =
    Either.cond(n >= 0 && n <= room(g), Gold(g.value + n), full)

  /** 扣钱不够时的提示 */
  def short: String = "金币不够"

  /** 扣 n（n 不许负数）：够就返回扣完的，不够返回原因、什么都不扣 */
  def spend(g: Gold, n: Long): Either[String, Gold] =
    Either.cond(n >= 0 && n <= g.value, Gold(g.value - n), short)

  /** 加 n（负数当 0），放到上限为止：(加完的, 放不下的那部分) */
  def addUpTo(g: Gold, n: Long): (Gold, Long) =
    val want = n.max(0L)
    val kept = want.min(room(g))
    (add(g, kept).getOrElse(g), want - kept)
