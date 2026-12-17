package mir.rules

import mir.core.Gold
import mir.tuning.{GlobalRates, Tuning}

/**
 * 身上金币的上限和加钱（#2100）：所有进钱（捡钱、怪掉的钱、卖东西、挖矿换钱、交易、交易所到账、德州扑克离桌）只经这里，
 * 上限只在这里查（rates.tsv goldMax，现查、可热换）。调用处只决定放不下时怎么办：
 * 原版 IncGold 放不下就不给（捡不起留在地上、卖不了、矿石不换），交易所和牌桌多出的记成待领（addUpTo）。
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

  /** 加 n（负数当 0），放到上限为止：(加完的, 放不下的那部分) */
  def addUpTo(g: Gold, n: Long): (Gold, Long) =
    val want = n.max(0L)
    val kept = want.min(room(g))
    (add(g, kept).getOrElse(g), want - kept)
