package mir.poker

import zio.json.*

/**
 * 德州扑克（#1774，本服加的小游戏，原版没有）的牌：一副 52 张，不要大小王。
 * 这一包（mir.poker）只放扑克本身的规矩（牌、比牌、下注、分池），不知道游戏世界、金币、数值表；
 * 世界里的牌桌（mir.world.Casino）拿它算，桌子档位、时限这些可调的数在 poker.tsv、poker-rules.tsv。
 */
enum Suit(val symbol: String, val red: Boolean):
  case Spades   extends Suit("♠", false)
  case Hearts   extends Suit("♥", true)
  case Diamonds extends Suit("♦", true)
  case Clubs    extends Suit("♣", false)

/** 点数从 2 到 A；value 是比大小用的数（2…14，A 最大；A 当 1 只在 A-2-3-4-5 这种顺子里） */
enum Rank(val label: String):
  case Two   extends Rank("2")
  case Three extends Rank("3")
  case Four  extends Rank("4")
  case Five  extends Rank("5")
  case Six   extends Rank("6")
  case Seven extends Rank("7")
  case Eight extends Rank("8")
  case Nine  extends Rank("9")
  case Ten   extends Rank("10")
  case Jack  extends Rank("J")
  case Queen extends Rank("Q")
  case King  extends Rank("K")
  case Ace   extends Rank("A")

  def value: Int = ordinal + Rank.Lowest

object Rank:
  /** 最小的点数 2 */
  val Lowest: Int = 2
  /** A 的点数 */
  def AceValue: Int = Ace.value
  def ofValue(v: Int): Rank = Rank.fromOrdinal(v - Lowest)

final case class Card(rank: Rank, suit: Suit):
  def label: String = s"${suit.symbol}${rank.label}"
  /** 0…51：花色 × 13 + 点数，发给页面用 */
  def code: Int = suit.ordinal * Rank.values.length + rank.ordinal

object Card:
  /** 整副牌（按花色、点数排好，洗牌见 Deck） */
  val deck: Vector[Card] = for s <- Suit.values.toVector; r <- Rank.values.toVector yield Card(r, s)

  def fromCode(n: Int): Option[Card] = deck.lift(n)

  given JsonCodec[Card] = JsonCodec.int.transformOrFail(n => fromCode(n).toRight(s"没有第 $n 张牌"), _.code)

object Deck:
  /** 洗好的一副牌（Fisher–Yates，随机数由外面给：服务端用安全随机数，测试用固定种子） */
  def shuffled(using rng: mir.rules.Rng): List[Card] = mir.rules.Rng.shuffle(Card.deck.toList)
