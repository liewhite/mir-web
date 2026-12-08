package mir.poker

/** 牌型，从小到大（德州扑克标准牌型） */
enum Category(val label: String):
  case HighCard      extends Category("高牌")
  case OnePair       extends Category("一对")
  case TwoPair       extends Category("两对")
  case Trips         extends Category("三条")
  case Straight      extends Category("顺子")
  case Flush         extends Category("同花")
  case FullHouse     extends Category("葫芦")
  case Quads         extends Category("四条")
  case StraightFlush extends Category("同花顺")

/**
 * 一手牌（最好的 5 张）有多大：先比牌型，牌型一样再按 ranks 从前往后逐个比点数
 * （对子、三条先放成组的点数，后面是踢脚；顺子、同花顺只放最大那张，A-2-3-4-5 算 5）。
 */
final case class HandValue(category: Category, ranks: List[Int]):
  /** 给人看：「一对 K」「两对 A、8」「顺子（到 10）」「皇家同花顺」 */
  def label: String =
    def r(v: Int) = Rank.ofValue(v).label
    category match
      case Category.StraightFlush if ranks.headOption.contains(Rank.AceValue) => "皇家同花顺"
      case Category.Straight | Category.StraightFlush => s"${category.label}（到 ${r(ranks.head)}）"
      case Category.OnePair | Category.Trips | Category.Quads => s"${category.label} ${r(ranks.head)}"
      case Category.TwoPair => s"${category.label} ${r(ranks.head)}、${r(ranks(1))}"
      case Category.FullHouse => s"${category.label}（${r(ranks.head)} 带 ${r(ranks(1))}）"
      case Category.Flush | Category.HighCard => s"${category.label} ${r(ranks.head)}"

object HandValue:
  given Ordering[HandValue] = (a, b) =>
    val c = a.category.ordinal.compare(b.category.ordinal)
    if c != 0 then c
    else a.ranks.zipAll(b.ranks, 0, 0).iterator.map((x, y) => x.compare(y)).find(_ != 0).getOrElse(0)

/** 比牌：5 到 7 张牌里挑最大的 5 张算牌型（直接按点数、花色数，不逐个组合试）。 */
object HandEval:
  /** 一手牌算几张：5 张 */
  val HandSize: Int = 5

  def best(cards: Seq[Card]): HandValue =
    val values  = cards.map(_.rank.value)
    val flush   = cards.groupBy(_.suit).values.find(_.size >= HandSize).map(_.map(_.rank.value))
    // 按（张数多、点数大）排好的各点数
    val groups  = values.groupBy(identity).toList.map((v, vs) => (v, vs.size)).sortBy((v, n) => (-n, -v))
    def kickers(excluded: Set[Int], n: Int): List[Int] = values.filterNot(excluded).distinct.sorted.reverse.take(n).toList
    flush.flatMap(fs => straightHigh(fs.toSet)).map(h => HandValue(Category.StraightFlush, List(h)))
      .orElse(groups.collectFirst { case (v, 4) => HandValue(Category.Quads, v :: kickers(Set(v), 1)) })
      .orElse {
        for
          (t, _) <- groups.find(_._2 >= 3)
          (p, _) <- groups.find((v, n) => v != t && n >= 2)
        yield HandValue(Category.FullHouse, List(t, p))
      }
      .orElse(flush.map(fs => HandValue(Category.Flush, fs.sorted.reverse.take(HandSize).toList)))
      .orElse(straightHigh(values.toSet).map(h => HandValue(Category.Straight, List(h))))
      .orElse(groups.collectFirst { case (v, 3) => HandValue(Category.Trips, v :: kickers(Set(v), 2)) })
      .getOrElse {
        groups.filter(_._2 == 2).map(_._1) match
          case a :: b :: _ => HandValue(Category.TwoPair, List(a, b) ++ kickers(Set(a, b), 1))
          case a :: Nil    => HandValue(Category.OnePair, a :: kickers(Set(a), 3))
          case Nil         => HandValue(Category.HighCard, kickers(Set.empty, HandSize))
      }

  /** 这些点数里最大的顺子到几（A 也能当 1 接 2-3-4-5）；没有顺子为空 */
  def straightHigh(vs: Set[Int]): Option[Int] =
    val low = Rank.Lowest - 1 // A 当 1
    val has = (v: Int) => vs.contains(if v == low then Rank.AceValue else v)
    (Rank.AceValue to (low + HandSize - 1) by -1).find(h => (h - HandSize + 1 to h).forall(has))
