package mir.rules

import mir.data.{ItemDef, ItemKind, ScrollEffect}
import mir.tuning.{DropLine, DropOdds}

/**
 * 爆率表（drops.tsv）的行怎么掷、掷中的行变成地上的物品件数，以及每只怪的件数上限（#1241）。
 * 金币不经过件数这一步（不占名额）。
 */
object DropRules:
  /** 掷一次：num/den 的机会中 */
  def hits(o: DropOdds)(using rng: Rng): Boolean = o.num > 0 && rng.random(o.den) < o.num

  /** 一只怪要掷的每一次：每行按「次数」重复，各次独立 */
  def rolls(lines: List[DropLine]): List[DropLine] = lines.flatMap(l => List.fill(l.rolls)(l))

  /** 地上的一件：可叠物一叠（count 个）算一件，不可叠的每个一件（count = 1）。line 留着按掉率排稀有度。 */
  final case class Piece(line: DropLine, item: ItemDef, count: Int)

  /** 一行掷中后掉的件：可叠的一次掉多个就是一叠（#1159），不可叠的掉 amount 件。 */
  def pieces(line: DropLine, item: ItemDef): List[Piece] =
    val n = math.max(1, line.amount)
    if ItemKind.stacks(item) then List(Piece(line, item, n)) else List.fill(n)(Piece(line, item, 1))

  /**
   * 超过 Rates.maxDropsPerKill 件时只留最稀有的：按表里的掉率从低到高排，取前 N 件。
   * 同爆率的先随机打乱（#1282）：否则名额不够时永远是表里靠前的几件，排后面的永远不掉。没超就原样返回。
   */
  def cap(all: List[Piece])(using Rng): List[Piece] =
    if all.sizeIs <= Rates.maxDropsPerKill then all
    else
      all.groupBy(rarity).toList.sortBy(_._1)
        .flatMap((_, same) => Rng.shuffle(same))
        .take(Rates.maxDropsPerKill)

  /**
   * 怪掉的这件直接进归属者身上、不落地（用户 11-26 #1328 定）：药（含捆装药，即自动捡物里「药品」那类）是；
   * 祝福油也是（用户 11-27 #1389 定）。金币不经过这里，也一律直接进。其余照旧掉地上。进不去（包裹满了）的照旧落地。
   */
  def toOwner(item: ItemDef): Boolean =
    ItemKind.pickupKind(item) == mir.model.PickupKind.Potion || item.kind == ItemKind.Scroll(ScrollEffect.Bless)

  /** 表里的掉率，越小越稀有；比值相同的算同一档（如 1/10 和 2/20）。 */
  private def rarity(p: Piece): Double = rarity(p.line)
  private def rarity(line: DropLine): Double = line.odds.chance

  /** 一行掷中后掉几件（同 pieces） */
  private def pieceCount(line: DropLine, item: ItemDef): Int = if ItemKind.stacks(item) then 1 else math.max(1, line.amount)

  /**
   * 每行在一只怪身上真掉出来（掷中，且至少一件没被件数上限挤掉）的概率，按 rows 的顺序；怪物图鉴（Bestiary）用。
   * rows 是这只怪每一次掷（rolls 展开后，不含金币）和各自的物品，掷中概率是表里的掉率。照 cap 算准确值：
   * 比它稀有的行掉的件数 X 先占名额，同稀有度的其余行掉 Y 件和它的 k 件一起打乱分剩下的 s = 上限 − X 个名额，
   * 它一件都没轮上的概率 = C(Y, s) / C(Y + k, s)。
   */
  def keptOdds(rows: List[(DropLine, ItemDef)]): List[Double] =
    val cap = Rates.maxDropsPerKill
    /** 这些行合计掉出的件数的分布（下标 = 件数） */
    def spread(rs: List[(DropLine, ItemDef)]): Vector[Double] =
      rs.foldLeft(Vector(1.0)) { case (dist, (row, item)) =>
        val p = row.odds.chance
        val k = pieceCount(row, item)
        Vector.tabulate(dist.size + k)(n => dist.lift(n).getOrElse(0.0) * (1 - p) + (if n >= k then dist(n - k) * p else 0.0))
      }
    /** 同档 y 件和自己的 k 件打乱后取前 s 件，自己至少轮上一件的概率 */
    def lands(s: Int, y: Int, k: Int): Double =
      if s <= 0 then 0.0
      else if s > y then 1.0
      else 1 - (0 until s).map(i => (y - i).toDouble / (y + k - i)).product
    val indexed = rows.zipWithIndex
    indexed.map { case ((row, item), i) =>
      val p      = row.odds.chance
      val r      = rarity(row)
      val rarer  = spread(indexed.collect { case (o, j) if j != i && rarity(o._1) < r => o })
      val tied   = spread(indexed.collect { case (o, j) if j != i && rarity(o._1) == r => o })
      val k      = pieceCount(row, item)
      val inside = for
        (px, x) <- rarer.zipWithIndex.take(cap)
        (py, y) <- tied.zipWithIndex
      yield px * py * lands(cap - x, y, k)
      p * inside.sum
    }
