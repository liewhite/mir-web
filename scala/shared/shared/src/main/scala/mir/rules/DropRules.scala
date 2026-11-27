package mir.rules

import mir.data.{DropDef, ItemDef}

/**
 * 掷中的爆率行变成地上的物品件数，以及每只怪的件数上限（#1241）。
 * 金币不经过这里（不占名额）。
 */
object DropRules:
  /** 地上的一件：可叠物一叠（count 个）算一件，不可叠的每个一件（count = 1）。row 留着按原版爆率排稀有度。 */
  final case class Piece(row: DropDef, item: ItemDef, count: Int)

  /** 一行爆率掷中后掉的件：可叠的一次掉多个就是一叠（#1159），不可叠的掉 amount 件。 */
  def pieces(row: DropDef, item: ItemDef): List[Piece] =
    val n = math.max(1, row.amount)
    if ItemKind.stacks(item) then List(Piece(row, item, n)) else List.fill(n)(Piece(row, item, 1))

  /**
   * 超过 Rates.maxDropsPerKill 件时只留最稀有的：按数据表原版爆率（不乘倍率）从低到高排，取前 N 件。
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
    ItemKind.pickupKind(item) == mir.model.PickupKind.Potion || ItemKind.of(item) == ItemKind.Scroll(ScrollEffect.Bless)

  /** 原版爆率（不乘倍率），越小越稀有；比值相同的算同一档（如 1/10 和 2/20）。 */
  private def rarity(p: Piece): Double = rarity(p.row)
  private def rarity(row: DropDef): Double = row.numerator.toDouble / row.denominator

  /** 一行掷中后掉几件（同 pieces） */
  private def pieceCount(row: DropDef, item: ItemDef): Int = if ItemKind.stacks(item) then 1 else math.max(1, row.amount)

  /**
   * 每行在一只怪身上真掉出来（掷中，且至少一件没被件数上限挤掉）的概率，按 rows 的顺序；怪物图鉴（Bestiary）用。
   * rows 是这只怪的物品行（不含金币）、各自的物品和掷中概率（Rates.dropChance）。照 cap 算准确值：
   * 比它稀有的行掉的件数 X 先占名额，同稀有度的其余行掉 Y 件和它的 k 件一起打乱分剩下的 s = 上限 − X 个名额，
   * 它一件都没轮上的概率 = C(Y, s) / C(Y + k, s)。
   */
  def keptOdds(rows: List[(DropDef, ItemDef, Double)]): List[Double] =
    val cap = Rates.maxDropsPerKill
    /** 这些行合计掉出的件数的分布（下标 = 件数） */
    def spread(rs: List[(DropDef, ItemDef, Double)]): Vector[Double] =
      rs.foldLeft(Vector(1.0)) { case (dist, (row, item, p)) =>
        val k = pieceCount(row, item)
        Vector.tabulate(dist.size + k)(n => dist.lift(n).getOrElse(0.0) * (1 - p) + (if n >= k then dist(n - k) * p else 0.0))
      }
    /** 同档 y 件和自己的 k 件打乱后取前 s 件，自己至少轮上一件的概率 */
    def lands(s: Int, y: Int, k: Int): Double =
      if s <= 0 then 0.0
      else if s > y then 1.0
      else 1 - (0 until s).map(i => (y - i).toDouble / (y + k - i)).product
    val indexed = rows.zipWithIndex
    indexed.map { case ((row, item, p), i) =>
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
