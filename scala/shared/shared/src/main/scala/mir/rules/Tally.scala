package mir.rules

import mir.tuning.Percent

/**
 * 出招打分用的几种量（#1861 类型化）：底层都是整数，用不透明类型分开，编译期就不能把百分数当血量、把价值当分传。
 *
 *   分（Score）= 价值（Worth）× 效果占对象血上限的多少（Share）
 *
 * 效果是血量（Hp）：伤害、回的血、挡掉的血，都先折成占那个对象血上限的多少（#1852，用户 12-09 17:51 定）再乘价值。
 */

/** 对象价值：百分数，100 = 一只普通的怪（bot-tactics.tsv worth* 键） */
opaque type Worth = Long
object Worth:
  def apply(pct: Int): Worth = pct.toLong
  val zero: Worth            = 0L
  extension (w: Worth)
    def pct: Long               = w
    def +(o: Worth): Worth      = w + o
    /** 这个价值的对象，效果占它血上限 share 值多少分 */
    def of(share: Share): Score = w * share / Percent.Whole

/** 血量：伤害、回的血、挡掉的血 */
opaque type Hp = Long
object Hp:
  def apply(n: Long): Hp = n
  val zero: Hp           = 0L
  extension (h: Hp)
    def value: Long           = h
    def +(o: Hp): Hp          = h + o
    def *(n: Int): Hp         = h * n
    /** 按 pct% 算（如治愈回的血 × healWorthPct%） */
    def pctOf(pct: Int): Hp   = h * pct / Percent.Whole
    def min(o: Hp): Hp        = math.min(h, o)
    def >=(o: Hp): Boolean    = h >= o
  given Ordering[Hp] = Ordering.Long

/**
 * 效果占对象血上限的多少，单位是百万分之一（血再厚也不会把小伤害约成 0）：打血厚的人 700 血不到 1%，给 800 血的战士回 90 血是 11%
 */
opaque type Share = Long
object Share:
  private def Million: Long = Percent.Whole.toLong * Percent.Whole * Percent.Whole

  /** hp 占血上限 maxHp 的多少 */
  def of(hp: Hp, maxHp: Int): Share = hp * Million / math.max(1, maxHp)

  /** 血上限的 pct%（补召「多一个满血的自己人 × summonWorthPct%」，#1861：以前写成把百分数当血量除以 100） */
  def percent(pct: Int): Share = pct * Million / Percent.Whole

  extension (s: Share) def millionths: Long = s

/** 一下（招 × 落点、站位）的分：越高越该放 */
opaque type Score = Long
object Score:
  def apply(n: Long): Score = n
  val zero: Score           = 0L
  extension (s: Score)
    def value: Long              = s
    def +(o: Score): Score       = s + o
    def -(o: Score): Score       = s - o
    def *(n: Long): Score        = s * n
    def /(n: Long): Score        = s / n
    def >(o: Score): Boolean     = s > o
    def >=(o: Score): Boolean    = s >= o
    def <(o: Score): Boolean     = s < o
  /** 一串分加起来 */
  def sum(xs: Iterable[Score]): Score = xs.foldLeft(0L)(_ + _)
  given Ordering[Score] = Ordering.Long
