package mir.rules

import mir.core.Exp

/** 等级与经验：当前等级和这一级攒了多少经验。 */
final case class Progress(level: Int, exp: Exp)

object Leveling:
  /**
   * 从 level 升到下一级要的经验：经验表 exp.tsv（#1651），没写的等级按下面最近一个写了的算。
   * 本服不设等级上限（用户 11-26 在 #1335 定）：最后一行以上都按最后一行，总有下一级。
   */
  def expToNext(level: Int): Exp = mir.tuning.Tuning.current.exp.toNext(level)

  /**
   * 加经验，够了就连升：每升一级扣掉这一级要的经验（expToNext，没有满级）。
   * 返回新的等级经验，升了几级由调用方比较 level 得出（升级回满血等副作用归世界）。
   * 以前攒下的、或换表后要的变少了已经够的经验，下次得经验时一并按这个算连升。
   */
  def gain(from: Progress, amount: Exp): Progress =
    if amount.value <= 0 then from
    else
      @annotation.tailrec
      def loop(p: Progress): Progress =
        val need = expToNext(p.level)
        if p.exp >= need then loop(Progress(p.level + 1, p.exp - need)) else p
      loop(from.copy(exp = from.exp + amount))
