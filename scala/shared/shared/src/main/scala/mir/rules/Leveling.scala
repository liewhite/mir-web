package mir.rules

import mir.core.Exp
import mir.tuning.{ExpTable, Tuning}

/** 等级与经验：当前等级和这一级攒了多少经验。 */
final case class Progress(level: Int, exp: Exp)

object Leveling:
  /**
   * 从 level 升到下一级要的经验：经验表 exp.tsv（#1651），没写的等级按下面最近一个写了的算。
   * 本服不设等级上限（用户 11-26 在 #1335 定）：最后一行以上都按最后一行，总有下一级。
   */
  def expToNext(level: Int): Exp = Tuning.current.exp.toNext(level)

  /**
   * 加经验，够了就连升：每升一级扣掉这一级要的经验（expToNext，没有满级）。
   * 返回新的等级经验，升了几级由调用方比较 level 得出（升级回满血等副作用归世界）。
   * 以前攒下的、或换表后要的变少了已经够的经验，下次得经验时一并按这个算连升。
   */
  def gain(from: Progress, amount: Exp): Progress =
    if amount.value <= 0 then from
    else climb(from.copy(exp = from.exp + amount), Tuning.current.exp)

  /** 累计总经验（#1859）：按 table 从 1 级升到 p.level 要的经验之和，加上这一级已攒的 */
  def total(p: Progress, table: ExpTable): Exp =
    (1 until p.level).foldLeft(p.exp)((sum, lv) => sum + table.toNext(lv))

  /**
   * 把一份进度按累计总经验从 from 表换到 to 表（#1859，46 级后改成逐级递增时全服换算一次）：
   * 总经验从 1 级起按 to 表一级级升上去，余下的是新等级里攒的经验。
   */
  def convert(p: Progress, from: ExpTable, to: ExpTable): Progress =
    climb(Progress(1, total(p, from)), to)

  /** 攒的经验够了就按 table 一级级升，扣掉每级要的 */
  @annotation.tailrec
  private def climb(p: Progress, table: ExpTable): Progress =
    val need = table.toNext(p.level)
    if p.exp >= need then climb(Progress(p.level + 1, p.exp - need), table) else p
