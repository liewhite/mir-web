package mir.rules

import mir.core.MonsterName

/**
 * 服务端要盯的怪：boss 现状报告（mir176ctl bosses / deploy/jvm/bosses.sh）和刷出、死亡日志（bosses.sh log）列哪些怪。
 * 只管「看得到」，不改规则：爆率保底、刷新上限、走路加快等只看数值表里的档位（tables/monster-ranks.tsv）。
 */
object Watch:
  /**
   * 不是 boss 但也要盯的怪（用户 11-28 在 #1404 提）：虎卫（虎卫堂，法师诱惑抢手）、鹰卫（丛林迷宫，#1403 起固定刷点）。
   * 想再加别的怪往这里补；要让它按 boss 算爆率、刷新则在 tables/monster-ranks.tsv 把它写成 boss。
   */
  val extra: Set[MonsterName] = Set("虎卫", "鹰卫").map(MonsterName(_))

  /** boss 或 extra 里的怪 */
  def apply(m: MonsterName): Boolean = Rates.bosses(m) || extra(m)
