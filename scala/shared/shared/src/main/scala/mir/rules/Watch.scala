package mir.rules

import mir.core.MonsterName

/**
 * 服务端要盯的怪：boss 现状报告（mir176ctl bosses / deploy/jvm/bosses.sh）和刷出、死亡日志（bosses.sh log）列哪些怪。
 * 只管「看得到」，不改规则：爆率、刷新、走路都写在数值表里（drops.tsv、spawns.tsv、monsters.tsv），不看这个名单。
 */
object Watch:
  /**
   * boss，或数值表 monsters.tsv 「boss报告」写了「是」的怪（#1535；现在是虎卫、鹰卫，用户 11-28 在 #1404 提）。
   * 按名字精确认，带数字后缀的变体要单写。
   */
  def apply(m: MonsterName): Boolean = Rates.bosses(m) || mir.tuning.Tuning.current.monsters.flagged(mir.tuning.MonsterFlag.Watched)(m)
