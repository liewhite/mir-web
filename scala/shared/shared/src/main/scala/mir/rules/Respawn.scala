package mir.rules

import mir.core.MonsterName
import mir.tuning.Tuning

/**
 * 刷新封顶（用户 11-30 在 #1471 定：应该是张表）：按怪的档位查表 tables/monster-tiers.tsv（名单 monster-ranks.tsv），
 * 数值和历史（boss 最长 2 小时 #1262 → boss 和精英怪都 30 分钟 #1471）写在表的备注里。
 * 刷怪表里比封顶慢的刷怪点改成封顶，本来更快的点不动；爆率按刷新变快的比例同比降（见 mir.tuning.TierRule）。
 * 普通怪（不在名单里）照刷怪表、爆率不打折。读的是现在生效的表：新排的补怪、新掉落用新值。
 */
object Respawn:
  /** 刷怪点实际的补怪间隔（分钟）：刷怪表的分钟数，按档位封顶 */
  def minutes(m: MonsterName, tableMinutes: Int): Int = Tuning.current.tierOf(m).respawnMinutes(tableMinutes)

  /** 刷怪点的爆率系数：实际间隔 ÷ 定爆率时的间隔（普通怪、刷怪表本来就够快的点为 1） */
  def dropScale(m: MonsterName, tableMinutes: Int): Double = Tuning.current.tierOf(m).dropScale(tableMinutes)
