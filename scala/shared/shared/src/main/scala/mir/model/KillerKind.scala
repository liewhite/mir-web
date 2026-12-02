package mir.model

/**
 * 玩家死了，凶手是哪一类（#1573，死亡掉落表 tables/death-drop.tsv 每类一行）。label 是表里「凶手」列的写法。
 * 按打死他的最后一下的来源分（Justice.died 判）。
 */
enum KillerKind(val label: String):
  /** 别的真人玩家，或他的宝宝（主人不在这张图上的宝宝也算） */
  case Person extends KillerKind("玩家")
  /** 野怪 */
  case Monster extends KillerKind("怪")
  /** 守卫（卫士、弓箭守卫、带刀护卫等，monsters.tsv「守卫」列写了的） */
  case Guard extends KillerKind("守卫")
  /** 人机或人机的宝宝（#1440） */
  case Bot extends KillerKind("人机")
  /** 自己（自己的宝宝、自己的范围技能），或没有来源（下毒的人已走、来源不在图上） */
  case Oneself extends KillerKind("自己")
