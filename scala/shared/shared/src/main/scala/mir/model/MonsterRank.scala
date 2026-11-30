package mir.model

/**
 * 怪的档位（数据表没有这个标记，本服按怪名配在数值表 tables/monster-ranks.tsv，每档的规则在 tables/monster-tiers.tsv）。
 * 刷新封顶、爆率随刷新打折、boss 走路加快、高级装备保底都按档位查表；boss 另用于诱惑不收、boss 提示和日志。
 */
enum MonsterRank(val label: String):
  /** 没写进表的怪：照原版 */
  case Common extends MonsterRank("普通")
  /** 精英怪（#1471） */
  case Elite extends MonsterRank("精英")
  case Boss extends MonsterRank("boss")
