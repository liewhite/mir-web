package mir.model

/** 图鉴一栏列哪些怪（bestiary.tsv 的「列哪些怪」，mir.rules.Bestiary 照它挑） */
enum MonsterPick:
  case All
  /** 只列 boss（城外野地里只有 boss 够格，如封魔谷的千年树妖） */
  case Bosses
