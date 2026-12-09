package mir.data

/**
 * NPC 外观（npcs.tsv「外观」列）→ npc 图库里的起始帧（原版客户端 GetNpcOffset）。
 * 原版只认 0～MaxAppearance，别的号原版画成第 0 个；表里写了认不得的号由 NpcTable 报错（#1832）。
 */
object NpcLook:
  /** 原版认得的最大外观号 */
  val MaxAppearance: Int = 52

  /** 外观号认得就给起始帧 */
  def offset(appr: Int): Option[Int] = Option.when(appr >= 0 && appr <= MaxAppearance)(appr match
    case a if a <= 22                         => a * 60
    case 23                                   => 1380
    case 24 | 25                              => (appr - 24) * 60 + 1470
    case 27 | 32                              => (appr - 26) * 60 + 1620 - 30
    case a if a == 26 || (a >= 28 && a <= 41) => (a - 26) * 60 + 1620
    case 42 | 43                              => 2580
    case a if a >= 44 && a <= 47              => 2640
    case a if a >= 48 && a <= 50              => (a - 48) * 60 + 2700
    case 51                                   => 2880
    case _                                    => 2960
  )
