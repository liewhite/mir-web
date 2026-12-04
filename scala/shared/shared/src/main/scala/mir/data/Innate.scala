package mir.data

/**
 * 不靠装备、本人自带的属性（#1663：人机按档配在 bot-stats.tsv，真人没有）：血量、魔法值上限另加，
 * 其余（防御、攻击、准确、敏捷、攻速、魔法躲避……）和多穿一件看不见的装备一样，跟身上装备一起汇总（Rules.computeStats）。
 */
final case class Innate(hp: Int = 0, mp: Int = 0, gear: ItemEffects = ItemEffects.none):
  def ++(o: Innate): Innate = Innate(hp + o.hp, mp + o.mp, gear ++ o.gear)

object Innate:
  val none: Innate = Innate()
