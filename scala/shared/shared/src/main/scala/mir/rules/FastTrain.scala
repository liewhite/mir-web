package mir.rules

import mir.core.ItemName
import mir.data.{EquipPower, ItemDef}
import mir.model.ItemInstance
import mir.tuning.{SkillParams, Tuning}

/**
 * 技巧（原版技巧项链 Shape/AniCount 120 → m_boFastTrain，ObjBase.pas RecalcAbilitys；TrainSkill 里 nTranPoint × 3；
 * #2090 用户 12-16 在 #2088 挑定照原版做）：身上戴着带「技巧」本领的装备（物品表类别「项链 技巧」），
 * 每次涨的熟练度乘 skills.tsv fastTrainMul。原版各种涨熟练度（剑术被动、烈火刺杀等每下 1 点、魔法）都走 TrainSkill，
 * 本服都走 Combat.train，一处乘。玩家、人机都一样；持久 0 的装备不算。
 */
object FastTrain:
  /** 戴着时熟练度乘几 */
  def mul: Int = Tuning.current.skills(SkillParams.fastTrainMul)

  /** 身上戴着、还有持久的技巧装备 */
  def wears(worn: Iterable[ItemInstance], item: ItemName => Option[ItemDef]): Boolean =
    EquipPowers.wears(worn, item, EquipPower.FastTrain)

  /** 这次实际涨几点 */
  def gain(amount: Int, worn: Iterable[ItemInstance], item: ItemName => Option[ItemDef]): Int =
    if wears(worn, item) then amount * mul else amount
