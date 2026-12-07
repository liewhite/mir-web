package mir.rules

import mir.core.ItemName
import mir.data.{EquipPower, ItemDef}
import mir.model.ItemInstance
import mir.tuning.{CombatParams, Tuning}

/**
 * 麻痹戒指（#1570，用户 12-02 定「真麻、照原版几率」；原版 PlayObject.AttackSuccess）：身上戴着带「麻痹」本领的装备（物品表类别「戒指 麻痹」），
 * 近身砍中主目标、砍出伤害时 1/paralyzeRingOdds 的机会让对方麻痹 paralyzeRingMs（combat.tsv）。
 * 原版是 Random(对方毒物躲避 + 5) = 0；本服这里只按 1/paralyzeRingOdds 掷，毒物躲避由 Conditions.paralyze 另判（#1688，Rules.evadesPoison）。
 * 玩家、人机都一样；持久 0 的装备不算。
 */
object Paralysis:
  def odds: Int = Tuning.current.combat(CombatParams.paralyzeRingOdds)
  def ms: Int   = Tuning.current.combat(CombatParams.paralyzeRingMs)

  /** 身上戴着麻痹的装备 */
  def wears(worn: Iterable[ItemInstance], item: ItemName => Option[ItemDef]): Boolean =
    EquipPowers.wears(worn, item, EquipPower.Paralyze)

  /** 这一下麻不麻 */
  def strikes(using rng: Rng): Boolean = rng.random(odds) == 0
