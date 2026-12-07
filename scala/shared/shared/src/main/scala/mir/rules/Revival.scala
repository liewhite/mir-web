package mir.rules

import mir.core.{ItemName, Millis}
import mir.data.{EquipPower, ItemDef}
import mir.model.{EquipSlot, ItemInstance}
import mir.tuning.{CombatParams, Tuning}

/**
 * 复活（原版复活戒指 Shape/AniCount 114 → m_boRevival，ObjBase.pas Run 2309 行、ItemDamageRevivalRing 2190 行；#1735 用户 12-07 定照原版做）：
 * 身上戴着带「复活」本领的装备（物品表类别「戒指 复活」），血掉到 0 时，离上次复活超过 revivalRingCooldownMs 就不死、血回满，
 * 身上每件带复活的装备各扣 revivalRingDuraMilli 持久。玩家、人机都一样；持久 0 的装备不算。
 * 和原版不同：原版持久扣到 0 戒指消失，本服照别的装备「持久 0 留着、不生效、能修」（ItemEffects、Paralysis、ManaGuard 同一套）。
 * 原版打死你的人戴「防复活」（AniCount 144）时不生效，本服物品表没有这种装备，不做。冷却不存档（原版 m_dwRevivalTick 也不存），换图带着。
 */
object Revival:
  /** 两次复活至少隔多久（毫秒） */
  def cooldownMs: Int = Tuning.current.combat(CombatParams.revivalRingCooldownMs)

  /** 每次复活每件扣多少持久（千分之一点） */
  def duraMilli: Int = Tuning.current.combat(CombatParams.revivalRingDuraMilli)

  /** 身上戴着、还有持久的复活装备（装备位和那件） */
  def worn(worn: Iterable[(EquipSlot, ItemInstance)], item: ItemName => Option[ItemDef]): List[(EquipSlot, ItemInstance)] =
    worn.filter((_, it) => EquipPowers.wears(List(it), item, EquipPower.Revive)).toList

  /** 冷却过了没有（上次复活在 last，没复活过算过了） */
  def ready(last: Option[Millis], now: Millis): Boolean = last.forall(t => now - t > cooldownMs)

  /** 复活一次后这件的样子 */
  def charged(it: ItemInstance): ItemInstance = it.copy(dura = math.max(0, it.dura - duraMilli))
