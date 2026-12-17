package mir.rules

import mir.core.ItemName
import mir.data.{EquipPower, ItemDef}
import mir.model.ItemInstance

/**
 * 隐身（原版隐身戒指 Shape/AniCount 111 → m_boHideMode + STATE_TRANSPARENT 60000，ObjBase.pas RecalcAbilitys；#2089 用户 12-16 定照原版做）：
 * 身上戴着带「隐身」本领的装备（物品表类别「戒指 隐身」）就一直隐身，摘下就没了。
 * - 怪看不见（怪物表「看穿隐身」的照样看得见），同隐身术；人机是人、照样看得见（#1561）。
 *   和原版不同：原版每只怪刷出时按 CoolEye 百分数掷一次（沃玛教主、祖玛卫士等只有 1～10%），本服「看穿隐身」是是/否、一律看穿，
 *   所以沃玛往上作用有限（用户 12-17 #2105 定维持现状）。
 * - 原版状态时长 ≥60000 不倒数（ObjBase.pas 状态到期那段只减 <60000 的），出手、走路都不打破
 *   （走路现身只对隐身术 m_boTransparent，ObjBase.pas 1114）；本服隐身术出手现身（Combat.reveal）不碰戒指。
 * - 隐身只管怪找目标（原版 SearchTarget 看 m_boHideMode）：戴着去打怪，挨打的怪照样追着还手（原版 Struck → SetTargetCreat、
 *   IsProperTarget 不看隐身）；戴上时已经盯着你的怪也接着打（原版重算属性不清怪的目标）。
 * - 原版楔蛾（TGasMothMonster）找目标时 1/3 机会让它现身到下次重算属性，本服没做（隐身术也没做）。
 * 玩家、人机都看同一套；持久 0 的装备不算。
 */
object HideRing:
  /** 身上戴着、还有持久的隐身装备 */
  def wears(worn: Iterable[ItemInstance], item: ItemName => Option[ItemDef]): Boolean =
    EquipPowers.wears(worn, item, EquipPower.Hide)
