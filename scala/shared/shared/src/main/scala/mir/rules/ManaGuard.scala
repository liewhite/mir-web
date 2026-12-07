package mir.rules

import mir.core.ItemName
import mir.data.{EquipPower, ItemDef}
import mir.model.ItemInstance
import mir.tuning.{CombatParams, Percent, Tuning}

/**
 * 护身（原版护身戒指 AniCount 118 → m_boMagicShield，ObjBase.pas DamageHealth；#1731 用户 12-07 定照原版做）：
 * 身上戴着带「护身」本领的装备（物品表类别「戒指 护身」），掉血前先扣蓝：这下的血量 × manaGuardMpPct% 折成蓝从蓝里扣，
 * 蓝够就一滴血不掉；不够就扣光蓝，没扣到的那部分蓝再 ÷ manaGuardMpPct% 折回血扣。所有掉血（挨打、毒发）都走这一步，在魔法盾减伤之后。
 * 玩家、人机都一样；持久 0 的装备不算。原版攻击方戴「防护身」（AniCount 143）时不生效，本服物品表没有这种装备，不做。
 */
object ManaGuard:
  /** 每掉 1 点血改扣多少点蓝（百分之几） */
  def mpPct: Int = Tuning.current.combat(CombatParams.manaGuardMpPct)

  /** 身上戴着护身的装备 */
  def wears(worn: Iterable[ItemInstance], item: ItemName => Option[ItemDef]): Boolean =
    EquipPowers.wears(worn, item, EquipPower.ManaGuard)

  /** 这下掉血分成扣蓝和实际掉血 */
  final case class Split(mp: Int, hp: Int)

  /** dmg 点伤害、现有 mp 点蓝时怎么扣（原版：round(伤害 × 1.5) 从蓝里扣，不够的部分 round(÷ 1.5) 扣血） */
  def split(dmg: Int, mp: Int): Split =
    if dmg <= 0 || mp <= 0 then Split(0, dmg)
    else
      val asMp = math.round(dmg.toDouble * mpPct / Percent.Whole).toInt
      if mp >= asMp then Split(asMp, 0)
      else Split(mp, math.round((asMp - mp).toDouble * Percent.Whole / mpPct).toInt)

/** 装备戴着就有的本领（物品表类别列装备位名后面写的，#1570）。 */
object EquipPowers:
  def of(d: ItemDef): Set[EquipPower] = d.kind match
    case mir.data.ItemKind.Equip(_, ps) => ps
    case _                              => Set.empty

  /** 身上有持久还没用完、带这个本领的装备 */
  def wears(worn: Iterable[ItemInstance], item: ItemName => Option[ItemDef], power: EquipPower): Boolean =
    worn.exists(it => it.dura > 0 && item(it.name).exists(d => of(d)(power)))
