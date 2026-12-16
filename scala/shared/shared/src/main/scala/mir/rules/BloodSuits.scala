package mir.rules

import mir.core.ItemName
import mir.data.{EquipPower, ItemDef}
import mir.model.{EquipSlot, ItemInstance}
import mir.tuning.{CombatParams, Percent, Tuning}

/**
 * 魔血套、虹魔套（#2091，用户 12-16 在 #2088 挑定照原版做；原版 ObjBase.pas RecalcAbilitys 1848–1934、2047，AttackSuccess 6260；
 * C# PlayObject.cs 同）：物品表类别带「魔血」「虹魔」本领的项链、戒指、手镯。
 * - 魔血：每件把 manaToHealthPiece 点魔法上限挪到血上限，项链、戒指、手镯三件齐再挪 manaToHealthSet；挪的量不超过 魔法上限 − 1
 *   （原版 AniCount 25、齐套 +50，m_nMoXieSuite）。
 * - 虹魔：每件 suckHealthPiecePct%，近身砍中主目标、砍出伤害后回 伤害 × 合计% 的血（取整，不足 suckHealthMin 点不回；原版 AniCount 5，
 *   m_nHongMoSuite）；三件齐准确 + suckHealthSetHit（原版 m_AddAbil.wHitPoint + 2）。
 * 两只戒指、两只手镯都戴就各算一件（原版按每个装备位累加）。数都在 combat.tsv。玩家、人机都一样；持久 0 的装备不算。
 * 原版 1.76 数据表里魔血手镯的 Shape 写成了戒指的 133，Delphi 服务端因此认不出手镯、凑不齐套；C# 服务端特意认了（PlayObject.cs
 * 「Existing bracelet data also uses shape 133」），本服按类别写本领，手镯照样算。
 */
object BloodSuits:
  /** 原版的「三件齐」：项链、戒指、手镯各戴一件（boMoXieSuite[0..2]、boHongMoSuite1..3） */
  val SetParts: List[Set[EquipSlot]] =
    List(Set(EquipSlot.Necklace), Set(EquipSlot.RingL, EquipSlot.RingR), Set(EquipSlot.BraceletL, EquipSlot.BraceletR))

  def manaPiece: Int  = Tuning.current.combat(CombatParams.manaToHealthPiece)
  def manaSet: Int    = Tuning.current.combat(CombatParams.manaToHealthSet)
  def suckPct: Int    = Tuning.current.combat(CombatParams.suckHealthPiecePct)
  def suckMin: Int    = Tuning.current.combat(CombatParams.suckHealthMin)
  def suckSetHit: Int = Tuning.current.combat(CombatParams.suckHealthSetHit)

  private def has(it: ItemInstance, item: ItemName => Option[ItemDef], power: EquipPower): Boolean =
    EquipPowers.wears(List(it), item, power)

  /** 身上带这个本领、还有持久的件数 */
  def pieces(worn: collection.Map[EquipSlot, ItemInstance], item: ItemName => Option[ItemDef], power: EquipPower): Int =
    worn.values.count(has(_, item, power))

  /** 项链、戒指、手镯都戴着带这个本领的 */
  def complete(worn: collection.Map[EquipSlot, ItemInstance], item: ItemName => Option[ItemDef], power: EquipPower): Boolean =
    SetParts.forall(slots => worn.exists((s, it) => slots(s) && has(it, item, power)))

  /** 魔血一共要挪多少点（还没按魔法上限截） */
  def manaShift(worn: collection.Map[EquipSlot, ItemInstance], item: ItemName => Option[ItemDef]): Int =
    pieces(worn, item, EquipPower.ManaToHealth) * manaPiece +
      (if complete(worn, item, EquipPower.ManaToHealth) then manaSet else 0)

  /** 虹魔吸血合计百分之几 */
  def suckPctOf(worn: collection.Map[EquipSlot, ItemInstance], item: ItemName => Option[ItemDef]): Int =
    pieces(worn, item, EquipPower.SuckHealth) * suckPct

  /** 砍出 damage 点伤害回多少血：damage × pct%，取整，不足 suckHealthMin 不回 */
  def suck(damage: Int, pct: Int): Int =
    val n = (damage.toLong * pct / Percent.Whole).toInt
    if n >= suckMin then n else 0

  /** 重算属性的最后一步：魔血把魔法上限挪到血上限（不超过魔法上限 − 1），虹魔齐套加准确 */
  def adjust(s: Stats, worn: collection.Map[EquipSlot, ItemInstance], item: ItemName => Option[ItemDef]): Stats =
    val moved = math.max(0, math.min(manaShift(worn, item), s.maxMp - 1))
    val hit   = if complete(worn, item, EquipPower.SuckHealth) then suckSetHit else 0
    s.copy(maxHp = s.maxHp + moved, maxMp = s.maxMp - moved, hit = s.hit + hit)
