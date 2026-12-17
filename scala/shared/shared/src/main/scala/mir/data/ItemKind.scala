package mir.data

import mir.core.ItemName
import mir.model.*

/** 卷轴的作用（物品表「类别」列的「卷轴 …」）。 */
enum ScrollEffect:
  /** 地牢逃脱卷 */
  case Escape
  /** 随机传送卷 */
  case Random
  /** 回城卷 */
  case Town
  /** 祝福油：给手上的武器加幸运（BlessOil） */
  case Bless
  /** 超级祝福油（本服加，试炼房终极档的奖励，#1515）：必加 1 点幸运、不会被诅咒（BlessOil.surely） */
  case SuperBless
  /** 修复油（Normal）、战神油（Special）：修手上武器的持久（Repair.oiled，#1412） */
  case WeaponRepair(kind: RepairKind)
  case Other

/**
 * 物品的用途：物品表（tables/items.tsv）「类别」列直接写的（#1541，之前按原版 StdMode/Shape 的数字解码），解析见 mir.tuning.ItemTable。
 */
enum ItemKind:
  /** 药：instant 为真的一次回满（太阳水），否则分几次慢慢回 */
  case Potion(hp: Int, mp: Int, instant: Boolean)
  case Scroll(effect: ScrollEffect)
  /** 技能书：职业（不限职业为空）、学习等级 */
  case Book(job: Option[Job], level: Int)
  /** 捆装：拆成 count 个 content（几个写在物品表的类别里，#1582） */
  case Bundle(content: ItemName, count: Int)
  /** 能穿戴的装备：能放哪些装备位，powers 是戴着就有的本领（麻痹戒指，#1570） */
  case Equip(slots: List[EquipSlot], powers: Set[EquipPower] = Set.empty)
  /** 护身符（poison 为空）、灰色药粉（绿毒）、黄色药粉（红毒）：可戴左手镯位，放包裹里也能用（#1202） */
  case Amulet(poison: Option[PoisonKind])
  /** 双击得 exp 经验（火龙珠，#1570） */
  case ExpOrb(exp: Long)
  /** 矿石、虫子、草药、龙魂等；stacking 是物品表类别后面写没写「可叠」（#2011） */
  case Material(stacking: Stacking)
  /** 肉、号角、头像等；stacking 同上 */
  case Other(stacking: Stacking)

/**
 * 材料、其他类叠不叠（物品表「类别」后面的「可叠」，#2011）。可叠的每件都一样（持久要空着），同名并成一格；
 * 不可叠的每件各占一格（矿石每块纯度不同）。
 */
enum Stacking:
  case Single, Pile

/** 装备戴着就有的本领（物品表「类别」列装备位名后面写的，#1570）。 */
enum EquipPower(val label: String):
  /** 麻痹（原版麻痹戒指 RING_MAKESTONE_ITEM）：近身砍中有机会让对方麻痹，几率和秒数在 combat.tsv（mir.rules.Paralysis） */
  case Paralyze extends EquipPower("麻痹")
  /** 护身（原版护身戒指 AniCount 118）：掉血先折成蓝扣，倍数在 combat.tsv（mir.rules.ManaGuard，#1731） */
  case ManaGuard extends EquipPower("护身")
  /** 复活（原版复活戒指 Shape 114）：血掉到 0 时满血站起，冷却和扣持久在 combat.tsv（mir.rules.Revival，#1735） */
  case Revive extends EquipPower("复活")
  /** 传送（原版传送戒指 Shape/AniCount 112 → m_boTeleport）：本图点哪传到哪，冷却在 combat.tsv（mir.rules.PositionMove，#1975） */
  case Teleport extends EquipPower("传送")
  /** 隐身（原版隐身戒指 Shape/AniCount 111 → m_boHideMode）：戴着一直隐身，怪看不见（mir.rules.HideRing，#2089） */
  case Hide extends EquipPower("隐身")
  /** 技巧（原版技巧项链 Shape/AniCount 120 → m_boFastTrain）：戴着技能熟练度涨得快，倍数在 skills.tsv（mir.rules.FastTrain，#2090） */
  case FastTrain extends EquipPower("技巧")
  /** 魔血（原版魔血套 Shape 133/134/135 → m_nMoXieSuite）：魔法上限挪到血上限，件数和齐套的量在 combat.tsv（mir.rules.BloodSuits，#2091） */
  case ManaToHealth extends EquipPower("魔血")
  /** 虹魔（原版虹魔套 Shape 136/137/138 → m_nHongMoSuite）：近身砍中吸血，齐套加准确，数在 combat.tsv（mir.rules.BloodSuits，#2091） */
  case SuckHealth extends EquipPower("虹魔")
  /** 探测（原版探测项链 Shape/AniCount 121 → m_boProbeNecklace）：查某个在线玩家在哪张图哪一格，冷却在 combat.tsv（mir.rules.Probe，#2092） */
  case Probe extends EquipPower("探测")

object ItemKind:
  /** 能放哪些装备位（不能穿戴的为空）。 */
  def slots(k: ItemKind): List[EquipSlot] = k match
    case Equip(s, _) => s
    case Amulet(_) => List(EquipSlot.BraceletL)
    case _         => Nil

  /**
   * 同名叠成一格、不设上限（用户 #1159 定，原版不叠）：药、卷轴、技能书、捆装药；护身符和药粉按「次」叠（#1213，见 Charges）。
   * 装备（每件持久不同）不叠；材料和其他看物品表写没写「可叠」（#2011：龙魂可叠，矿石纯度不同不叠）。
   */
  def stacks(k: ItemKind): Boolean = k match
    case Potion(_, _, _) | Scroll(_) | Book(_, _) | Bundle(_, _) | Amulet(_) | ExpOrb(_) => true
    case Material(s) => s == Stacking.Pile
    case Other(s)    => s == Stacking.Pile
    case Equip(_, _) => false

  def stacks(d: ItemDef): Boolean = stacks(d.kind)

  /** 能放快捷栏：药和卷轴。 */
  def beltable(k: ItemKind): Boolean = k match
    case Potion(_, _, _) | Scroll(_) => true
    case _                           => false

  /** 肉（原版 StdMode 40）：类别归「其他」，自动捡物时和矿石、材料算一类。 */
  private val MeatMode = 40

  /** 自动捡物的分类（#1178）。 */
  def pickupKind(d: ItemDef): PickupKind = d.kind match
    case Potion(_, _, _) | Bundle(_, _) => PickupKind.Potion
    case Equip(_, _)                  => PickupKind.Equip
    case Book(_, _)                   => PickupKind.Book
    case Amulet(_)                    => PickupKind.Amulet
    case Scroll(_)                    => PickupKind.Scroll
    case Material(_)                  => PickupKind.Material
    case ExpOrb(_)                    => PickupKind.Other
    case Other(_) if d.mode == MeatMode => PickupKind.Material
    case Other(_)                     => PickupKind.Other

/** 穿戴要求（物品表「要求」列）：要多少等级、攻击上限、魔法上限或道术上限。 */
enum Requirement(val label: String):
  case Level(value: Int) extends Requirement("等级")
  case Dc(value: Int)    extends Requirement("攻击上限")
  case Mc(value: Int)    extends Requirement("魔法上限")
  case Sc(value: Int)    extends Requirement("道术上限")

  def value: Int

/** 男装/女装：StdMode 10 男、11 女，其余不限。 */
def dressSex(d: ItemDef): Option[Sex] = d.mode match
  case 10 => Some(Sex.Male)
  case 11 => Some(Sex.Female)
  case _  => None
