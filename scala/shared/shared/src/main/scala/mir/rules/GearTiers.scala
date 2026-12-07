package mir.rules

import mir.core.ItemName
import mir.data.{ItemDef, Requirement, Span}
import mir.model.{GearTier, Job, PickupFloor, PickupTiers}

/**
 * 哪件装备算沃玛 / 祖玛 / 赤月 / 雷霆 / 终极 / 星王装（#1301，星王 #1705；自动捡装备的档位滑条、「出现好装备」提示、图鉴、攻城人机用）。
 * 名单在数值表 tables/gear-tiers.tsv（#1452 迁入；怎么分档、例外和谁哪天定的写在表的说明和备注里），这里按名字查现在生效的那份。
 */
object GearTiers:
  /** 这件装备的档位，不入档为 None（表 gear-tiers.tsv） */
  def of(name: ItemName): Option[GearTier] = mir.tuning.Tuning.current.gearTiers(name)
  /** 现在入档的全部装备（表 gear-tiers.tsv） */
  def all: Map[ItemName, GearTier] = mir.tuning.Tuning.current.gearTiers.tiers

  /** 自动捡装备时这件过不过某一挡档位门槛。 */
  def passes(name: ItemName, floor: PickupFloor): Boolean = floor.admits(of(name))

  /**
   * 这件装备看矩阵里哪一行（#1485，用户 11-30 定按职业分行）：归哪个职业看哪行；谁都用得上的（幽灵手套、凤天魔甲）
   * 看自己职业那行——自己能穿，和 #1355 起「通用的照本职业档位捡」一致。
   */
  def floorFor(d: ItemDef, tiers: PickupTiers, me: Job): PickupFloor = tiers(jobOf(d).getOrElse(me))

  /**
   * 自动捡这件装备：过它所属职业那一行的档位（#1485）。之前（#1355，留言板 #26 道士在幻境捡了一包战神盔甲）
   * 是设了档位就一律不捡别的职业的，现在想这样把那一行设成「不捡」。
   */
  def picks(d: ItemDef, tiers: PickupTiers, me: Job): Boolean = passes(d.name, floorFor(d, tiers, me))

  /**
   * 装备归哪个职业（用户 11-26 定，留言板 #26），None 是谁都用得上：
   * - 穿戴要求是攻击/魔法/道术的，归战士/法师/道士（战神盔甲、恶魔长袍、生命项链）；
   * - 只要求等级的看加的属性（下限或上限有一个不为 0 就算加，和物品说明一致）：加道术不加魔法算道士（银蛇、龙纹剑、魔血戒指），
   *   加魔法不加道术算法师（魔杖、魔血项链），只加攻击算战士（天魔神甲、屠龙）；
   * - 魔法道术都加（凤天魔甲）或都不加（幽灵手套、记忆头盔）的谁都算。
   */
  def jobOf(d: ItemDef): Option[Job] =
    def adds(s: Span): Boolean = s.lo > 0 || s.hi > 0
    d.requirement match
      case Requirement.Dc(_) => Some(Job.Warrior)
      case Requirement.Mc(_) => Some(Job.Wizard)
      case Requirement.Sc(_) => Some(Job.Taoist)
      case Requirement.Level(_) =>
        (adds(d.effects.dc), adds(d.effects.mc), adds(d.effects.sc)) match
          case (_, false, true)     => Some(Job.Taoist)
          case (_, true, false)     => Some(Job.Wizard)
          case (true, false, false) => Some(Job.Warrior)
          case _                    => None

  /**
   * 地上出现这件要不要在聊天栏提示：入档且过它所属职业那一行的档位（「全部」入档的都提示，「不捡」不提示），返回它的档位。
   */
  def worthAnnouncing(d: ItemDef, tiers: PickupTiers, me: Job): Option[GearTier] =
    of(d.name).filter(t => floorFor(d, tiers, me).admits(Some(t)))
