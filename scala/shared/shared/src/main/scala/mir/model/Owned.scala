package mir.model

import mir.core.*
import mir.data.ItemDef
import zio.json.*
import zio.json.ast.Json

/**
 * 一件具体的物品。dura：当前持久（药品、卷轴为 1；符和毒是剩余次数×100）。
 * count：一格里叠了几个（#1159）——可叠的消耗品（ItemKind.stacks）同名并成一叠，其他永远是 1；
 * 存档里没有这个字段时按 1。
 */
final case class ItemInstance(uid: ItemUid, name: ItemName, dura: Int, duraMax: Int, count: Int = 1, bonus: Option[ItemBonus] = None):
  /** 带极品附加属性（#1191；只加了持久的不算，原版也不算）。 */
  def special: Boolean = bonus.isDefined

object ItemInstance:
  given JsonCodec[ItemInstance] = DeriveJsonCodec.gen

  def fresh(uid: ItemUid, d: ItemDef): ItemInstance = ItemInstance(uid, d.name, d.dura, d.dura)

/**
 * 极品附加属性（#1191，原版 UserItem.Desc 按含义拆开）。怪物爆出的装备照原版随机生成（规则见 mir.rules.RandomUpgrade），
 * 加在物品表数值的上限上，怎么起作用仍由 ItemEffects 按 StdMode 解读。全为 0 的不存（ItemInstance.bonus 为 None）。
 * 字段名进存档，改名要兼顾旧存档。
 */
enum ItemBonus:
  /**
   * 武器：攻击/魔法/道术上限、准确、攻击速度（可为负：原版 2/3 的攻速附加是减速）、强度（砍怪时少磨持久），
   * 以及祝福油加的幸运、被诅咒的诅咒（原版 btValue[3]、btValue[4]，见 BlessOil）。
   */
  case Weapon(dc: Int = 0, mc: Int = 0, sc: Int = 0, hit: Int = 0, attackSpeed: Int = 0, strength: Int = 0, luck: Int = 0, curse: Int = 0)
  /**
   * 衣服、头盔、项链、戒指、手镯：加在物品表 AC、MAC、DC、MC、SC 的上限上。
   * AC、MAC 两栏的含义随部位变（衣服头盔是防御魔防，有的项链是准确敏捷、有的是幸运等），由 ItemEffects 解读。
   */
  case Gear(ac: Int = 0, mac: Int = 0, dc: Int = 0, mc: Int = 0, sc: Int = 0)

  /**
   * 比同名普通件高几点（#1628 小极品用）：各项附加属性点数相加。武器算攻击、魔法、道术、准确、攻速（减速是负数，扣分），
   * 强度只管少磨持久、祝福油的幸运诅咒不是爆出来的，都不算；防具首饰五栏都算。
   */
  def points: Int = this match
    case w: Weapon => w.dc + w.mc + w.sc + w.hit + w.attackSpeed
    case g: Gear   => g.ac + g.mac + g.dc + g.mc + g.sc

object ItemBonus:
  given JsonCodec[ItemBonus] = DeriveJsonCodec.gen

/** 包裹 40 格（原版 8x5）、快捷栏 6 格、每个账号 2 个角色（原版选人界面两个位）：都跟界面上的格子绑在一起，不进表。 */
object Capacity:
  val bag: Int  = 40
  val belt: Int = 6
  /** 每个账号几个角色：服务端建角色的上限和选人界面的格位共用这一个数（#1582） */
  val characters: Int = 2

/** 玩家身上放物品的位置：包裹第几格、快捷栏第几格、装备位。 */
enum ItemPlace:
  case Bag(index: Int)
  case Belt(index: Int)
  case Worn(slot: EquipSlot)

object ItemPlace:
  given JsonCodec[ItemPlace] = DeriveJsonCodec.gen

/** 学会的技能：等级 0..3、熟练度、快捷键（1-8 对应 F1-F8，None 未设）。 */
final case class LearnedSkill(id: SkillId, level: Int, train: Int, key: Option[Int])

object LearnedSkill:
  given JsonCodec[LearnedSkill] = DeriveJsonCodec.gen

/**
 * 挂在角色上（换设备还在）的便利功能（原版要靠外挂，用户 #1137 要求做成开关）：挂机类由客户端 mir.auto.Pilot 执行（#1483），
 * 服务端只存（只有「身边两只以上怪自动半月」在服务端出刀时用，Combat）。
 * 只影响画面和声音的开关（血条、名字、音效）留在客户端本地，不在这里。
 */
final case class CharSettings(
    /** 自动捡附近的物品（总开关） */
    autoPickup: Boolean = true,
    /** 自动捡哪几类（#1178；存档里没有这个字段时全捡） */
    pickupKinds: Set[PickupKind] = PickupKind.values.toSet,
    /**
     * 小极品（#1628，用户 12-03 加，默认开；存档里没有这个字段时按开）：地上装备的极品附加合计达到 auto.tsv 的 smallSpecialMinPoints
     * 就在聊天栏提示；开着自动捡总开关时不管档位、不管勾没勾「装备」都捡（见 mir.rules.AutoRules.smallSpecial）。
     */
    smallSpecial: Boolean = true,
    /**
     * 自动捡装备的最低档位，按装备归哪个职业各一挡（#1485，用户 11-30 定做成「职业 × 档位」矩阵；#1301 起是不分职业的一条滑条，
     * 默认赤月）：只捡这一档及以上的装备（档位、装备归哪个职业见 mir.rules.GearTiers），别的种类不受影响。
     * 也是「出现好装备」聊天提示的门槛。
     * 旧存档的单条滑条（pickupTier）只能在知道职业时升级，见 CharacterData 的解码；#1301 之前连它都没有的见 CharSettings.legacy。
     */
    pickupTiers: PickupTiers = PickupTiers(),
    /** 血量低于这个百分比自动喝普通红药（金创药，慢慢回；0 关闭）。#1482 起只喝普通药，太阳水类归下面的救急档 */
    autoHpPercent: Int = 40,
    /**
     * 救急档（#1482，用户 11-30 定分两档）：血量低于这个百分比喝一口回的救急药（太阳水、万年雪霜、疗伤药，挑回得最多的；0 关闭）。
     * 旧存档没有这个字段，取默认 20，原来的阈值留在 autoHpPercent 当红药档。
     */
    rescueHpPercent: Int = 20,
    /** 血少自动随机（用户 11-30 #1482）：喝完药血还低于这个百分比就用随机传送卷飞走（安全区不飞；默认 0 关闭） */
    fleeHpPercent: Int = 0,
    /** 蓝量低于这个百分比自动喝蓝（0 关闭） */
    autoMpPercent: Int = 20,
    /** 点一下怪就一直打到它死 */
    stickyAttack: Boolean = true,
    /** 被怪打时自动还手 */
    autoFightBack: Boolean = true,
    /** 自动打怪（#1307，默认关）：闲着时自己去打附近的野怪（不抢别人正在打的） */
    autoHunt: Boolean = false,
    /** 自动随机（#1350，默认关，要同时开着自动打怪）：附近没怪可打就用随机传送卷飞走，飞到有怪的地方就停下来打 */
    autoRandom: Boolean = false,
    /**
     * 自动打怪先捡东西（#1354，默认关 = #1337 的先打怪）：开着时闲下来先捡附近该捡的再找下一只怪；被打还手仍然最先。
     * 只在自动捡、自动打怪都开着时有区别。
     */
    pickupFirst: Boolean = false,
    /** 持续施法（#1308，默认关）：对怪放了攻击技能就接着一直放到它死；开着自动打怪时也用技能打（法师、道士） */
    sustainCast: Boolean = false,
    /** 战士：烈火好了就自动开 */
    autoFireSword: Boolean = true,
    /** 战士：半月关着时，身边有 2 只以上怪就这一刀自动用半月弯刀（#1273） */
    smartWideHit: Boolean = true,
    /** 战士：自动站到隔一格的位置用刺杀 */
    autoLongHitPosition: Boolean = false,
    /** 法师：魔法盾没开着（或到期了）就自动开 */
    autoMagicShield: Boolean = false,
    /** 道士：骷髅不满 SpellRules.SummonsEach 只就自动召唤（要学会召唤骷髅、带护身符） */
    autoSummonSkeleton: Boolean = false,
    /** 道士：神兽不满 SpellRules.SummonsEach 只就自动召唤 */
    autoSummonShinsu: Boolean = false,
    /** 道士（#1307）：自己、队友、宝宝血低了自动放治愈术 */
    autoHeal: Boolean = false,
    /** 道士（#1367/#1370，留言板 #48，用户 11-27 定默认关）：自动治愈术也治宝宝（自己和队友的）；关着只治自己和队友。手动放不受影响 */
    autoHealPets: Boolean = false,
    /** 道士（#1307）：神圣战甲术效果没了就自动补 */
    autoHolyArmor: Boolean = false,
    /** 道士（#1307）：幽灵盾效果没了就自动补 */
    autoSoulShield: Boolean = false,
    /** 道士（#1307）：安全区外隐身没了就自动补（出手后等一会儿） */
    autoInvisible: Boolean = false,
    /** 道士（#1308）：打怪时目标缺绿毒或红毒就自动放施毒术补上 */
    autoPoison: Boolean = false
)

object CharSettings:
  private val derived: JsonCodec[CharSettings] = DeriveJsonCodec.gen

  /**
   * #1301 之前的旧存档（没有 pickupTier 字段）读进来时的一次性升级（用户 11-25 定：更新后所有玩家默认打开自动捡装备、
   * 档位拉到赤月，玩家自己能关）：打开自动捡总开关、勾上「装备」，档位取默认的赤月。存回去就带上字段，不会再升。
   */
  def legacy(s: CharSettings): CharSettings =
    s.copy(autoPickup = true, pickupKinds = s.pickupKinds + PickupKind.Equip, pickupTiers = PickupTiers())

  /** #1301–#1485 的旧存档里不分职业的那条档位滑条（字段名），升级见 [[upgradeTier]] */
  val OldTierField = "pickupTier"
  private val TiersField = "pickupTiers"

  given JsonCodec[CharSettings] = JsonCodec(
    derived.encoder,
    JsonDecoder[Json.Obj].mapOrFail { o =>
      derived.decoder.fromJsonAST(o).map(s => if o.contains(TiersField) || o.contains(OldTierField) then s else legacy(s))
    }
  )

  /**
   * #1485 之前的存档（设置里只有一条不分职业的 pickupTier、没有 pickupTiers）读进来时的一次性升级（用户 11-30 定）：
   * 原来的档位用在角色本职业那一行，另外两个职业取默认的赤月及以上。要知道职业，所以由 CharacterData 的解码调；存回去就是新字段。
   */
  def upgradeTier(settings: Json.Obj, job: Job): Either[String, Option[PickupTiers]] =
    if settings.contains(TiersField) then Right(None)
    else
      settings.get(OldTierField) match
        case Some(old) => old.as[PickupFloor].map(f => Some(PickupTiers().updated(job, f)))
        case None      => Right(None)

/**
 * 角色的社交偏好（#1220 起）：归服务端的 mir.social 管（跨地图），进存档但世界不碰它——
 * 服务端存档时把社交那边的当前值填进 CharacterData。存档里没有这个字段时按默认。
 */
final case class SocialPrefs(
    /** 允许别人拉我进组（原版 m_boAllowGroup，默认关） */
    allowGroup: Boolean = false,
    /** 好友名单（#1221，角色名，按加入先后；单向，不用对方同意） */
    friends: List[String] = Nil
)

object SocialPrefs:
  given JsonCodec[SocialPrefs] = DeriveJsonCodec.gen

/**
 * 自动捡物的分类（#1178，设置里逐类勾选）。物品归哪类由 mir.data.ItemKind.pickupKind 按 StdMode 定。
 * 名字进存档（CharSettings.pickupKinds），改名要兼顾旧存档。
 */
enum PickupKind(val label: String):
  case Gold     extends PickupKind("金币")
  case Potion   extends PickupKind("药品")
  case Equip    extends PickupKind("装备")
  case Book     extends PickupKind("书")
  case Material extends PickupKind("肉矿石")
  case Amulet   extends PickupKind("符毒")
  case Scroll   extends PickupKind("卷轴")
  case Other    extends PickupKind("其他")

object PickupKind:
  given JsonCodec[PickupKind] = EnumCodec.byName(values, _.toString)

/**
 * 装备档位（#1301）：玩家口中的「沃玛装 / 祖玛装 / 赤月装」，#1312 加 1.80 的雷霆系列和终极系列，按出处从低到高（声明顺序就是高低）。
 * 哪件归哪档见 mir.rules.GearTiers。名字进存档（CharSettings.pickupTier），改名要兼顾旧存档。
 */
enum GearTier(val label: String):
  case Woma    extends GearTier("沃玛")
  case Zuma    extends GearTier("祖玛")
  case Redmoon extends GearTier("赤月")
  case Thunder extends GearTier("雷霆")
  case Ultimate extends GearTier("终极")

  def atLeast(floor: GearTier): Boolean = ordinal >= floor.ordinal

  /** 高一档（终极没有） */
  def next: Option[GearTier] = GearTier.values.lift(ordinal + 1)

object GearTier:
  given JsonCodec[GearTier] = EnumCodec.byName(values, _.toString)

/**
 * 自动捡装备滑条的一挡（#1301）：最左「全部」，往右沃玛、祖玛、赤月、雷霆、终极（该档及以上），最右「不捡」（#1485：
 * 改成按职业分行后，想照旧不捡别的职业装备的选它）。名字进存档（CharSettings.pickupTiers），改名要兼顾旧存档。
 */
enum PickupFloor(val label: String, gate: Option[GearTier] => Boolean):
  case All      extends PickupFloor("全部", _ => true)
  case Woma     extends PickupFloor(GearTier.Woma.label, _.exists(_.atLeast(GearTier.Woma)))
  case Zuma     extends PickupFloor(GearTier.Zuma.label, _.exists(_.atLeast(GearTier.Zuma)))
  case Redmoon  extends PickupFloor(GearTier.Redmoon.label, _.exists(_.atLeast(GearTier.Redmoon)))
  case Thunder  extends PickupFloor(GearTier.Thunder.label, _.exists(_.atLeast(GearTier.Thunder)))
  case Ultimate extends PickupFloor(GearTier.Ultimate.label, _.exists(_.atLeast(GearTier.Ultimate)))
  case Off      extends PickupFloor("不捡", _ => false)

  /** 档位为 tier（不入档为 None）的装备过不过这一挡 */
  def admits(tier: Option[GearTier]): Boolean = gate(tier)

object PickupFloor:
  given JsonCodec[PickupFloor] = EnumCodec.byName(values, _.toString)

/** 自动捡装备的「职业 × 档位」矩阵（#1485）：装备归哪个职业就看哪一行（不分职业的装备看自己职业那行，见 mir.rules.GearTiers.floorFor）。 */
final case class PickupTiers(
    warrior: PickupFloor = PickupFloor.Redmoon,
    wizard: PickupFloor = PickupFloor.Redmoon,
    taoist: PickupFloor = PickupFloor.Redmoon
):
  def apply(job: Job): PickupFloor = job match
    case Job.Warrior => warrior
    case Job.Wizard  => wizard
    case Job.Taoist  => taoist

  def updated(job: Job, f: PickupFloor): PickupTiers = job match
    case Job.Warrior => copy(warrior = f)
    case Job.Wizard  => copy(wizard = f)
    case Job.Taoist  => copy(taoist = f)

object PickupTiers:
  given JsonCodec[PickupTiers] = DeriveJsonCodec.gen

  /** 三个职业都是同一挡 */
  def uniform(f: PickupFloor): PickupTiers = PickupTiers(f, f, f)
