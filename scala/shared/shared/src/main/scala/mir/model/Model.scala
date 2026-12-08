package mir.model

import mir.core.{ActorId, EnumCodec}
import zio.json.*

/** 职业。code 是原版编号（数据表、存档里用）。 */
enum Job(val code: Int, val label: String):
  case Warrior extends Job(0, "战士")
  case Wizard  extends Job(1, "法师")
  case Taoist  extends Job(2, "道士")

object Job:
  /** 数据表、存档里是数字。 */
  val byCode: JsonCodec[Job] = EnumCodec.byCode(values, _.code)
  given JsonCodec[Job]       = EnumCodec.byName(values, _.toString)

/** 性别。code 是原版编号。 */
enum Sex(val code: Int, val label: String):
  case Male   extends Sex(0, "男")
  case Female extends Sex(1, "女")

object Sex:
  val byCode: JsonCodec[Sex] = EnumCodec.byCode(values, _.code)
  given JsonCodec[Sex]       = EnumCodec.byName(values, _.toString)

/** 装备位。key 与早期单机版存档的字段名一致（server tools.Migration 迁移旧存档用）。 */
enum EquipSlot(val key: String, val label: String):
  case Weapon    extends EquipSlot("weapon", "武器")
  case Dress     extends EquipSlot("dress", "衣服")
  case Helmet    extends EquipSlot("helmet", "头盔")
  case Necklace  extends EquipSlot("necklace", "项链")
  case BraceletL extends EquipSlot("braceletL", "左手镯")
  case BraceletR extends EquipSlot("braceletR", "右手镯")
  case RingL     extends EquipSlot("ringL", "左戒指")
  case RingR     extends EquipSlot("ringR", "右戒指")
  /** 腰带、靴子：1.76 没有，照 1.80 加（#1311）；旧存档里没有这两个键，读进来就是空着 */
  case Belt      extends EquipSlot("belt", "腰带")
  case Boots     extends EquipSlot("boots", "靴子")
  /** 勋章：原版状态窗的照明物格（U_RIGHTHAND，StdMode 30），本服戴圣域掉的荣誉勋章（#1332）；旧存档没有这个键就是空着 */
  case Medal     extends EquipSlot("medal", "勋章")

object EquipSlot:
  given JsonCodec[EquipSlot] = EnumCodec.byName(values, _.key)
  private val field          = EnumCodec.fieldByName(values, _.key)
  given JsonFieldEncoder[EquipSlot] = field._1
  given JsonFieldDecoder[EquipSlot] = field._2

/** 正在做的动作；客户端按它取帧和插值位置。 */
enum ActKind:
  case Stand, Walk, Run, Attack, Heavy, Spell, Struck, Die, Dead
  /** 野蛮冲撞往前冲（from 为空时是撞不动、原地冲一下，原版 SM_RUSH / SM_RUSHKUNG） */
  case Rush
  /** 被推得倒退（脸朝推的人，原版 SM_BACKSTEP） */
  case Backstep
  /** 怪物从地下钻出、石像醒来、僵尸复活 */
  case DigUp
  /** 钻回地下 */
  case DigDown

  /** 从一格挪到另一格的动作（有 from 时画面按时间插值位置） */
  def moving: Boolean = this match
    case Walk | Run | Rush | Backstep => true
    case _                            => false

object ActKind:
  given JsonCodec[ActKind] = EnumCodec.byName(values, _.toString)

/** 普通攻击的种类，决定人物动作和刀光：普通、攻杀、刺杀、半月、烈火。 */
enum HitStyle:
  case Normal, Power, Long, Wide, Fire
  /** 逐日剑法（#1764）：朝面向打一条直线 */
  case Sun

object HitStyle:
  given JsonCodec[HitStyle] = EnumCodec.byName(values, _.toString)

/** 怪物藏身状态：在外面；埋在地下（看不见、打不到）；石像（打不到）。 */
enum Cover:
  case Open, Buried, Stone

object Cover:
  given JsonCodec[Cover] = EnumCodec.byName(values, _.toString)

/** 怪物被法术弄成的状态（名字变色）：平常；被定住（诱惑之光、困魔咒，不动不打，挨打解除）；发狂（诱惑之光惹怒，见谁打谁）。 */
enum Mood:
  case Calm, Seized, Crazy

object Mood:
  given JsonCodec[Mood] = EnumCodec.byName(values, _.toString)

/** 地上持续的法术：火墙（踩上掉血）、困魔咒的光圈（只是样子）。 */
enum FieldKind:
  case Fire, HolyCurtain

object FieldKind:
  given JsonCodec[FieldKind] = EnumCodec.byName(values, _.toString)

/** 中毒：绿毒掉血、红毒降防。 */
enum PoisonKind:
  case Green, Red

object PoisonKind:
  given JsonCodec[PoisonKind] = EnumCodec.byName(values, _.toString)

/**
 * 身上状态把角色染成的颜色（原版客户端 Actor.pas GetDrawEffectValue）：绿毒染绿、红毒染红、麻痹染灰；
 * 寒冰掌减速染冰蓝（#1773，原版没有，同麻痹的染法）。
 * 几种同时有时只显示一种，按原版后判的盖前面的：麻痹 > 减速 > 红毒 > 绿毒。
 */
enum BodyTint:
  case Green, Red, Gray, Ice

object BodyTint:
  given JsonCodec[BodyTint] = EnumCodec.byName(values, _.toString)

/**
 * 身上看得见的异常状态：锁定信息卡列出来，身子的染色也由它推出（#1212）。
 * Slowed：中了寒冰掌减速（#1773），走跑一步变慢，自己的客户端按它预测走路时长（Pace.stepMs）。
 */
enum Affliction:
  case GreenPoison, RedPoison, Paralyzed, Slowed

object Affliction:
  given JsonCodec[Affliction] = EnumCodec.byName(values, _.toString)

  /** 染成的颜色：几种同时有时只显示一种，麻痹 > 减速 > 红毒 > 绿毒（见 BodyTint）。 */
  def tint(as: Set[Affliction]): Option[BodyTint] =
    if as(Paralyzed) then Some(BodyTint.Gray)
    else if as(Slowed) then Some(BodyTint.Ice)
    else if as(RedPoison) then Some(BodyTint.Red)
    else Option.when(as(GreenPoison))(BodyTint.Green)

/**
 * 身上看得见的增益光效：周围所有人都画（原版人物状态位 STATE_BUBBLEDEFENCEUP 广播给周围，
 * HumActor.pas 对任何开着盾的人都画盾，#1297）。
 */
enum Aura:
  case MagicShield

object Aura:
  given JsonCodec[Aura] = EnumCodec.byName(values, _.toString)

/**
 * 宝宝模式（#1386，原版 Ctrl+A 发 @Rest，ObjPlay.pas CmdChangeSalveStatus 切换主人的 m_boSlaveRelax，一个开关管全部宝宝）：
 * 进攻是平常的样子；休息时宝宝原地站着，不找怪、不还手、不跟主人走、离远了也不瞬移回来。
 * 不存档（原版 m_boSlaveRelax 不存，重新上线回到进攻），换图时跟着人走。
 */
enum PetMode(val label: String):
  case Attack extends PetMode("进攻")
  case Rest   extends PetMode("休息")

  def toggled: PetMode = this match
    case Attack => Rest
    case Rest   => Attack

object PetMode:
  given JsonCodec[PetMode] = EnumCodec.byName(values, _.toString)

/**
 * 站哪一边（#1709；#1743 起人机按阵营分、阵营配表）：真人一边（People：真人玩家，和他们的宝宝、雇佣兵），
 * 或一个人机阵营（Bots：camps.tsv 里的名字，和谁敌对、进不进安全区在那张表，敌我在 mir.rules.Side）。
 * 没主人的人物按自己（真人是 People，人机是档表「阵营」），有主人的（宝宝、雇来的人机）按主人那一边（Liege.camp）。
 * 人机不算 PK、不存档。
 */
enum Camp:
  case People
  case Bots(name: String)

object Camp:
  /** 协议里写成「人机阵营名或 null」：真人一边是 null */
  given JsonCodec[Camp] = JsonCodec[Option[String]].transform(_.fold(People)(Bots(_)), {
    case People  => None
    case Bots(n) => Some(n)
  })

/**
 * 主人（#1709，原宝宝的 PetOwner 通用化）：宝宝（怪物身子）和有主人的人机（人形身子）都可以有。
 * id 主人的对象编号，name 角色名（认主时记下，头顶「怪名(主人名)」用，#1409），camp 主人那一边（认主时主人站的那边：
 * 真人的随从站真人一边，人机的随从站人机一边；主人自己也有主人时照他的主人）。
 */
final case class Liege(id: ActorId, name: String, camp: Camp)

object Liege:
  given JsonCodec[Liege] = DeriveJsonCodec.gen

/**
 * 攻击模式（#1438，用户 11-29 定照原版：原版 Ctrl+H 发 @AttackMode，ObjPlay.pas CmdChangeAttackMode 按 全体→和平→编组→行会→善恶 循环；
 * 夫妻、师徒两档本服没有这些关系，不做；行会档 #1603 加，原版 HAM_GUILD）。谁能打谁见 mir.rules.Pk.allows。存档，新角色和旧存档都是和平。
 * label 是切换后的系统提示里的名字（原版 sAttackModeOf*：「[攻击模式: 全体攻击]」），short 是界面按键上写的。
 */
enum AttackMode(val label: String, val short: String):
  case All      extends AttackMode("全体攻击", "全体")
  case Peace    extends AttackMode("和平攻击", "和平")
  case Group    extends AttackMode("编组攻击", "编组")
  case Guild    extends AttackMode("行会攻击", "行会")
  case RedWhite extends AttackMode("善恶攻击", "善恶")

  /** 按一下 Ctrl+H 换到的下一档（原版 Inc(m_btAttatckMode)，到头回全体） */
  def next: AttackMode = AttackMode.fromOrdinal((ordinal + 1) % AttackMode.values.length)

object AttackMode:
  given JsonCodec[AttackMode] = EnumCodec.byName(values, _.toString)

/**
 * 两个人的行会关系（#1603，原版 GetGuildRelation：1 同会、3 联盟、2 行会战，双方互相登记才算）：
 * 行会攻击模式不打 Same、Ally；行会战（War）里互杀不算 PK，名字变色。不在同一类关系里的没有（None）。
 */
enum GuildTie:
  case Same, Ally, War

/** NPC 修理装备的两种做法（#1411，原版 @repair / @s_repair；价钱和效果见 mir.rules.Repair）。 */
enum RepairKind(val label: String):
  /** 普通修理：补满持久，但持久上限按缺的多少减一点 */
  case Normal  extends RepairKind("修理")
  /** 特殊修理：价钱是普通的 3 倍，持久上限不减 */
  case Special extends RepairKind("特殊修理")

object RepairKind:
  given JsonCodec[RepairKind] = EnumCodec.byName(values, _.toString)
