package mir.world

import mir.core.*
import mir.data.{MerchantDef, MonsterDef, MonsterLook, Span}
import mir.model.*
import mir.protocol.{ActionView, FieldView, GroundThing, GroundView, Look, PetView}
import mir.rules.{Behavior, Claim, PetBody, Pk, PkStanding, Rates, Skill, Stats, Summoning, Ward}

import scala.collection.mutable

/**
 * 世界里的对象：玩家、怪物、NPC。只有状态；改状态的规则在 World 的各部分和 Combat、MonsterAi、PlayerOps 里。
 * 格子、朝向、动作只由 Placement 改（它负责占位），血量、蓝量、血上限只由 Vitals 改（OwnershipSpec 按源码查）；
 * 这里的 var 对 world 包以外不开放写。
 */

/** 喝下的一瓶普通药还没回完的部分：每跳回多少、还剩几跳、下一跳的时刻。 */
final case class PotionCourse(hpPerTick: Int, mpPerTick: Int, ticksLeft: Int, next: Millis):
  /** 跳完这一下之后（没有了是 None） */
  def advanced: Option[PotionCourse] =
    Option.when(ticksLeft > 1)(copy(ticksLeft = ticksLeft - 1, next = next + mir.rules.PotionRules.TickMs.toLong))

/** 治愈术、群体治疗术还没回完的血（SpellRules.HealingPoolCap 封顶）和下一拍的时刻。 */
final case class Mending(left: Int, next: Millis)

/** 加防御上限的法术效果（神圣战甲术、幽灵盾）加到一个范围上。 */
private def raised(span: Span, amount: Option[Int]): Span =
  amount.fold(span)(n => Span(span.lo, math.min(255, span.hi + n)))

sealed abstract class Actor(val id: ActorId, initCell: Cell, initDir: Dir, now: Millis):
  private[world] var cell: Cell           = initCell
  private[world] var dir: Dir             = initDir
  private[world] var hp: Int              = 1
  private[world] var action: ActionView   = ActionView(ActKind.Stand, now, 0)
  /** 下一次能接受新动作的时刻 */
  private[world] var busyUntil: Millis    = Millis.zero

  /**
   * 接受了一个动作，忙 ms 毫秒（#1319）：从原来的「忙到」时刻接着算，不从「现在」算。
   * 玩家指令早到 World.Slack 以内照收（容忍网络抖动），但提前量不累积：
   * 每步都提前发的改版客户端最多一次性快 Slack 毫秒，而不是每步都快（旧规则下走跑 600→400 毫秒一步）。
   */
  private[world] def busyFor(now: Millis, ms: Long): Unit =
    busyUntil = (if busyUntil > now then busyUntil else now) + ms

  private[world] var dead: Boolean        = false
  /** 身上的限时状态：中毒、魔法盾、隐身、麻痹、战甲、幽灵盾、定住、发狂 */
  private[world] val statuses: Statuses   = Statuses()
  /** 最近打过我的对象（被打还手） */
  private[world] var lastHitBy: Option[ActorId] = None
  /** 治愈术还没回完的血（Vitals.mend / tickMending） */
  private[world] var mending: Option[Mending] = None
  /** 上次自然回复的时刻（Vitals.regen） */
  private[world] var lastRegen: Millis = now
  /**
   * 攻沙巴克里站哪边（#1441）：真人由 World.refreshBanners 照裁判（Muster）插拔，人机放出来时定下，
   * 宝宝跟主人；不参战为空。外观里带着，敌我按它判（Look.hostile）。
   */
  private[world] var banner: Option[Banner] = None

  def maxHp: Int
  def look: Look

  /** 身上看得见的异常状态（中毒、麻痹） */
  def afflictions: Set[Affliction] =
    Affliction.values.iterator.filter(af => statuses.has(StatusKind.of(af))).toSet

  /** 身上看得见的增益光效（魔法盾），周围的人都画 */
  def auras: Set[Aura] =
    Aura.values.iterator.filter(au => statuses.has(StatusKind.of(au))).toSet

  def ac: Span
  def mac: Span
  def agility: Int

  def currentCell: Cell    = cell
  def currentDir: Dir      = dir
  def currentHp: Int       = hp
  def isDead: Boolean      = dead
  def currentAction: ActionView = action

  /** 加上神圣战甲术 / 幽灵盾之后的防御、魔防 */
  private[world] def buffedAc(base: Span): Span  = raised(base, statuses.find { case Status.ArmorUp(n) => n })
  private[world] def buffedMac(base: Span): Span = raised(base, statuses.find { case Status.MagicArmorUp(n) => n })

/** 玩家：角色存档里的全部内容 + 在线时才有的战斗状态。 */
final class Player(
    id: ActorId, val charName: String, val job: Job, val sex: Sex, val hair: Int, cell: Cell, dir: Dir, now: Millis,
    /** 真人，或服务端 AI 操作的人机（#1440，Bots / BotAi） */
    val pilot: Pilot = Pilot.Person
) extends Actor(id, cell, dir, now):
  def isBot: Boolean = pilot == Pilot.Bot
  private[world] var level: Int  = 1
  private[world] var exp: Exp    = Exp.zero
  private[world] var gold: Gold  = Gold.zero
  private[world] var mp: Int     = 0
  private[world] val bag: Array[Option[ItemInstance]]  = Array.fill(Capacity.bag)(None)
  private[world] val belt: Array[Option[ItemInstance]] = Array.fill(Capacity.belt)(None)
  private[world] val worn: mutable.Map[EquipSlot, ItemInstance] = mutable.Map.empty
  private[world] val storage: mutable.ArrayBuffer[ItemInstance] = mutable.ArrayBuffer.empty
  private[world] val skills: mutable.ArrayBuffer[LearnedSkill]  = mutable.ArrayBuffer.empty
  private[world] var settings: CharSettings = CharSettings()
  /** 社交偏好：世界不用，只原样从存档带到存档（当前值归服务端 mir.social，#1220） */
  private[world] var social: SocialPrefs = SocialPrefs()
  private[world] var stats: Stats = scala.compiletime.uninitialized
  private[world] var home: Place  = Place(MapId("0"), cell)
  // 战士剑术：攻杀计数、烈火是否蓄好、刺杀/半月开关
  private[world] var powerHitReady = false
  private[world] var powerHitCount = 0
  private[world] var powerHitPoint = 0
  private[world] var fireReady     = false
  private[world] var longHitOn     = true
  private[world] var wideHitOn     = false
  /** 施毒术上次下的毒：下次换另一种（#1202，红绿交替）；不存档 */
  private[world] var lastPoison: Option[PoisonKind] = None
  /** 技能冷却：技能 → 可再用的时刻 */
  private[world] val cooldown: mutable.Map[SkillId, Millis] = mutable.Map.empty
  /** 宝宝 */
  private[world] val pets: mutable.ArrayBuffer[ActorId] = mutable.ArrayBuffer.empty
  /** 寄存的诱惑宝宝（攻沙巴克参战期间不进战场，#1441）：不出现在图上，存档和换图时照样带着，出局或打完放回来 */
  private[world] var parkedPets: List[PetData] = Nil
  /** 宝宝模式（#1386）：不存档，换图跟着走（Carried） */
  private[world] var petMode: PetMode = PetMode.Attack
  // 自动功能（AutoPlay）
  private[world] var intent: Intent      = Intent.Idle
  /** 玩家亲手走动后的一小段时间里不自动走动（免得和摇杆抢） */
  private[world] var manualUntil: Millis = Millis.zero
  private[world] var lastPotion: Millis  = Millis.zero
  /** 上次自动喝救急药的时刻（#1482，和普通药分开计） */
  private[world] var lastRescue: Millis  = Millis.zero
  /** 每个自动技能上次尝试的时刻（不管成没成，隔一会儿再试；见 AutoPlay.AutoCast），以及持续施法放不出来停下的时刻 */
  private[world] val autoCastTried: mutable.Map[Skill, Millis] = mutable.Map.empty
  /** 持续施法最近亲手用的攻击技能：自动打怪、还手时接着用它（#1308）；不存档 */
  private[world] var barrageSkill: Option[Skill] = None
  /** 自动随机（#1350）上次飞走的时刻：和到达时刻相同说明是自己飞来的，落进安全区也接着飞；不存档 */
  private[world] var autoFlewAt: Option[Millis] = None
  /** 自动随机飞不了（没卷、这张图不让随机）之后，到这个时刻前不再试 */
  private[world] var autoFlyPausedUntil: Millis = Millis.zero
  /** 血少自动随机（#1482）到这个时刻前不再飞（刚飞过或刚发现没卷）；不存档 */
  private[world] var fleeNextAt: Millis = Millis.zero
  /** 上次因为出手（攻击、放技能）现身的时刻：自动隐身等一会儿再补，不在打架时来回隐身 */
  private[world] var revealedAt: Option[Millis] = None
  /** 还在回血回蓝的普通药（可以叠着喝） */
  private[world] var potions: List[PotionCourse] = Nil
  // PK（#1225，规则见 mir.rules.Pk，由 Justice 改）
  /** PK 值（存档） */
  private[world] var pkPoints: Int = 0
  /** 攻击模式（#1438，存档；规则见 Pk.allows） */
  private[world] var attackMode: AttackMode = AttackMode.Peace
  /** 下一次在线降 PK 值的时刻 */
  private[world] var pkDecayAt: Millis = now + Pk.DecayMs
  /** 最近打了我的玩家和时刻（宝宝护主用，原版 Master.LastHiter） */
  private[world] var assailant: Option[Grudge] = None
  /** 进图（含同图传送）的时刻：刚到的 Pk.ArrivalGraceMs 内不能打人、不挨人打（原版 m_dwMapMoveTick） */
  private[world] var arrivedAt: Millis = now

  def maxHp: Int   = stats.maxHp
  def ac: Span     = stats.ac
  def mac: Span    = stats.mac
  def agility: Int = stats.agility
  def brawler: Boolean = statuses.has(StatusKind.Brawler)
  /** PK 身份（名字颜色） */
  def standing: PkStanding = Pk.standing(pkPoints, brawler)
  def look: Look   =
    Look.Human(charName, job, sex, hair, worn.get(EquipSlot.Weapon).map(_.name), worn.get(EquipSlot.Dress).map(_.name), standing, pilot, banner)

  def skill(id: SkillId): Option[LearnedSkill] = skills.find(_.id == id)
  def knows(s: Skill): Boolean                 = skill(s.id).isDefined
  /** 学会的等级，没学会为 0 */
  def skillLevel(s: Skill): Int                = skill(s.id).fold(0)(_.level)

/** 玩家在服务端执行的自动意图。 */
enum Intent:
  case Idle
  /** 打这个目标直到它死（once：只打一下） */
  case Hunt(target: ActorId, once: Boolean)
  /** 走过去捡这件东西 */
  case Fetch(item: GroundId)
  /** 持续施法（#1308）：站着对这个目标一直放这个攻击技能，直到它死、走出施法范围或放不出来 */
  case Barrage(target: ActorId, skill: Skill)

  /** 正在打的目标（近身打或持续施法） */
  def foe: Option[ActorId] = this match
    case Hunt(t, _)    => Some(t)
    case Barrage(t, _) => Some(t)
    case _             => None

/** 怪物（含守卫、宝宝）。 */
final class Monster(id: ActorId, initDefn: MonsterDef, initBehavior: Behavior, initSpawn: Option[Int], cell: Cell, dir: Dir, now: Millis)
    extends Actor(id, cell, dir, now):
  // 形态：数据表那一行、行为、按外观的画法，三者一起变（只有变身会变，见 morph）
  private var form: MonsterDef        = initDefn
  private var formBehavior: Behavior  = initBehavior
  private var formStyle: MonsterLook  = MonsterLook.of(initDefn)
  def defn: MonsterDef     = form
  def behavior: Behavior   = formBehavior
  /** 按外观的画法和特效 */
  def style: MonsterLook   = formStyle

  /** 换成另一种怪的样子和行为（神兽变身，MonsterAi.morph）；血量身板由调用方经 Vitals 重设。 */
  private[world] def morph(d: MonsterDef, b: Behavior): Unit =
    form = d
    formBehavior = b
    formStyle = MonsterLook.of(d)

  /** 刷怪点（被诱惑收服后不再算它的，刷怪点会补一只） */
  private[world] var spawn: Option[Int] = initSpawn
  private[world] var maxHpNow: Int  = defn.hp
  private[world] var dc: Span       = defn.dc
  /** 防御、魔防底数（不含状态加成）：平时取数据表，召唤的宝宝按道术加成 */
  private[world] var baseAc: Span   = defn.ac
  private[world] var baseMac: Span  = defn.mac
  private[world] var target: Option[ActorId] = None
  /** 归属（经验和掉落给谁，Claim；Vitals 挨打时更新） */
  private[world] var claim: Option[Claim] = None
  /** 上次挨打的时刻（绿毒掉血不算）：野怪挨打后几秒内自然回血变少（Recovery.monster，#1376）；宝宝据此和 lastAttack 判断脱离战斗（Recovery.pet，#1399） */
  private[world] var lastStruck: Option[Millis] = None
  private[world] var nextThink: Millis  = now
  private[world] var lastAttack: Millis = Millis.zero
  /** 上次找最近目标的时刻（有目标时按 behavior.retarget 定时重找） */
  private[world] var lastSearch: Millis = Millis.zero
  /** 召唤物或被诱惑的怪：主人（编号和名字；名字给头顶显示「怪名(主人名)」，#1409） */
  private[world] var owner: Option[PetOwner] = None
  def master: Option[ActorId] = owner.map(_.id)
  /** 认 p 做主人（召唤、诱惑、上线换图带回宝宝） */
  private[world] def adopt(p: Player): Unit = owner = Some(PetOwner(p.id, p.charName, p.pilot))
  private[world] var petLevel: Int = 0
  /** 召唤出来的：现在的加成（跟着主人技能等级和道术变，#1406；变身时按它重算身板）；野怪、收服的为 None */
  private[world] var summoning: Option[Summoning] = None
  /** 尸体消失时刻 */
  private[world] var removeAt: Millis = Millis.zero
  private[world] var cover: Cover   = Cover.Open
  private[world] var coverAt: Millis = Millis.zero
  private[world] var bornAt: Millis  = now
  /** 平时的走路间隔（毫秒）：数据表，boss 按 Rates.walkMs 加快（#1333） */
  private[world] def baseWalkMs: Int = Rates.walkMs(defn.name, defn.walkSpeed)
  /** 攻击、走路间隔（毫秒）：平时取数据表（boss 走路见 baseWalkMs）；宝宝按等级变快、本领（如沃玛教主狂暴）也会改 */
  private[world] var attackInterval: Int = defn.attackSpeed
  private[world] var walkInterval: Int   = baseWalkMs
  /** 自己召出来的小怪（放小怪的出招和召唤本领共用，用来限数量） */
  private[world] val minions: mutable.ArrayBuffer[ActorId] = mutable.ArrayBuffer.empty
  /** 附加本领各自的状态（顺序同 behavior.extras，刷出来时由 MonsterAi.init 设好） */
  private[world] var extras: Vector[ExtraState] = Vector.empty
  /** 守卫记着的最近打了它的人（只有守卫记，见 Hostility.isEnemy） */
  private[world] var grudge: Option[Grudge] = None
  hp = defn.hp

  /** 打死给的经验倍数（僵尸复活一次减半） */
  def expScale: Double = extras.map(_.expScale).product

  def maxHp: Int   = maxHpNow
  def ac: Span     = buffedAc(baseAc)
  def mac: Span    = buffedMac(baseMac)
  /** 此刻的身板（宝宝换图时带走） */
  def body: PetBody = PetBody(maxHpNow, dc, baseAc, baseMac)
  def agility: Int = defn.speed
  def hit: Int     = defn.hit
  def isGuard: Boolean = defn.isGuard
  /** 此刻的状态（定住优先；宝宝不会发狂），也是名字颜色 */
  def mood: Mood =
    if statuses.has(StatusKind.Seized) then Mood.Seized
    else if statuses.has(StatusKind.Crazy) && master.isEmpty then Mood.Crazy
    else Mood.Calm
  def look: Look   = Look.Monster(defn.name, cover, owner.map(o => PetView(o.id, o.name, dc, ac, mac, o.pilot, banner)), mood)

/** 宝宝的主人：编号、角色名（角色名不会变，认主时记下）、是不是人机（人机的宝宝也算野怪阵营，#1440）。 */
final case class PetOwner(id: ActorId, name: String, pilot: Pilot = Pilot.Person)

/** 记的仇：谁、最后一次打它的时刻（守卫记打它的人；玩家记打他的玩家，给宝宝护主用）。 */
final case class Grudge(by: ActorId, at: Millis)

object Grudge:
  /** 记多久：最后一次挨打后 30 秒（原版 LastHiter 过 30 秒清掉，BaseObject.Base.cs） */
  val Ms: Long = 30_000

/** NPC：商人、仓库。 */
final class Npc(id: ActorId, val ref: MerchantRef, val defn: MerchantDef, now: Millis)
    extends Actor(id, defn.at, Dir.Down, now):
  def maxHp: Int   = 1
  def ac: Span     = Span.zero
  def mac: Span    = Span.zero
  def agility: Int = 0
  def look: Look   = Look.Npc(ref)

/** 地上的东西：一件物品（带实例，捡起来还是它）或一堆金币。 */
enum Loot:
  case Item(item: ItemInstance)
  case Coins(amount: Gold)

  def thing: GroundThing = this match
    case Item(it)  => GroundThing.Item(it.name, it.bonus)
    case Coins(g)  => GroundThing.Coins(g)

/** 地上持续法术的作用：火墙（谁放的、每跳威力，按魔防减）；困魔咒光圈（只是样子，困住怪靠怪身上的 Seized 状态）。 */
enum FieldEffect:
  case Fire(owner: ActorId, damage: Int)
  case HolyCurtain

  def kind: FieldKind = this match
    case Fire(_, _)  => FieldKind.Fire
    case HolyCurtain => FieldKind.HolyCurtain

/** 地上持续法术的一格：到 until 消失；火墙在 nextBurn 烧下一次。 */
final case class Field(id: FieldId, cell: Cell, effect: FieldEffect, until: Millis, nextBurn: Millis):
  def view: FieldView = FieldView(id, cell, effect.kind)

/** 地上的东西；ward 是掉落保护（怪掉的才有）。 */
final case class GroundItem(id: GroundId, cell: Cell, loot: Loot, droppedAt: Millis, ward: Option[Ward] = None):
  def view: GroundView = GroundView(id, cell, loot.thing)

