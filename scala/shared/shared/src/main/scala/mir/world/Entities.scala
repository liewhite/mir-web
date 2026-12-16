package mir.world

import mir.core.*
import mir.data.{MerchantDef, MonsterDef, MonsterLook, Span}
import mir.model.*
import mir.protocol.{ActionView, FieldView, GroundThing, GroundView, GuildTag, Look, MonsterStats, PetView}
import mir.rules.{Claim, PetBody, Pk, PkStanding, Rates, Stats, Summoning, Ward}
import mir.model.Skill
import mir.data.Behavior

import scala.collection.mutable

/**
 * 世界里的对象：玩家、怪物、NPC。只有状态；改状态的规则在 World 的各部分和 Combat、MonsterAi、PlayerOps 里。
 * 格子、朝向、动作只由 Placement 改（它负责占位），血量、蓝量、血上限只由 Vitals 改（OwnershipSpec 按源码查）；
 * 这里的 var 对 world 包以外不开放写。
 */

/** 待回的血蓝（普通药的血池蓝池、治愈术的待回治疗量，规则见 mir.rules.Refill）和下一拍的时刻；池子都空了就没有这一项。 */
final case class Refilling(pools: mir.rules.Refill.Pools, next: Millis)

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
  /**
   * 挨打的账（#1865 把「谁最后打我」hitBy 和「谁打掉多少血」harms 两本合成这一本）：Grudge.Ms 内每一下谁打的、他是哪一家、
   * 掉了多少血（下毒、打空守卫记 0），Houses.note 记。记仇（守卫、野怪认最后打它的那个，原版 LastHiter；有领头的人的按家结仇 Houses）、
   * 威胁（人机挑目标）都从它读。
   */
  private[world] val assaults: Assaults = Assaults()
  /** 这个对象 Grudge.Ms 内最后打我的就是它 */
  private[world] def hitRecentlyBy(by: ActorId, now: Millis): Boolean = recentHitter(now).contains(by)
  /** Grudge.Ms 内最后打我的是谁 */
  private[world] def recentHitter(now: Millis): Option[ActorId] = assaults.last(now)
  /** 待回的血蓝：喝下的普通药、治愈术还没回完的（Vitals.drink / mend / tickRefill，#1728） */
  private[world] var refill: Option[Refilling] = None
  /** 治愈术还没回完的血（头上显示、道士挑谁加血看它） */
  private[world] def mendingLeft: Int = refill.fold(0)(_.pools.healing)
  /** 上次自然回复的时刻（Vitals.regen） */
  private[world] var lastRegen: Millis = now

  def maxHp: Int
  def look: Look

  /** 主人（#1709）：宝宝、有主人的人机才有（Follower）；玩家、野怪、NPC 为空 */
  def bond: Option[Liege] = None
  /** 主人的对象编号 */
  final def master: Option[ActorId] = bond.map(_.id)

  /** 身上看得见的异常状态（中毒、麻痹） */
  def afflictions: Set[Affliction] =
    Affliction.values.iterator.filter(af => statuses.has(StatusKind.of(af))).toSet

  /** 身上看得见的增益光效（魔法盾），周围的人都画 */
  def auras: Set[Aura] =
    Aura.values.iterator.filter(au => statuses.has(StatusKind.of(au))).toSet

  def ac: Span
  def mac: Span
  def agility: Int
  /** 魔法躲避点数（#1608）：被魔法打中前按它整下躲开（Rules.evadesMagic）；只有玩家（含人机）有，来自装备 */
  def magicAvoid: Int
  /** 毒物躲避点数（#1688）：被上毒、麻痹前按它躲开（Rules.evadesPoison）；只有玩家（含人机）有，来自装备 */
  def poisonAvoid: Int

  def currentCell: Cell    = cell
  def currentDir: Dir      = dir
  def currentHp: Int       = hp
  def isDead: Boolean      = dead
  def currentAction: ActionView = action

  /** 加上神圣战甲术 / 幽灵盾之后的防御、魔防 */
  private[world] def buffedAc(base: Span): Span  = raised(base, statuses.find { case Status.ArmorUp(n) => n })
  private[world] def buffedMac(base: Span): Span = raised(base, statuses.find { case Status.MagicArmorUp(n) => n })
  /** 加上无极真气之后的道术 */
  private[world] def buffedSc(base: Span): Span  = raised(base, statuses.find { case Status.ScUp(n) => n })

/**
 * 会被人抢归属的：野怪和人机（经验、掉落给谁，规则 Claim；挂当和计算都在 Vitals，#1542 合成一份）。
 */
trait Claimable:
  private[world] var claim: Option[Claim] = None

/**
 * 能有主人的（#1709）：怪物身子（宝宝）和人形身子（人机）都可以。有主人时站主人那一边、护主、经验掉落归属和 PK 算主人的、
 * 跟着主人换图、主人死了跟着死——这些规矩都只问「背后的主人是谁」（Retinue.ownerOf），不分身子写两遍。
 * 只管「主人是谁」；主人那边的随从名单是 Player.followers，两边由 Retinue.bind 一起挂上。
 */
sealed trait Follower extends Actor:
  private[world] var liege: Option[Liege] = None
  override def bond: Option[Liege] = liege
  /** 认 p 做主人（召唤、诱惑、上线换图带回、雇佣）；记下主人此刻站的那一边（Player.allegiance） */
  private[world] def adopt(p: Player): Unit = liege = Some(Liege(p.id, p.charName, p.allegiance))

/**
 * 玩家角色：角色存档里的全部内容 + 在线时才有的战斗状态。按「谁在操控」分两种（#1542）：
 * 真人 Person（有连接、存档、踩门换图、算 PK）和人机 Bot（服务端 AI 操作，#1440，Bots / BotAi；阵营算人机、会被抢归属）。
 */
sealed abstract class Player(
    id: ActorId, val charName: String, val job: Job, val sex: Sex, initialHair: Int, cell: Cell, dir: Dir, now: Millis
) extends Actor(id, cell, dir, now):
  private var hairNow: Int = initialHair
  /** 发型（hairstyles.tsv 的编号，存档）：理发师那里能换（#2095），换了外观跟着变、周围的人马上看到 */
  def hair: Int = hairNow
  private[world] def hair_=(h: Int): Unit = hairNow = h
  /** 自己站哪一边（没主人时的阵营）：真人是真人一边，人机是它那档的阵营（#1743） */
  def camp: Camp
  private[world] var level: Int  = 1
  private[world] var exp: Exp    = Exp.zero
  private[world] var gold: Gold  = Gold.zero
  private[world] var mp: Int     = 0
  private[world] val bag: Array[Option[ItemInstance]]  = Array.fill(Capacity.bag)(None)
  private[world] val belt: Array[Option[ItemInstance]] = Array.fill(Capacity.belt)(None)
  private[world] val worn: mutable.Map[EquipSlot, ItemInstance] = mutable.Map.empty
  private[world] val storage: StorageBox = StorageBox()
  private[world] val skills: mutable.ArrayBuffer[LearnedSkill]  = mutable.ArrayBuffer.empty
  private[world] var settings: CharSettings = CharSettings()
  /** 社交偏好：世界不用，只原样从存档带到存档（当前值归服务端 mir.social，#1220） */
  private[world] var social: SocialPrefs = SocialPrefs()
  private[world] var stats: Stats = scala.compiletime.uninitialized
  // 战士剑术：攻杀计数、烈火是否蓄好、刺杀/半月开关
  private[world] var powerHitReady = false
  private[world] var powerHitCount = 0
  private[world] var powerHitPoint = 0
  private[world] var fireReady     = false
  /** 逐日剑法蓄好了（#1764）：下一刀朝面向打一条直线 */
  private[world] var sunReady      = false
  /** 剑术蓄力整份取、放（换图、停服带着走，#1833） */
  private[world] def swordCharge: SwordCharge = SwordCharge(fireReady, sunReady, powerHitReady, powerHitCount, powerHitPoint)
  private[world] def swordCharge_=(c: SwordCharge): Unit =
    fireReady = c.fireReady
    sunReady = c.sunReady
    powerHitReady = c.powerHitReady
    powerHitCount = c.powerHitCount
    powerHitPoint = c.powerHitPoint
  private[world] var longHitOn     = true
  private[world] var wideHitOn     = false
  /** 施毒术上次下的毒：下次换另一种（#1202，红绿交替）；不存档 */
  private[world] var lastPoison: Option[PoisonKind] = None
  /** 技能冷却：技能 → 可再用的时刻 */
  private[world] val cooldown: mutable.Map[SkillId, Millis] = mutable.Map.empty
  /**
   * 下一个魔法最早什么时候能放（施法间隔 Pace.SpellIntervalMs）。和 busyUntil 分开：放完魔法走跑、出刀只等施法动作，
   * 再放魔法要等满施法间隔（#1525，用户 12-01 定，照原版）。和 busyFor 一样从原来的时刻接着算，早到量不累积。
   */
  private[world] var spellUntil: Millis = Millis.zero
  /** 跟着我的随从（#1709：宝宝、有主人的人机都在这里；只要宝宝的用 World.petsOf） */
  private[world] val followers: mutable.ArrayBuffer[ActorId] = mutable.ArrayBuffer.empty
  /** 寄存的诱惑宝宝（试炼房、卧龙山庄里不带，#1515、#1570）：不出现在图上，存档和换图时照样带着，到了许带的图放回来 */
  private[world] var parkedPets: List[PetData] = Nil
  /** 在外面等的雇佣兵（试炼房里不带，#1712）：不出现在图上、不计时，存档和换图时照样带着，到了许带的图刷回来 */
  private[world] var parkedHires: List[Hireling] = Nil
  /** 宝宝模式（#1386）：不存档，换图跟着走（Carried） */
  private[world] var petMode: PetMode = PetMode.Attack
  /**
   * 正在打谁（#1483 起挂机在客户端，服务端只记玩家最近亲手出手的目标）：攻击、攻击技能带着能打的目标就记下，
   * Engaged.HoldMs 内没再对它出手、它死了或人换了图就不算。宝宝护主（MonsterAi.inFight）、宝宝帮主人打别的玩家
   * （Justice.defends，原版 Master.TargetCret）看它；人机由 BotAi 每次想好目标时记。
   */
  private[world] var engaged: Option[Engaged] = None
  /** 此刻正在打的目标（还算数的 engaged；死没死由调用方看） */
  private[world] def foe(now: Millis): Option[ActorId] = engaged.filter(_.freshAt(now)).map(_.target)
  /** 上次打架的时刻：自己（或宝宝）打中别的玩家、自己挨打（随身仓库据此限制，PocketStorage，#1487）；不存档，换图跟着走（Carried） */
  private[world] var brawlAt: Option[Millis] = None
  /** 上次打仗的时刻：挨打（含自己打中别的玩家，brawlAt）、自己对能打的目标出手（engaged）取近的；喝药分战斗中、脱离战斗看它（Refill.Pace，#1760） */
  private[world] def lastFight: Option[Millis] = (brawlAt.toList ++ engaged.map(_.at)).maxOption
  /** 上次复活戒指生效的时刻（Revival 冷却，#1735）：不存档，换图跟着走（Carried） */
  private[world] var revivedAt: Option[Millis] = None
  /** 上次传送戒指定点传送的时刻（PositionMove 冷却，#1975）：不存档，换图跟着走（Carried） */
  private[world] var positionMovedAt: Option[Millis] = None
  /** 上次探测项链查人的时刻（Probe 冷却，#2092）：不存档，换图跟着走（Carried） */
  private[world] var probedAt: Option[Millis] = None
  /** 进试炼房的凭证（#1515）：试炼使者收了门票后挂上，随 Carried 带进试炼房；在试炼房里一直带着（停服快照要），离开就没了 */
  private[world] var trial: Option[TrialPass] = None
  /** 最近一次死亡的经过（#1915，Justice.died 记）：只在死着时进存档（Roster.snapshot），上线补报 */
  private[world] var death: Option[DeathNote] = None
  // PK（#1225，规则见 mir.rules.Pk，由 Justice 改）
  /** PK 值（存档） */
  private[world] var pkPoints: Int = 0
  /** 攻击模式（#1438，存档；规则见 Pk.allows） */
  private[world] var attackMode: AttackMode = AttackMode.Peace
  /** 下一次在线降 PK 值的时刻 */
  private[world] var pkDecayAt: Millis = now + Pk.DecayMs
  /** 进图（含同图传送）的时刻：刚到的 Pk.ArrivalGraceMs 内不能打人、不挨人打（原版 m_dwMapMoveTick） */
  private[world] var arrivedAt: Millis = now

  def maxHp: Int   = stats.maxHp
  def ac: Span     = stats.ac
  def mac: Span    = stats.mac
  def agility: Int = stats.agility
  def magicAvoid: Int = stats.magicAvoid
  def poisonAvoid: Int = stats.poisonAvoid
  def brawler: Boolean = statuses.has(StatusKind.Brawler)
  /** PK 身份（名字颜色） */
  def standing: PkStanding = Pk.standing(pkPoints, brawler)
  /** 画面放大（百分数，100 = 原大）：卧龙山庄越往里的人机越大（#1570） */
  def scalePct: Int = Look.FullScale
  /** 不靠装备、自带的属性（Vitals.recalc 汇总时加上）：真人没有，人机按档查 bot-stats.tsv（#1663） */
  def innate: mir.data.Innate = mir.data.Innate.none
  /** 行会名和头衔（#1603）：真人由 World.refreshGuilds 照行会（GuildHall）每步对一遍，人机没有 */
  private[world] var guild: Option[GuildTag] = None
  /** 站哪一边（#1709）：有主人的看主人那一边，没主人的看自己（camp） */
  def allegiance: Camp = bond.fold(camp)(_.camp)
  def look: Look   =
    Look.Human(charName, job, sex, hair, worn.get(EquipSlot.Weapon).map(_.name), worn.get(EquipSlot.Dress).map(_.name), standing, camp, scalePct, guild, level, bond)

  def skill(id: SkillId): Option[LearnedSkill] = skills.find(_.id == id)
  def knows(s: Skill): Boolean                 = skill(s.id).isDefined
  /** 学会的等级，没学会为 0 */
  def skillLevel(s: Skill): Int                = skill(s.id).fold(0)(_.level)

/** 真人玩家；account 是登录的账号（服务端进图时给，本机模式为空；卧龙山庄没开放时按它放行，#1570）。 */
final class Person(id: ActorId, charName: String, job: Job, sex: Sex, hair: Int, cell: Cell, dir: Dir, now: Millis, val account: Option[String] = None)
    extends Player(id, charName, job, sex, hair, cell, dir, now):
  def camp: Camp = Camp.People

/**
 * 人机（#1440）：长得和玩家一样，没主人时站它那档的人机阵营（camps.tsv，#1743；现在只有「人机」：和玩家敌对、不和野怪打）；不存档、不踩门、不算 PK，被人打就像怪一样记归属。
 * 可以有主人（#1709，Follower）：站主人那一边，规矩同宝宝。
 * gait、scale：人机按档位可另有走跑快慢和画面放大（#1570，bot-ranks.tsv）；没写的照玩家。
 */
final class Bot(id: ActorId, charName: String, job: Job, sex: Sex, hair: Int, cell: Cell, dir: Dir, now: Millis)
    extends Player(id, charName, job, sex, hair, cell, dir, now) with Claimable with Follower:
  /** 阵营（刷出时照档表定，#1743）；没定档的（测试里放的）照阵营表第一行 */
  private[world] var side: Camp = Camp.Bots(mir.tuning.Tuning.current.camps.fallback)
  def camp: Camp = side
  private[world] var gait: Option[Gait] = None
  private[world] var scale: Int         = Look.FullScale
  override def scalePct: Int            = scale
  /** 哪一档（bot-ranks.tsv 的名号；刷出时定）：自带属性每次现查 bot-stats.tsv，换表后重算属性就跟着变（#1663） */
  private[world] var rank: Option[String] = None
  /**
   * 带的药各是什么用途（刷出时照这档的补给包记下，#1747）：喝药只认它。不每次现查表——换表把档改名、删档、改了补给包后，
   * 在场的人机包裹里还是刷出时带的那几瓶，现查就对不上、不喝药了。
   */
  private[world] var drugs: Map[mir.tuning.SupplyUse, mir.core.ItemName] = Map.empty
  override def innate: mir.data.Innate =
    rank.fold(mir.data.Innate.none)(mir.tuning.Tuning.current.botStats.of(_, job))

/** 走一步、跑一次（两格）的时长（毫秒）：人机按档位改快慢用（#1570） */
final case class Gait(walkMs: Int, runMs: Int)

/** 玩家最近一次对 target 出手的时刻（见 Player.engaged）。 */
final case class Engaged(target: ActorId, at: Millis):
  def freshAt(now: Millis): Boolean = now - at <= Engaged.HoldMs

object Engaged:
  /** 停手多久就不算在打了：比最慢的出手间隔（攻击、施法）长一些，跑过去追的几步也算在打（world.tsv 的 engagedHoldMs） */
  def HoldMs: Long = mir.tuning.Tuning.current.world(mir.tuning.WorldParams.engagedHoldMs)

/** 怪物（含守卫、宝宝）。 */
final class Monster(id: ActorId, initDefn: MonsterDef, initSpawn: Option[SpawnKey], cell: Cell, dir: Dir, now: Millis)
    extends Actor(id, cell, dir, now) with Claimable with Follower:
  // 形态：怪物表那一行（含行为）、按外观的画法，一起变（只有变身会变，见 morph）
  private var form: MonsterDef        = initDefn
  private var formStyle: MonsterLook  = MonsterLook.of(initDefn)
  def defn: MonsterDef     = form
  def behavior: Behavior   = form.behavior
  /** 按外观的画法和特效 */
  def style: MonsterLook   = formStyle

  /** 换成另一种怪的样子和行为（神兽变身，MonsterAi.morph）；血量身板由调用方经 Vitals 重设。 */
  private[world] def morph(d: MonsterDef): Unit =
    form = d
    formStyle = MonsterLook.of(d)

  /** 刷怪点（被诱惑收服后不再算它的，刷怪点会补一只） */
  private[world] var spawn: Option[SpawnKey] = initSpawn
  private[world] var maxHpNow: Int  = defn.hp
  private[world] var dc: Span       = defn.dc
  /** 防御、魔防底数（不含状态加成）：平时取数据表，召唤的宝宝按道术加成 */
  private[world] var baseAc: Span   = defn.ac
  private[world] var baseMac: Span  = defn.mac
  private[world] var target: Option[ActorId] = None
  /** 上次挨打的时刻（绿毒掉血不算）：野怪挨打后几秒内自然回血变少（Recovery.monster，#1376）；宝宝据此和 lastAttack 判断脱离战斗（Recovery.pet，#1399） */
  private[world] var lastStruck: Option[Millis] = None
  private[world] var nextThink: Millis  = now
  private[world] var lastAttack: Millis = Millis.zero
  /** 上次找最近目标的时刻（有目标时按 behavior.retarget 定时重找） */
  private[world] var lastSearch: Millis = Millis.zero
  private[world] var petLevel: Int = 0
  /** 召唤出来的：召唤那一刻定下的加成（之后不跟主人变，#1827；变身、换表时按它重算身板）；野怪、收服的为 None */
  private[world] var summoning: Option[Summoning] = None
  /** 尸体消失时刻 */
  private[world] var removeAt: Millis = Millis.zero
  private[world] var cover: Cover   = Cover.Open
  private[world] var coverAt: Millis = Millis.zero
  private[world] var bornAt: Millis  = now
  /** 平时的走路间隔（毫秒）：查怪时套上的怪物表（boss 走得快 #1333 写在 monsters.tsv 里） */
  private[world] def baseWalkMs: Int = defn.walkSpeed
  /** 攻击、走路间隔（毫秒）：平时取数据表（boss 走路见 baseWalkMs）；宝宝按等级变快、本领（如沃玛教主狂暴）也会改 */
  private[world] var attackInterval: Int = defn.attackSpeed
  private[world] var walkInterval: Int   = baseWalkMs
  /** 自己召出来的小怪（放小怪的出招和召唤本领共用，用来限数量） */
  private[world] val minions: mutable.ArrayBuffer[ActorId] = mutable.ArrayBuffer.empty
  /** 附加本领各自的状态（顺序同 behavior.extras，刷出来时由 MonsterAi.init 设好） */
  private[world] var extras: Vector[ExtraState] = Vector.empty
  hp = defn.hp

  /** 打死给的经验倍数（僵尸复活一次减半） */
  def expScale: Double = extras.map(_.expScale).product

  def maxHp: Int   = maxHpNow
  def ac: Span     = buffedAc(baseAc)
  def mac: Span    = buffedMac(baseMac)
  /** 此刻的身板（宝宝换图时带走） */
  def body: PetBody = PetBody(maxHpNow, dc, baseAc, baseMac)
  def agility: Int = defn.speed
  def magicAvoid: Int = 0
  def poisonAvoid: Int = 0
  def hit: Int     = defn.hit
  def isGuard: Boolean = defn.isGuard
  /** 此刻的状态（定住优先；宝宝不会发狂），也是名字颜色 */
  def mood: Mood =
    if statuses.has(StatusKind.Seized) then Mood.Seized
    else if statuses.has(StatusKind.Crazy) && master.isEmpty then Mood.Crazy
    else Mood.Calm
  /** 此刻实际的等级、攻防、经验（锁定卡显示，#1890）：攻防是自己身上的（刷出时定下、宝宝放大过），不是现查怪物表 */
  def stats: MonsterStats = MonsterStats(defn.level, dc, ac, mac, Rates.killExp(defn.exp, expScale))
  def look: Look   = Look.Monster(defn.name, cover, liege.map(o => PetView(o.id, o.name, o.camp)), stats, mood)

/** 挨的一下：谁（by）、他当时是哪一家（house）、什么时候、掉了多少血（没掉血的动手记 0） */
final case class Assault(by: ActorId, house: House, at: Millis, hp: Int)

/**
 * 挨打的账（Actor.assaults，#1865）：一条一下，只留 Grudge.Ms 内的（记新的一条时顺手清掉旧的）。
 * 查的几种：最后打我的（last，守卫、野怪还手）、某人打掉多少血（from，威胁）、一共挨掉多少（total，「正在挨打」）、
 * 某几家打过我没有（byAny，按家结仇）。
 */
final class Assaults:
  private val log = scala.collection.mutable.ArrayDeque.empty[Assault]

  def note(a: Assault): Unit =
    while log.headOption.exists(h => a.at - h.at > Grudge.Ms) do log.removeHead(): Unit
    log += a

  /** Grudge.Ms 内最后打我的 */
  def last(now: Millis): Option[ActorId] = last(now, Grudge.Ms)

  /** within 毫秒内最后打我的 */
  def last(now: Millis, within: Long): Option[ActorId] = log.lastOption.filter(a => now - a.at <= within).map(_.by)

  /** by 从 since 起一共打掉了多少血 */
  def from(by: ActorId, since: Millis): Int = log.iterator.collect { case a if a.by == by && a.at >= since => a.hp }.sum

  /** 从 since 起一共挨掉了多少血（不管谁打的；人机给自己人加血加防算「正在挨打」，#1852） */
  def total(since: Millis): Int = log.iterator.collect { case a if a.at >= since => a.hp }.sum

  /** by 从 since 起动过我（掉没掉血都算） */
  def struck(by: ActorId, since: Millis): Boolean = log.exists(a => a.by == by && a.at >= since)

  /** 从 since 起 houses 里哪一家动过我 */
  def byAny(houses: Set[House], since: Millis): Boolean = log.exists(a => a.at >= since && houses(a.house))

  /** 从 since 起动过我的各家 */
  def houses(since: Millis): Iterator[House] = log.iterator.collect { case a if a.at >= since => a.house }

object Grudge:
  /** 记多久：最后一次挨打后 30 秒（原版 LastHiter 过 30 秒清掉，BaseObject.Base.cs；world.tsv 的 grudgeMs） */
  def Ms: Long = mir.tuning.Tuning.current.world(mir.tuning.WorldParams.grudgeMs)

/**
 * NPC：商人、仓库……（一行 npcs.tsv，#1829）。defn 是现在生效的那一行：换表时位置没变的就地换成新行（开场白、外观、功能当场生效），
 * 挪了位置的整个换成新的 NPC（见 Spawner.retune）。
 */
final class Npc(id: ActorId, initial: MerchantDef, now: Millis) extends Actor(id, initial.at, Dir.Down, now):
  private var row: MerchantDef = initial
  def defn: MerchantDef        = row
  def ref: MerchantRef         = row.ref
  private[world] def renew(d: MerchantDef): Unit = row = d
  def maxHp: Int   = 1
  def ac: Span     = Span.zero
  def mac: Span    = Span.zero
  def agility: Int = 0
  def magicAvoid: Int = 0
  def poisonAvoid: Int = 0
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

/**
 * 地上的东西；warden 是掉落保护的归属者角色名（怪掉的、人机死了掉的才有）。保护到「掉下的时刻 + 现在表里的 lootWardMs」，
 * 和留多久（itemKeepMs）一样按现在的表现算，换表后已在地上的也跟着变（#1586）。
 */
final case class GroundItem(id: GroundId, cell: Cell, loot: Loot, droppedAt: Millis, warden: Option[String] = None):
  def ward: Option[Ward] = warden.map(Ward(_, droppedAt + mir.rules.Rates.lootWardMs))
  def view: GroundView = GroundView(id, cell, loot.thing, ward)

