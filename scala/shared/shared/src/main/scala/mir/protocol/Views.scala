package mir.protocol

import mir.core.*
import mir.data.Span
import mir.model.*
import mir.rules.{Pk, PkStanding, Rival, SafeZone, Side, Stats, Ward}
import zio.json.*

/** 协议里用到的「看到的东西」：服务端只发客户端画面和界面需要的，不发怪物的内部状态。 */

/** 一个对象长什么样。 */
enum Look:
  /** 玩家：名字、职业、性别、发型，武器和衣服（物品名，客户端查数据表取外观图号），PK 身份（名字颜色，#1225） */
  case Human(
      name: String,
      job: Job,
      sex: Sex,
      hair: Int,
      weapon: Option[ItemName],
      dress: Option[ItemName],
      pk: PkStanding = PkStanding.Clean,
      /** 自己站哪一边：真人是 People，人机是它那档的阵营（#1440、#1743）；有主人时看主人那边（见 allegiance） */
      camp: Camp = Camp.People,
      /** 画面放大（百分数，100 = 原大）：卧龙山庄越往里的人机越大（#1570）；只改画法，不改占格 */
      scale: Int = Look.FullScale,
      /** 行会名和头衔（#1603，原版名字下一行「行会名[头衔]」），没入会为空 */
      guild: Option[GuildTag] = None,
      /** 等级：锁定别的人物时信息卡标题写「名字  职业  N 级」（#1623）；升级后 look 变了，Visibility 照常推 LookChanged */
      level: Int = 1,
      /** 主人（#1709：有主人的人机，如雇佣兵）：站主人那一边、PK 算主人的；没主人为空 */
      liege: Option[Liege] = None
  )
  /**
   * 怪物（含守卫、宝宝）：种类、藏身状态；pet 是宝宝的主人（野怪没有）；mood 是被定住/发狂（名字变色）；
   * stats 是这只怪此刻实际的等级、攻防、经验（锁定卡显示，#1890）。
   */
  case Monster(kind: MonsterName, cover: Cover, pet: Option[PetView], stats: MonsterStats, mood: Mood = Mood.Calm)
  /** NPC：merchant 是 game.json merchants 里的下标（客户端据此取名字、外观、商品） */
  case Npc(merchant: MerchantRef)

  /**
   * 站哪一边（真人一边、人机一边；#1709 起和「谁在操控」分开）：有主人的（宝宝、有主人的人机）看主人那一边，
   * 没主人的人物看自己由谁操控；野怪、守卫、NPC 没有。
   */
  def allegiance: Option[Camp] = this match
    case h: Human   => Some(h.liege.fold(h.camp)(_.camp))
    case m: Monster => m.pet.map(_.camp)
    case _: Npc     => None

  /**
   * 真人本人：由真人操控、没主人的人物。组队、私聊、交易、行会名和行会关系色只对他们（人机、雇佣兵、怪、NPC 都不是）。
   * 客户端判「是不是人」都用它（#1737：原来各处直接比 pilot）。
   */
  def isPerson: Boolean = this match
    case h: Human => h.camp == Camp.People && h.liege.isEmpty
    case _        => false

  /** 站人机一边（没主人的人机、它们的宝宝）：客户端画成人机色、锁定卡当敌人（#1737） */
  def botSide: Boolean = allegiance.exists {
    case Camp.Bots(_) => true
    case Camp.People  => false
  }

  /** 阵营（NPC 没有）：站了边的按那一边（真人一边、人机的某个阵营，#1542、#1709、#1743），其余按怪；isGuard 认哪种怪是守卫（数据表 Catalog.isGuard）。 */
  def side(isGuard: MonsterName => Boolean): Option[Side] = allegiance match
    case Some(Camp.People)  => Some(Side.Players)
    case Some(Camp.Bots(c)) => Some(Side.Bots(c))
    case None =>
      this match
        case m: Monster if isGuard(m.kind)      => Some(Side.Guards)
        case m: Monster if m.mood == Mood.Crazy => Some(Side.Crazy)
        case _: Monster                         => Some(Side.Wild)
        case _                                  => None

  /** 主人：宝宝的、有主人的人机的（#1709）；野怪、没主人的人物、NPC 没有。 */
  def master: Option[ActorId] = backer.map(_._1)

  /** 有主人的看主人（编号、角色名）：PK 时「打的是谁的人」按它认（Look.modeAllows） */
  private[protocol] def backer: Option[(ActorId, String)] = this match
    case h: Human   => h.liege.map(l => l.id -> l.name)
    case m: Monster => m.pet.map(p => p.master -> p.masterName)
    case _: Npc     => None

  /** 挡不挡玩家走路：人物穿怪（#1240），怪（含宝宝、守卫）不挡，玩家和 NPC 挡。服务端 Placement.walkableFor 同一条。 */
  def blocksPlayers: Boolean = this match
    case _: Monster => false
    case _          => true

  /** 露在外面打得到（埋着的、石像打不到）。 */
  def exposed: Boolean = this match
    case m: Monster => m.cover == Cover.Open
    case _          => true


/**
 * 一只怪此刻实际的数（锁定卡显示）：和现在的怪物表不一定一样，所以由服务端发，变了随外观变化一起更新。
 * - 野怪：刷出那一刻按当时怪物表那一行定下，之后换表不回改（#1890：换表后锁定卡原来照新表显示，和它实际打人对不上）；
 * - 宝宝：召唤的按召唤时主人的技能等级和道术放大过（#1232、#1827），防御类法术加成也算在内。
 * exp 是此刻打死它给的经验（已乘全局经验倍率和僵尸复活减半，同 Rates.killExp）。
 */
final case class MonsterStats(level: Int, dc: Span, ac: Span, mac: Span, exp: Exp)

object MonsterStats:
  given JsonCodec[MonsterStats] = DeriveJsonCodec.gen

/**
 * 宝宝（召唤的或诱惑来的）的主人：masterName 是主人的角色名，头顶和锁定卡显示「怪名(主人名)」（#1409）。
 * camp 是主人站的那一边（Liege.camp；#1737 前叫 pilot，实为阵营）。实际攻防在 Look.Monster.stats（#1890 前在这里）。
 */
final case class PetView(
    master: ActorId, masterName: String, camp: Camp = Camp.People
):
  /** 显示的名字：怪名后面括号带主人名，不加空格（原版 TBaseObject.GetShowName：Result + '(' + m_Master.m_sCharName + ')'） */
  def label(kind: String): String = s"$kind($masterName)"

object PetView:
  given JsonCodec[PetView] = DeriveJsonCodec.gen

object Look:
  given JsonCodec[Look] = DeriveJsonCodec.gen

  /** 原大（Human.scale 的单位：百分数） */
  val FullScale = 100

  /**
   * 长这样的 a 会不会把长这样的 b 当目标：a 的阵营见了 b 的阵营就打（有方向，敌我表 Side.stance）、b 露在外面。
   * 服务端结算和客户端选目标共用；死活、是不是同一个、记仇由调用方看（外观里没有）。
   */
  def hostile(a: Look, b: Look, isGuard: MonsterName => Boolean): Boolean =
    b.exposed && bySide(a.side(isGuard), b.side(isGuard), b)

  private def bySide(sa: Option[Side], sb: Option[Side], b: Look): Boolean =
    ((sa, b) match
      // 守卫见了红名就砍（#1225，原版 SuperGuard.Run / GuardUnit.IsProperTarget：PKLevel >= 2）
      case (Some(Side.Guards), h: Human) if h.pk == PkStanding.Red => true
      case (Some(x), _)                                            => sb.exists(Side.attacks(x, _))
      case _                                                       => false)

  /**
   * PK（#1225）：长这样的 a 在地形上打不打得到 b——a 是玩家，b 是玩家或宝宝（含自己的），双方都在安全区外
   * （原版 IsProtectTarget；打宝宝看宝宝站在哪，同原版 IsProperTarget）。
   * 攻击模式（#1438，Pk.allows：队友、红名、自己的宝宝）要知道组队和宝宝主人的名字颜色，外观里没有，由调用方另加：
   * 服务端 Justice.duel、客户端 GameClient.canAttack。
   */
  def duel(map: MapId, a: Look, aCell: Cell, b: Look, bCell: Cell): Boolean =
    // 只在真人一边（玩家和他们的随从）之间，而且出手的是没主人的真人：人机（#1440）是怪，不走 PK；随从打人另看护主（Justice.defends）
    val kinds = a match
      case h: Human => h.liege.isEmpty && a.allegiance.contains(Camp.People) && b.allegiance.contains(Camp.People)
      case _        => false
    kinds && !SafeZone.covers(map, aCell) && !SafeZone.covers(map, bCell)

  /**
   * 安全区停战（#1737 人机一边不打城里的人，用户 12-07 #1740 定成对称、同玩家之间 duel 的规矩）：a、b 有一方是不碰安全区的阵营
   * （人机一边，Side.shunsSafeZone），任一方站在安全区里，就互相打不着——自动找目标、范围攻击、还手、亲手打都不算。
   * 服务端 Hostility（isEnemy、canAttack）和客户端 GameClient（isEnemy、canAttack）共用。
   */
  def truce(map: MapId, a: Look, aCell: Cell, b: Look, bCell: Cell, isGuard: MonsterName => Boolean): Boolean =
    (shunsSafeZone(a, isGuard) || shunsSafeZone(b, isGuard)) && (SafeZone.covers(map, aCell) || SafeZone.covers(map, bCell))

  private def shunsSafeZone(a: Look, isGuard: MonsterName => Boolean): Boolean = a.side(isGuard).exists(Side.shunsSafeZone)

  /**
   * 长这样的 a 能不能亲手打长这样的 b：敌对的，或者是玩家打守卫（#1205，同原版：守卫能选中来打，挨了打会还手）。
   * 只管玩家亲手选的单个目标（锁定后攻击键、单体技能、普攻）；范围攻击、自动找怪、宝宝仍只认 hostile，不会顺手打到守卫。
   */
  def attackable(a: Look, b: Look, isGuard: MonsterName => Boolean): Boolean =
    hostile(a, b, isGuard) || (a.isInstanceOf[Human] && b.exposed && b.side(isGuard).contains(Side.Guards))

  /**
   * 自己人（治疗、加防的对象）：有人操控的（玩家、宝宝）且 a 不把它当敌人（Look.hostile：真人和人机两边）。
   * 服务端 SpellCtx.isFriend（含自己）和客户端锁定（不含自己）共用；死活、是不是自己由调用方看。
   */
  def ally(a: Look, b: Look, isGuard: MonsterName => Boolean): Boolean =
    b.allegiance.isDefined && !hostile(a, b, isGuard)

  /**
   * 玩家 me 的攻击模式让不让打 b（玩家或宝宝，#1438，规则在 Pk.allows）：服务端 Justice.permits 和客户端锁定共用，
   * 两边只各自提供队友名单（mate，按角色名）、本会和联盟行会的人（kin，按角色名，#1603）和按编号找人（lookOf：服务端找本图上的玩家，客户端找视野里的）。
   * b 背后的人：没主人的玩家是他自己，宝宝、有主人的人机是外观上的主人（#1709）；红名看背后那人的外观，找不到（主人不在本图/视野）当不是红名。
   */
  def modeAllows(
      mode: AttackMode, meId: ActorId, me: Look, bId: ActorId, b: Look,
      mate: String => Boolean, kin: String => Boolean, lookOf: ActorId => Option[Look]
  ): Boolean =
    def red(l: Look) = l match
      case h: Human => h.pk == PkStanding.Red
      case _        => false
    def other(id: ActorId, name: String) = if id == meId then Rival.Myself else Rival.Other(mate(name), lookOf(id).exists(red), kin(name))
    val rival = b match
      case h: Human   => h.backer.fold(other(bId, h.name))(other.tupled)
      case m: Monster => m.backer.fold(Rival.Other(mate = false, red = false))(other.tupled)
      case _: Npc     => Rival.Other(mate = false, red = false)
    Pk.allows(mode, red(me), rival)

/** 一个动作：种类、开始时刻、持续多久；移动的起点；攻击的种类；施法的特效编号。 */
final case class ActionView(
    kind: ActKind,
    startedAt: Millis,
    duration: Int,
    from: Option[Cell] = None,
    hit: Option[HitStyle] = None,
    spellEffect: Option[Int] = None
)

object ActionView:
  given JsonCodec[ActionView] = DeriveJsonCodec.gen

/** 对象进入视野时的全貌；afflictions 是身上看得见的中毒、麻痹（锁定卡列出、身子按它染色），auras 是身上的光效（魔法盾）。 */
final case class ActorView(
    id: ActorId,
    look: Look,
    cell: Cell,
    dir: Dir,
    hp: Hp,
    maxHp: Hp,
    action: ActionView,
    dead: Boolean,
    afflictions: Set[Affliction] = Set.empty,
    auras: Set[Aura] = Set.empty,
    /**
     * 怪的归属者（#1158，Vitals.claimant：先打出血、还没停手超过 6 秒的玩家）。客户端挂机（#1483）据此不抢别人在打的怪；
     * 别的对象恒为空
     */
    claim: Option[ActorId] = None,
    /** 治愈术还没回完的量（待回治疗量）：客户端自动治愈术（#1483）把它算进血里，免得重复治 */
    mending: Int = 0
)

object ActorView:
  given JsonCodec[ActorView] = DeriveJsonCodec.gen

/**
 * 地上的东西：一件物品或一堆金币。物品带极品附加（#1191，有就是极品，名字换色）：
 * 客户端拿它和自己身上的比，比身上的强的名字另换一种颜色（#1200）。
 */
enum GroundThing:
  case Item(name: ItemName, bonus: Option[ItemBonus] = None)
  case Coins(amount: Gold)

object GroundThing:
  given JsonCodec[GroundThing] = DeriveJsonCodec.gen

final case class GroundView(
    id: GroundId, cell: Cell, thing: GroundThing,
    /** 掉落保护（#1158）：保护期内只有归属者和队友捡得起；客户端自动捡物（#1483）据此跳过捡不起的 */
    ward: Option[Ward] = None
)

object GroundView:
  given JsonCodec[GroundView] = DeriveJsonCodec.gen

/**
 * 查看别的玩家的装备（#1263，原版 SM_SENDUSERSTATE / TUserStateInfo）：点那一刻的快照——名字（按 PK 身份上色）、
 * 性别发型（画人形）、身上穿戴的各件（含极品附加、耐久），不含包裹；行会名和头衔（#1603，原版 GuildName / GuildRankName）。
 */
final case class InspectView(name: String, sex: Sex, hair: Int, pk: PkStanding, worn: Map[EquipSlot, ItemInstance], guild: Option[GuildTag] = None)

object InspectView:
  given JsonCodec[InspectView] = DeriveJsonCodec.gen

/** 地上持续的法术一格（火墙、困魔咒光圈）：进视野时发，没了发消失（原版 ClEvent）。 */
final case class FieldView(id: FieldId, cell: Cell, kind: FieldKind)

object FieldView:
  given JsonCodec[FieldView] = DeriveJsonCodec.gen

/** 特效放在哪：某一格，或跟着某个对象。 */
enum Anchor:
  case OnCell(cell: Cell)
  case OnActor(id: ActorId)

object Anchor:
  given JsonCodec[Anchor] = DeriveJsonCodec.gen

/**
 * 特效：图库 + 起始帧 + 帧数，放在格子或对象身上，可从 from 飞到 at。
 * dirStride：飞行特效每个方向的帧组间隔（如火球 10 帧一组）。
 */
final case class EffectView(
    lib: String,
    start: Int,
    frames: Int,
    frameTime: Int,
    at: Anchor,
    from: Option[Cell] = None,
    dir: Option[Dir] = None,
    dirStride: Option[Int] = None,
    blend: Boolean,
    startedAt: Millis,
    duration: Int
)

object EffectView:
  given JsonCodec[EffectView] = DeriveJsonCodec.gen

/** 系统提示的颜色：普通、好事、坏事、物品。 */
enum Tone:
  case System, Good, Bad, Item

object Tone:
  given JsonCodec[Tone] = EnumCodec.byName(values, _.toString)

/**
 * 「不行」是哪一类（#1492）：Shortage 是自己缺东西（魔法值不够、身上没护身符或药粉），补上之前放多少次都不行；
 * Other 是别的（目标刚死、太远、金币不够……），换个时机或目标就行。挂机据此决定持续施法要不要停。
 */
enum RefuseKind:
  case Shortage, Other

object RefuseKind:
  given JsonCodec[RefuseKind] = EnumCodec.byName(values, _.toString)

/** 聊天：普通说话（附近的人看到）、喊话（全图，原版「!」开头）、组队（全队不管在哪张图，原版「!!」开头，#1220）。 */
enum ChatKind:
  /** Guild：行会聊天（#1603，原版「!~」开头） */
  case Say, Shout, Group, Guild

object ChatKind:
  given JsonCodec[ChatKind] = EnumCodec.byName(values, _.toString)

/**
 * 自己的组队状态（#1220，原版 SM_GROUPMODECHANGED + SM_GROUPMEMBERS）：允许别人拉我进组的开关、
 * 所在小组的成员名字（第一个是队长，按入队先后；没组队为空）。
 */
final case class GroupView(allowGroup: Boolean = false, members: List[String] = Nil):
  def leader: Option[String]          = members.headOption
  def isLeader(me: String): Boolean   = leader.contains(me)
  def has(name: String): Boolean      = members.contains(name)

object GroupView:
  given JsonCodec[GroupView] = DeriveJsonCodec.gen

/** 一个队友现在在哪（#1621，原版没有）：名字、所在的图、格子。不管多远、在不在同一张图都报。 */
final case class MatePlace(name: String, map: MapId, at: Cell)

object MatePlace:
  given JsonCodec[MatePlace] = DeriveJsonCodec.gen

/** 头顶、查看装备里显示的行会名和头衔（#1603）。 */
final case class GuildTag(guild: String, title: String):
  /** 原版 GetShowName 的第二行：行会名[头衔] */
  def label: String = s"$guild[$title]"

object GuildTag:
  given JsonCodec[GuildTag] = DeriveJsonCodec.gen

/** 行会里一个人：名字、现在在不在线。 */
final case class GuildMemberView(name: String, online: Boolean)

object GuildMemberView:
  given JsonCodec[GuildMemberView] = DeriveJsonCodec.gen

/** 行会的一个职位：职位号（1 是掌门人，小的排前面）、头衔、这个职位上的人。 */
final case class GuildRankView(rank: Int, title: String, members: List[GuildMemberView])

object GuildRankView:
  given JsonCodec[GuildRankView] = DeriveJsonCodec.gen

/** 和哪个行会在打行会战、打到什么时候（服务端时钟）。 */
final case class GuildWarView(foe: String, endsAt: Millis)

object GuildWarView:
  given JsonCodec[GuildWarView] = DeriveJsonCodec.gen

/**
 * 自己所在的行会（#1603，原版 SM_OPENGUILDDLG + SM_SENDGUILDMEMBERLIST）：行会名、我的职位和头衔、公告（一行一条）、
 * 全部职位和成员（按职位号）、联盟行会、正在打的行会战。上线、任何一项变了（含成员上下线）都发整份。
 */
final case class GuildView(
    name: String,
    rank: Int,
    title: String,
    notice: List[String],
    ranks: List[GuildRankView],
    allies: List[String],
    wars: List[GuildWarView]
):
  /** 我是掌门人（职位 1，原版 IsGuildMaster） */
  def chief: Boolean = rank == mir.rules.GuildRules.ChiefRank
  def members: List[GuildMemberView] = ranks.flatMap(_.members)
  def has(who: String): Boolean = members.exists(_.name == who)
  /** 这个行会是本会或联盟 */
  def kin(guild: String): Boolean = guild == name || allies.contains(guild)
  def atWarWith(guild: String): Boolean = wars.exists(_.foe == guild)

object GuildView:
  given JsonCodec[GuildView] = DeriveJsonCodec.gen

/** 行会发来等我回答的事（#1603：原版要面对面当场成交，本服改成发邀请、对方点同意）。 */
enum GuildOffer:
  /** guild 的掌门人 from 邀请我入会 */
  case Join(guild: String, from: String)
  /** guild 的掌门人 from 提议和我的行会结盟（只发给我方在线的掌门人） */
  case Ally(guild: String, from: String)

  def guild: String
  def from: String

object GuildOffer:
  given JsonCodec[GuildOffer] = DeriveJsonCodec.gen

/** 好友名单上的一个人（#1221）：名字、现在在不在线。 */
final case class FriendView(name: String, online: Boolean)

object FriendView:
  given JsonCodec[FriendView] = DeriveJsonCodec.gen

/** 交易栏一边（#1222）：放了哪些东西（数量是放进去的个数）、多少金币、确认了没有。 */
final case class DealOffer(items: List[ItemInstance] = Nil, gold: Gold = Gold.zero, confirmed: Boolean = false):
  def isEmpty: Boolean = items.isEmpty && gold == Gold.zero

object DealOffer:
  given JsonCodec[DealOffer] = DeriveJsonCodec.gen

/** 交易窗口：和谁交易、我这边、对方那边。 */
final case class DealView(partner: String, mine: DealOffer, theirs: DealOffer)

object DealView:
  given JsonCodec[DealView] = DeriveJsonCodec.gen

/** 德州扑克（#1774）座位上的人这一手的状态：等下一手（牌局中途入座、旁观）、在打、弃牌了、全下了 */
enum PokerSeatState(val label: String):
  case Waiting extends PokerSeatState("等下一手")
  case Playing extends PokerSeatState("")
  case Folded  extends PokerSeatState("弃牌")
  case AllIn   extends PokerSeatState("全下")

object PokerSeatState:
  given JsonCodec[PokerSeatState] = EnumCodec.byName(values, _.toString)

/**
 * 牌桌上一个座位（#1774）：座位号、名字、桌上筹码、这一轮押了多少、状态、看得到的底牌（自己的一直看得到；别人的只在摊牌时亮出来，
 * 亮到下一手发牌）、上一个动作、上一手赢了多少（下一手发牌前一直显示）。
 */
final case class PokerSeatView(
    seat: Int,
    name: String,
    stack: Long,
    bet: Long,
    state: PokerSeatState,
    cards: List[mir.poker.Card] = Nil,
    last: Option[mir.poker.Move] = None,
    won: Long = 0,
    /** 赢的牌型（摊牌赢了的，「一对 K」） */
    hand: Option[String] = None
)

object PokerSeatView:
  given JsonCodec[PokerSeatView] = DeriveJsonCodec.gen

/** 轮到自己时能做什么（#1774）：跟注补多少（0 = 能过牌）、能不能加注、加到多少之间（这一轮自己总共押到多少） */
final case class PokerChoice(call: Long, canRaise: Boolean, minRaiseTo: Long, maxRaiseTo: Long):
  def canCheck: Boolean = call == 0

object PokerChoice:
  given JsonCodec[PokerChoice] = DeriveJsonCodec.gen

/**
 * 我坐的这张德州扑克桌（#1774）：任何一处变了都发整份，离座为空。
 * stake 桌名（poker.tsv），盲注、带入上下限、座位数；you 我的座位号；hand 这一手的编号（发动作时带上，免得点到上一手）；
 * button 庄家座位；board 公共牌；pot 底池（含这一轮押的）；toAct 轮到谁、deadline 他最晚什么时候说话（服务端时钟）；
 * choice 轮到我时能做什么；nextAt 下一手最早什么时候发（等人或两手之间；人不够为空）；minPlayers 几人开局。
 */
final case class PokerView(
    stake: String,
    smallBlind: Long,
    bigBlind: Long,
    minBuyIn: Long,
    maxBuyIn: Long,
    seats: Int,
    minPlayers: Int,
    you: Int,
    sitters: List[PokerSeatView],
    hand: Long,
    playing: Boolean,
    button: Option[Int],
    board: List[mir.poker.Card],
    pot: Long,
    toAct: Option[Int],
    deadline: Option[Millis],
    choice: Option[PokerChoice],
    nextAt: Option[Millis],
    /** 说话时限（毫秒，倒计时条满格）、抽水（万分之几）：服务端照现用的表填，页面不自己读表（#1779，页面的表可能比服务端旧） */
    actMs: Long,
    feeBasis: Int
):
  def me: Option[PokerSeatView] = sitters.find(_.seat == you)

object PokerView:
  given JsonCodec[PokerView] = DeriveJsonCodec.gen

/** 一句私聊是别人发给我的，还是我发出去的（服务端确认送到后回给发的人）。 */
enum WhisperWay:
  case Received, Sent

object WhisperWay:
  given JsonCodec[WhisperWay] = EnumCodec.byName(values, _.toString)

/** 选人界面的一个角色。 */
final case class CharSummary(id: CharId, name: String, job: Job, sex: Sex, level: Int)

object CharSummary:
  given JsonCodec[CharSummary] = DeriveJsonCodec.gen

/** 自己的数值面板：等级、经验、血魔、金币、最终属性。 */
final case class SelfStats(
    level: Int,
    exp: Exp,
    /** 升下一级要的经验（不设等级上限，总有下一级，Leveling.expToNext） */
    expToNext: Exp,
    hp: Hp,
    mp: Mp,
    gold: Gold,
    stats: Stats,
    /** PK 值（#1225，Pk 规则） */
    pkPoints: Int = 0,
    /** 喝下的普通药还在待回血池、待回蓝池里没回的量（mir.rules.Refill，#1728）：挂机自动喝药看它，快回完了才续下一瓶 */
    drugHp: Int = 0,
    drugMp: Int = 0
)

object SelfStats:
  given JsonCodec[SelfStats] = DeriveJsonCodec.gen

/**
 * 自己身上的状态：中毒、魔法盾、隐身、麻痹、神圣战甲术（加防御）、幽灵盾（加魔防）的结束时刻（没有为空）。
 * 魔法盾 #1970 起没有时限，开着时 shieldUntil 是 `Millis.never`。
 */
final case class SelfStatus(
    poison: Option[PoisonKind] = None,
    poisonUntil: Option[Millis] = None,
    shieldUntil: Option[Millis] = None,
    invisibleUntil: Option[Millis] = None,
    paralyzedUntil: Option[Millis] = None,
    acUpUntil: Option[Millis] = None,
    macUpUntil: Option[Millis] = None,
    /** 无极真气加的道术几点到期（#1766，挂机自动无极真气照它补） */
    scUpUntil: Option[Millis] = None,
    /** 上次打架的时刻（随身仓库还要等多久由 mir.rules.PocketStorage 算，#1487） */
    brawlAt: Option[Millis] = None,
    /** 传送戒指几点起能再传（#1975，服务端时钟；没传过为空）：大地图上「传送」按钮显示剩几秒 */
    positionMoveReadyAt: Option[Millis] = None,
    /**
     * 活着的召唤宝宝各占哪个召唤名额（一只一项，含视野外的）：挂机自动召唤照它数。
     * 只数视野里的会把落在身后 15–20 格的宝宝当成没了，反复发注定被拒的召唤、卡住走路（#1511）。
     */
    summoned: List[MonsterName] = Nil,
    /** 雇着的雇佣兵（#1712）：跟在身边的、在外面等的（试炼房），界面上列名字、血条、还剩多久 */
    hirelings: List[HirelingView] = Nil
)

object SelfStatus:
  given JsonCodec[SelfStatus] = DeriveJsonCodec.gen

/**
 * 一个雇佣兵在主人界面上的样子（#1712）：名字、职业、血；endsAt 是跟在身边时几点到期（世界时钟），
 * 在外面等（不计时）时为空、剩多久看 leftMs。
 */
final case class HirelingView(name: String, job: Job, hp: Int, maxHp: Int, endsAt: Option[Millis], leftMs: Long):
  /** 此刻还剩多少毫秒 */
  def left(now: Millis): Long = endsAt.fold(leftMs)(e => math.max(0L, e - now))

object HirelingView:
  given JsonCodec[HirelingView] = DeriveJsonCodec.gen

/** 战士剑术状态：刺杀、半月开关，烈火、逐日（#1764）是否蓄好。 */
final case class SwordState(longHitOn: Boolean, wideHitOn: Boolean, fireReady: Boolean, sunReady: Boolean = false)

object SwordState:
  given JsonCodec[SwordState] = DeriveJsonCodec.gen

/** 可开关的剑术。 */
enum SwordArt:
  /** 刺杀剑术 */
  case LongHit
  /** 半月弯刀 */
  case WideHit

object SwordArt:
  given JsonCodec[SwordArt] = EnumCodec.byName(values, _.toString)


/**
 * 一份悬赏怎么结束的（#1723，用户 12-07 定：三件事先到为准）：
 * Caught 目标被猎人 by 杀了（这个目标身上的悬赏全部结束）；Routed 猎人全死了（目标、他的队友、守卫打死的都算）；Expired 到时间（只算目标在线的时间）；
 * Void 这一档悬赏表里没了（换表删了），作废。
 */
enum BountyOutcome:
  case Caught(by: String)
  case Routed
  case Expired
  case Void

  /** 公告板、通知上的说法（主语是目标） */
  def label: String = this match
    case Caught(by) => s"被${by}杀了"
    case Routed     => "活着，猎人都死了"
    case Expired    => "撑到了时间"
    case Void       => "悬赏作废"

object BountyOutcome:
  given JsonCodec[BountyOutcome] = DeriveJsonCodec.gen

/**
 * 公告板上一份还在追的悬赏（#1723）：目标、雇主、档、职业、雇了几个、还活着几个；leftMs 是此刻还剩多久（只算目标在线的时间），
 * running 是目标此刻在线、正在计时。
 */
final case class BountyOpen(target: String, employer: String, tier: GearTier, job: Job, count: Int, alive: Int, leftMs: Long, running: Boolean)

object BountyOpen:
  given JsonCodec[BountyOpen] = DeriveJsonCodec.gen

/** 公告板上一份结束了的悬赏（#1723）：at 是结束的时刻（服务端时钟） */
final case class BountyDone(target: String, employer: String, tier: GearTier, job: Job, count: Int, outcome: BountyOutcome, at: Millis)

object BountyDone:
  given JsonCodec[BountyDone] = DeriveJsonCodec.gen

/** 赏金使者的公告板（#1723，用户 12-07 定公开、谁都能看）：还在追的（先下的在前），和最近结束的（新的在前） */
final case class BountyBoardView(open: List[BountyOpen], done: List[BountyDone])

object BountyBoardView:
  given JsonCodec[BountyBoardView] = DeriveJsonCodec.gen

/**
 * 交易所里挂着的一单（#1776）：id 认这一单；seller 卖家（角色名）；item 原样那件（极品、强化、持久、一叠几个都在里面）；
 * price 标价（金币总价，买家照它付）；feePct 挂单时的手续费百分数（成交从卖家所得里扣）；until 到这时还没人买就下架退回卖家仓库（服务端时钟）。
 */
final case class LotView(id: Long, seller: String, item: ItemInstance, price: Int, feePct: Int, until: Millis)

object LotView:
  given JsonCodec[LotView] = DeriveJsonCodec.gen

/**
 * 交易所 NPC 那里看到的样子（#1776）：全服所有在卖的（先挂的在前，搜索、分类、排序由页面做），
 * owed 是自己在交易所待领的金币（卖出了、但身上金币放不下，花掉一些后自动到账）。
 */
final case class ExchangeView(lots: List[LotView], owed: Long)

object ExchangeView:
  given JsonCodec[ExchangeView] = DeriveJsonCodec.gen
