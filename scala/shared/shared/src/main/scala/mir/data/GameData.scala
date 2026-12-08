package mir.data

import mir.core.*
import mir.model.{Job, MonsterKind}
import zio.json.*
import zio.json.ast.Json

/**
 * 游戏数据（public/assets/data/game.json，tools/build_data.py 从 1.76 数据表编译）解码成的不可变定义。
 * 字段名照 game.json（tools/build_data.py 写出）；JVM 和 JS 共用这一份解码。
 */

/** 一个闭区间数值，数据表里写成 [下限, 上限]（攻击、防御等）。 */
final case class Span(lo: Int, hi: Int):
  def +(o: Span): Span = Span(lo + o.lo, hi + o.hi)

object Span:
  val zero: Span = Span(0, 0)
  given JsonCodec[Span] = JsonCodec[(Int, Int)].transform({ case (a, b) => Span(a, b) }, s => (s.lo, s.hi))

/** 地图属性（数据表 MapInfo 的标记）。 */
enum MapFlag:
  case Day, Dark, Fight, NoRecall, NoRandomMove, NoPositionMove, NeedHole, Mine
  /** 不能用药（原版 NODRUG；本服用在试炼房，#1515） */
  case NoDrug
  /** 试炼房（本服加，#1515）：一间一张图，同时只给一个挑战者用，见 mir.rules.TrialRules */
  case Trial
  /** 断线重连回到别处：括号里是回到的地图（数字是原版的城编号） */
  case NoReconnect(back: String)

object MapFlag:
  private val Reconnect = """NORECONNECT\((.*)\)""".r

  def parse(token: String): Either[String, MapFlag] = token match
    case "DAY"            => Right(Day)
    case "DARK"           => Right(Dark)
    case "FIGHT"          => Right(Fight)
    case "NORECALL"       => Right(NoRecall)
    case "NORANDOMMOVE"   => Right(NoRandomMove)
    case "NOPOSITIONMOVE" => Right(NoPositionMove)
    case "NEEDHOLE"       => Right(NeedHole)
    case "MINE"           => Right(Mine)
    case "NODRUG"         => Right(NoDrug)
    case "TRIAL"          => Right(Trial)
    case Reconnect(back)  => Right(NoReconnect(back))
    case other            => Left(s"未知地图标记：$other")

  def render(f: MapFlag): String = f match
    case NoReconnect(back) => s"NORECONNECT($back)"
    case other             => other.toString.toUpperCase

  /** 数据表里一格字符串，空白分隔多个标记。 */
  val setCodec: JsonCodec[Set[MapFlag]] = JsonCodec.string.transformOrFail(
    s =>
      s.split("\\s+").iterator.filter(_.nonEmpty).foldLeft[Either[String, Set[MapFlag]]](Right(Set.empty)) { (acc, t) =>
        acc.flatMap(set => parse(t).map(set + _))
      },
    _.toList.map(render).sorted.mkString(" ")
  )

final case class MapDef(
    id: MapId,
    /** 素材名：assets/map/<asset>.bin、assets/ground/<asset>/；内容相同的地图共用一份 */
    asset: String,
    title: String,
    flags: Set[MapFlag],
    width: Int,
    height: Int
):
  def has(f: MapFlag): Boolean = flags.contains(f)

object MapDef:
  private given JsonCodec[Set[MapFlag]] = MapFlag.setCodec
  given JsonCodec[MapDef]               = DeriveJsonCodec.gen

/**
 * 门在地上的样子：原版有的门不是地图里画好的楼梯口、洞口，而是事件留在地上的东西，地图图块里没有，
 * 由客户端在门那格补画，好让玩家看得见门在哪（#1322）。图号见客户端 Frames.gateLook。
 */
enum GateLook:
  /** 尸王钻出地面留下的坑（幻境六层去七层：原版踩石墓尸王的坑；原版 ClEvent.pas ET_DIGOUTZOMBI） */
  case ZombiePit

object GateLook:
  given JsonCodec[GateLook] = EnumCodec.byName(
    values,
    { case ZombiePit => "zombie-pit" }
  )

/** 地图之间的通道：踩到 from 图的 (x, y) 就到 to 图的 (tx, ty)；look 是门那格要补画的东西（没有就是地图本身画着门）。 */
final case class RouteDef(from: MapId, x: Int, y: Int, to: MapId, tx: Int, ty: Int, look: Option[GateLook] = None):
  def at: Cell     = Cell(x, y)
  def target: Cell = Cell(tx, ty)

object RouteDef:
  given JsonCodec[RouteDef] = DeriveJsonCodec.gen

/** 守卫：固定站位的怪物（卫士、弓箭手）。 */
final case class GuardDef(monster: MonsterName, map: MapId, x: Int, y: Int, direction: Dir):
  def at: Cell = Cell(x, y)

object GuardDef:
  given JsonCodec[GuardDef] = DeriveJsonCodec.gen

/** 商人做什么：卖东西、仓库、武器升级、试炼房（#1515，本服加）、卧龙山庄门口（卧龙笔记，#1570，本服加）、雇佣兵（#1712，本服加）。 */
enum MerchantService:
  /** Guild：行会管理员（#1603，建行会、申请行会战，原版 TGuildOfficial） */
  /** Hire：雇佣兵头领（#1712，本服加）；Bounty：赏金使者（#1723，本服加，悬赏和公告板） */
  /** Poker：赌桌（#1774，本服加，德州扑克） */
  /** Exchange：交易所（#1776，本服加，各城一个：挂单、搜索、购买，卖家不在线也能成交） */
  case Shop, Storage, WeaponUpgrade, Trial, Manor, Guild, Hire, Bounty, Poker, Exchange

object MerchantService:
  given JsonCodec[MerchantService] = EnumCodec.byName(
    values,
    {
      case Shop          => "shop"
      case Storage       => "storage"
      case WeaponUpgrade => "weapon-upgrade"
      case Trial         => "trial"
      case Manor         => "manor"
      case Guild         => "guild"
      case Hire          => "hire"
      case Bounty        => "bounty"
      case Poker         => "poker"
      case Exchange      => "exchange"
    }
  )

/** 商品：名字、库存、补货间隔。 */
final case class GoodsDef(name: ItemName, stock: Int, minutes: Int)

object GoodsDef:
  given JsonCodec[GoodsDef] = DeriveJsonCodec.gen

final case class MerchantDef(
    map: MapId,
    x: Int,
    y: Int,
    name: String,
    appearance: Int,
    castle: Int,
    service: MerchantService,
    /** 收购哪些种类（StdMode）的物品 */
    @jsonField("item_modes") itemModes: List[Int],
    goods: List[GoodsDef]
):
  def at: Cell = Cell(x, y)

/** 会不会强化装备见 mir.rules.Forge.offeredBy（哪些商店算铁匠铺在 economy.tsv，#1582、#1661） */
object MerchantDef:
  given JsonCodec[MerchantDef] = DeriveJsonCodec.gen

/**
 * 一种物品（#1541 起整行来自物品表 tables/items.tsv，见 mir.tuning.ItemTable；查物品用 Catalog.item）。
 * 用途（kind）、属性（effects，一列一个真实属性，#1655）和穿戴要求是表里直接写的；其余字段沿用 1.76 StdItems 的含义：
 * mode=StdMode（男女装、商店收不收、声音、极品掷哪个部位、武器升级收哪些首饰；不再决定属性怎么读），
 * shape=Shape（衣服、武器的外观），look=图标号，dura=持久（原版单位）。原版的 AniCount（捆装里装什么）写进了 kind，Source 不用。
 */
final case class ItemDef(
    /** 原版数据表的物品号（本服加的从 2000 起），只用来排序和对照 */
    id: Int,
    name: ItemName,
    kind: ItemKind,
    mode: Int,
    shape: Int,
    /** 穿上后身上叠画的特效（翅膀）：原版 HumEffect 图库的套号（1 起，同原版客户端 m_btEffect），没有就 None（#1769） */
    humEffect: Option[Int],
    weight: Int,
    look: Int,
    dura: Int,
    /** 穿上加的属性（物品表各属性列；消耗品的药效写在 kind，不在这里） */
    effects: ItemEffects,
    requirement: Requirement,
    price: Int
)

/**
 * 一种怪（#1540 起整行来自怪物表 tables/monsters.tsv，见 mir.tuning.MonsterTable；查怪用 Catalog.monster）。
 * 原版数据表里本服用不到的列（MP、MC、SC、WalkStep、WaLkWait、ViewRange）没搬；Race 拆成了行为（behavior）和守卫两列，CoolEye 只看有没有（seesInvisible）。
 */
final case class MonsterDef(
    name: MonsterName,
    /** 显示的名字（带数字后缀的变体显示本名，如 僵尸10 显示成 僵尸1；原版 monster_display_names） */
    display: MonsterName,
    /** 画法（原版 RaceImg）：客户端按它选画法和动作表（MonsterLook、Catalog.actions） */
    raceImg: Int,
    /** 外观（原版 Appr）：图库、起始帧、叫声 */
    appr: Int,
    level: Int,
    exp: Int,
    hp: Int,
    ac: Span,
    mac: Span,
    dc: Span,
    /** 敏捷 */
    speed: Int,
    /** 准确 */
    hit: Int,
    walkSpeed: Int,
    attackSpeed: Int,
    /** 看得见隐身的人（原版 CoolEye > 0） */
    seesInvisible: Boolean,
    /** 类别（技能伤害比例、圣言术、不死系标记，#1539） */
    kind: MonsterKind,
    behavior: Behavior,
    /** 是守卫的话是哪一种（决定主动打谁） */
    guard: Option[GuardKind],
    /** 守卫会不会主动去打这种怪（它是野怪或宝宝时） */
    guardPrey: GuardPrey,
    /** 对什么免疫（怪物表「免疫」列，#1759） */
    wards: Set[Ward] = Set.empty
):
  /**
   * 守卫（见到怪就打，平时不打玩家；玩家亲手选中能打它，打了它会还手，见 Look.attackable）。原版按 Race 认（OpenMir2 Race.cs：11 Supreguard、
   * 12 Petsupreguard、20 ArcherPolice、112 ArcherGuard），#1540 起写在怪物表「守卫」列。早期单机版按名字带「卫士」认，把沃玛卫士、祖玛卫士也当成了守卫。
   */
  def isGuard: Boolean = guard.isDefined
  /** 图库（原版 aGetMonImg） */
  def lib: String = MonsterLook.lib(appr)
  /** 图库里的起始帧（原版 GetOffset） */
  def offset: Int = MonsterLook.offset(appr)

/**
 * 守卫种类，原版按 Race 分（#1540 起写在怪物表「守卫」列），决定主动去打谁（被打了记仇还手各种一样，见 Hostility）。
 * 打不打某只野怪、宝宝看那种怪的 GuardPrey（宝宝按它原本那种怪算，诱惑来的鸡鹿不打）。
 */
enum GuardKind(val label: String):
  /** 卫士、带刀护卫（Race 11，ObjGuard.pas TSuperGuard：AttackPet=True）：GuardPrey.All 的怪都打，宝宝也打。 */
  case Blade extends GuardKind("刀卫")
  /** Race 12（TPetSuperGuard：AttackPet=False）：GuardPrey.All 的野怪打，宝宝只打正把它当目标的。现有数据里没有。 */
  case PetSparing extends GuardKind("刀卫不砍宝宝")
  /** 弓箭守卫、弓箭手（Race 112 ArcherGuard、20 ArcherPolice）：不打宝宝；野怪沿用旧规则（鸡鹿羊以外都打）。 */
  case Archer extends GuardKind("弓箭卫")

  /** 主动去打这只野怪 */
  def huntsWild(prey: GuardPrey): Boolean = this match
    case Blade | PetSparing => prey == GuardPrey.All
    case Archer             => prey != GuardPrey.Nobody

  /** 主动去打这只宝宝：targetsMe 是它正把这个守卫当目标。 */
  def huntsPet(prey: GuardPrey, targetsMe: Boolean): Boolean = this match
    case Blade      => prey == GuardPrey.All
    case PetSparing => prey == GuardPrey.All && targetsMe
    case Archer     => false

/**
 * 守卫会不会主动去打这种怪（怪物表「守卫主动打」列，#1540）。原版按 Race 分档：SuperGuard.Run 只认 Race ≥ 80（RC_MONSTER），
 * 弓箭守卫认 Race > 52（GuardUnit.CanPassiveAttack 以外）。
 */
enum GuardPrey(val label: String):
  /** 原版 Race ≥ 80 的怪：守卫都打（刀卫连这种宝宝也打） */
  case All extends GuardPrey("")
  /** 狼、练功师（Race 53、55）：只有弓箭卫打 */
  case ArcherOnly extends GuardPrey("只弓箭卫")
  /** 鸡、鹿、羊、护卫和守卫自己（Race ≤ 52）：守卫都不打 */
  case Nobody extends GuardPrey("不打")

/** 技能三个等级各自的数值（升级要的人物等级、要的熟练度）。 */
final case class SkillTiers(lv1: Int, lv2: Int, lv3: Int):
  /** level 0..2：学到 level+1 级要的数值。 */
  def apply(level: Int): Int = level match
    case 0 => lv1
    case 1 => lv2
    case _ => lv3

  /**
   * 角色 charLevel 级时这个技能最高能练到几级：不到一级等级学不了（空）；够了几档等级就能练到几级
   * （和玩家同一条规矩：学书要一级等级，练到 n 级要 needLevel(n−1)，见 mir.world.Combat 练技能）。人机照它学新技能（#1772）。
   */
  def reachable(charLevel: Int): Option[Int] =
    Option.when(charLevel >= lv1)(List(lv1, lv2, lv3).count(_ <= charLevel))

/**
 * 一个技能的数据（#1763 起在数值表 tables/magic.tsv，见 mir.tuning.SkillTable；之前在 game.json，照原版 Magic.DB）。
 * effect 是原版 Effect：技能图标 magicon 第 effect×2 张、施法时的起手特效号。
 */
final case class SkillDef(
    id: SkillId,
    name: String,
    job: Job,
    effect: Int,
    spell: Int,
    power: Span,
    defSpell: Int,
    defPower: Span,
    needLevel: SkillTiers,
    train: SkillTiers,
    /** 毫秒 */
    delay: Int
)

/** 原版动作表一项：起始帧、帧数、每方向跳过帧、每帧毫秒、移动用 tick。 */
final case class ActionInfo(start: Int, frames: Int, skip: Int, frameTime: Int, useTick: Int)

object ActionInfo:
  given JsonCodec[ActionInfo] = JsonCodec[(Int, Int, Int, Int, Int)].transform(
    { case (a, b, c, d, e) => ActionInfo(a, b, c, d, e) },
    i => (i.start, i.frames, i.skip, i.frameTime, i.useTick)
  )

final case class MonsterActionTable(
    @jsonField("ActStand") stand: ActionInfo,
    @jsonField("ActWalk") walk: ActionInfo,
    @jsonField("ActAttack") attack: ActionInfo,
    @jsonField("ActCritical") critical: ActionInfo,
    @jsonField("ActStruck") struck: ActionInfo,
    @jsonField("ActDie") die: ActionInfo,
    @jsonField("ActDeath") death: ActionInfo
)

object MonsterActionTable:
  given JsonCodec[MonsterActionTable] = DeriveJsonCodec.gen

/**
 * 画法（RaceImg）→ 动作表名（原版 Actor.pas GetRaceByPM，tools/monact.json 原样）：画法 50 的按外观（Appr）分，没列的用 race50Default；
 * 其余按画法，没列的没有动作表（画不出来）。
 */
final case class MonsterActs(byRaceImg: Map[Int, String], race50: Map[Int, String], race50Default: String):
  def of(raceImg: Int, appr: Int): Option[String] =
    if raceImg == 50 then Some(race50.getOrElse(appr, race50Default)) else byRaceImg.get(raceImg)

object MonsterActs:
  given JsonCodec[MonsterActs] = DeriveJsonCodec.gen

/**
 * 物品不在游戏数据里，在数值表 tables/items.tsv（#1541，见 mir.tuning.ItemTable）。
 * 怪物不在游戏数据里，在数值表 tables/monsters.tsv（#1540，见 mir.tuning.MonsterTable）；掉率在 tables/drops.tsv（#1520，见 mir.tuning.DropTable）。
 * 刷怪点不在游戏数据里，在数值表 tables/spawns.tsv（#1528，见 mir.tuning.SpawnTable）；传送菜单也是，在 tables/teleports.tsv（#1532，见 mir.tuning.TeleportTable）。
 * 本服的地图规矩（安全区、城、试炼出口、图鉴栏目）在 tables/maps.tsv（#1544，见 mir.tuning.MapTable），原来的 regions（图鉴的地区分组）删了。
 * 技能不在游戏数据里，在数值表 tables/magic.tsv（#1763，见 mir.tuning.SkillTable）；旧的 game.json 里的 skills 解码时忽略。
 */
final case class GameData(
    maps: List[MapDef],
    routes: List[RouteDef],
    guards: List[GuardDef],
    merchants: List[MerchantDef],
    /** 地图 → 小地图图号 */
    minimaps: Map[MapId, Int],
    monsterActions: Map[String, MonsterActionTable],
    /** 画法、外观 → 用哪张动作表（原版 GetRaceByPM，tools/monact.json） */
    monsterActs: MonsterActs
):
  /** 全部试炼房：标了 TRIAL 的图，按编号排 */
  def trialRooms: Vector[MapId] = maps.filter(_.has(MapFlag.Trial)).map(_.id).sortBy(_.value).toVector

object GameData:
  given JsonCodec[GameData] = DeriveJsonCodec.gen

  def decode(json: String): Either[String, GameData] = json.fromJson[GameData]

  /** 先解析成 JSON 树再解码（给已经拿到 Json 的调用方）。 */
  def decode(json: Json): Either[String, GameData] = json.as[GameData]
