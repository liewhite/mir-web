package mir.rules

import mir.core.MonsterName
import mir.data.{GroundFx, MissileFx, MonsterDef, MonsterLook}

/**
 * 怪物行为的描述：按数据表的 Race（服务端怪物类型）决定怎么出招、会不会藏起来、能不能动、附加本领。
 * 出处：ref/Mir176 GameSrv WorldServer.MonGen.cs CreateMonster（Race → 类）与 M2Server/Monster/Monsters 目录下的各类；
 * 按外观（RaceImg）的画法和特效在 mir.data.MonsterLook。照 TS 版 monster_ai.ts 移植，执行在 MonsterAi。
 */

/** 出招方式。 */
enum Strike:
  /** 贴身物理攻击（AtMonster） */
  case Melee
  /** 贴身，伤害按 physical 比例分成物理和魔法（沃玛教主、祖玛教主 HitMagAttackTarget） */
  case Split(physical: Double)
  /** 贴身魔法攻击（火焰沃玛 MagCowMonster） */
  case Magic
  /** 贴身喷气：魔法伤害，有机会麻痹（洞蛆、楔蛾、粪虫 GasAttackMonster） */
  case Gas
  /**
   * 朝前方 2 格喷（SpitSpider.SpitAttack）：判命中的魔法伤害；poison 时打到身上有机会中绿毒（蜘蛛），
   * 大神兽喷火不带毒（TElfWarriorMonster m_boUsePoison = False）。
   */
  case Spit(poison: Boolean)
  /** 不出手（神兽小形态 TElfMonster NoAttackMode：跟着主人走，有仗打就变身，见 Extra.Shapeshift） */
  case Hold
  /** 远程投掷（掷斧骷髅、弓箭手 DualAxeMonster）；poison：打到身上有机会中绿毒（魔龙巨蛾，本服加，#1313） */
  case Missile(range: Int, fly: Option[MissileFx], poison: Boolean = false)
  /** 朝目标方向放一道 8 格电光，线上的都挨打；目标太近会后退（僵尸 LightingZombi） */
  case Lightning
  /**
   * 打范围内所有敌人（赤月恶魔 BigHeart；触龙神 CentipedeKing 附带中毒、麻痹）；
   * mark：出手时在每个挨打的人脚下放的特效（赤月恶魔、千年树妖的地钉，触龙神没有）。
   */
  case Area(range: Int, poison: Boolean, mark: Option[GroundFx] = None)
  /** 贴身自爆（爆裂蜘蛛 ExplosionSpider），活 60 秒也会自爆 */
  case Explode
  /**
   * 守卫（SuperGuard.AttackTarget）：不走动，目标多远都一刀砸上去（原版瞬间挂到目标身后砍一下再回原位），
   * 按攻击力扣防御。多远算掉目标由 MonsterAi.hunt 管（超过 14 格就不追了）。
   */
  case Warp
  /** 不攻击，只放小怪（角蝇巢 BeeQueen、幻影蜘蛛 SpiderHouse）；below：小怪出在脚下一格 */
  case Spawn(child: MonsterName, below: Boolean)

/** 平时藏在哪。 */
enum Hiding:
  case Never
  /** 埋在地下，敌人走近（< comeOut 格）钻出来；目标离开 reach 格就钻回去（食人花 StickMonster） */
  case Burrow(comeOut: Int, reach: Int)
  /** 埋在地下，敌人到 3 格内钻出来，之后一直在外面（僵尸 DigOutZombi） */
  case DigOut
  /** 触龙神：敌人 < 4 格钻出，钻出 10 秒后附近没人就钻回去，钻出时回满血 */
  case Centipede
  /** 石像，敌人到 2 格内醒来；wakeAll 时附近 7 格的石像一起醒（祖玛雕像、祖玛教主） */
  case Statue(wakeAll: Boolean)

/**
 * 附加本领（Boss 等少数怪才有）。每种本领在一只怪身上的状态是 mir.world.ExtraState 里对应的分支，Monster 只存这些状态；
 * 加一种本领：这里加一个分支、ExtraState 加它的状态和初值（ExtraState.initial）、MonsterAi 的本领处理加一个分支。
 */
enum Extra:
  /** 死后几秒原地复活，血上限和经验减半（僵尸 ZilKinZombi） */
  case Revive
  /** 血每掉一档（20%）召一批祖玛怪（祖玛教主） */
  case SummonZuma
  /** 沃玛教主：被围住时瞬移到目标身后；血越少越狂暴（攻速、移速变快） */
  case CowKing
  /**
   * 神兽变身（ObjMon.pas TElfMonster / TElfWarriorMonster）：到时候就原地变成 into 那种怪，主人、宝宝等级、召唤加成、
   * 血量比例带过去。两种形态都按宝宝等级定走路、出手间隔（SpellRules.shinsuWalkMs / shinsuHitMs），出现时从地下钻出来。
   */
  case Shapeshift(into: MonsterName, when: ShiftWhen)

/** 神兽什么时候变身。「有仗打」= 自己有目标，或主人正打着谁、刚挨过别的玩家打（原版 Master.TargetCret / LastHiter）。 */
enum ShiftWhen:
  /** 一有仗打就变（小神兽 → 大神兽） */
  case Engaged
  /** 连续 ms 毫秒没仗打就钻下去变（大神兽 → 小神兽，原版 60 秒） */
  case Calm(ms: Int)

/** 已经有目标时，多久重找一次最近的敌人、换成更近的（没目标时每回合都找）。 */
enum Retarget:
  /** 每隔 ms 毫秒（绝大多数怪：AtMonster 一族 Run 每 8 秒 SearchTarget） */
  case Every(ms: Int)
  /** 每次能出手时（食人花、触龙神：StickMonster.Run 攻击间隔一到就 SearchTarget） */
  case EachAttack
  /** 有目标就一直追着（僵尸 LightingZombi.Run 只在没目标时找；守卫按 SuperGuard 另算） */
  case Never

object Retarget:
  val Default: Retarget = Every(8000)

final case class Behavior(
    strike: Strike,
    hiding: Hiding = Hiding.Never,
    /** 原地不动（StickMode） */
    rooted: Boolean = false,
    /** 不主动打人（鸡、鹿、羊） */
    passive: Boolean = false,
    extras: List[Extra] = Nil,
    retarget: Retarget = Retarget.Default
)

object Behavior:
  /** 祖玛教主召唤的小怪 */
  val zumaMinions: Vector[MonsterName] = Vector("祖玛卫士", "祖玛雕像", "祖玛弓箭手", "楔蛾").map(MonsterName(_))

  /**
   * 赤月恶魔（race 115 TBigHeartMonster，千年树妖、暗之赤月恶魔同类）出手时每个挨打的人脚下冒的地钉：服务端 ObjMon2.pas
   * AttackTarget 对每个目标发 RM_10205 type 1 → 客户端 ClMain.pas DrawEffectHum type 1 = Mon14 410 起 6 帧、每帧 120ms（#1435）。
   */
  val BigHeartSpike: GroundFx = GroundFx("mon14", 410, 6, 120)

  /** 数据表 Race → 行为（WorldServer.MonGen.cs CreateMonster）。没列出的按普通近战。 */
  def of(d: MonsterDef): Behavior = d.race match
    case 11 | 12      => Behavior(Strike.Warp, retarget = Retarget.Never)
    case 50 | 51 | 52 => Behavior(Strike.Melee, passive = true)
    case 82 | 119     => Behavior(Strike.Spit(poison = true))
    case 85           => Behavior(Strike.Melee, hiding = Hiding.Burrow(4, 4), rooted = true, retarget = Retarget.EachAttack)
    case 87 | 104 | 112 => Behavior(Strike.Missile(7, MonsterLook.of(d).missile))
    // 本服加的编号（原版没有）：1.80 魔龙巨蛾，远程带毒（用户 11-25 认可的 #1245 强度，数据在 tools/data/v180-molong.json）
    case 121           => Behavior(Strike.Missile(7, MonsterLook.of(d).missile, poison = true))
    case 90 | 105 | 106 => Behavior(Strike.Gas)
    case 91            => Behavior(Strike.Magic)
    case 92            => Behavior(Strike.Split(0.5), extras = List(Extra.CowKing))
    case 94            => Behavior(Strike.Lightning, retarget = Retarget.Never)
    case 95            => Behavior(Strike.Melee, hiding = Hiding.DigOut)
    case 96            => Behavior(Strike.Melee, extras = List(Extra.Revive))
    case 101           => Behavior(Strike.Melee, hiding = Hiding.Statue(wakeAll = true))
    case 102           => Behavior(Strike.Split(0), hiding = Hiding.Statue(wakeAll = false), extras = List(Extra.SummonZuma))
    case 103           => Behavior(Strike.Spawn(MonsterName("蝙蝠"), below = false), rooted = true)
    case 107           => Behavior(Strike.Area(6, poison = true), hiding = Hiding.Centipede, rooted = true, retarget = Retarget.EachAttack)
    case 115           => Behavior(Strike.Area(16, poison = false, mark = Some(BigHeartSpike)), rooted = true)
    case 116           => Behavior(Strike.Spawn(MonsterName("爆裂蜘蛛"), below = true), rooted = true)
    case 117           => Behavior(Strike.Explode)
    case 113           => Behavior(Strike.Hold, extras = List(Extra.Shapeshift(SpellRules.ShinsuWarrior, ShiftWhen.Engaged)))
    case 114           => Behavior(Strike.Spit(poison = false), extras = List(Extra.Shapeshift(SpellRules.ShinsuPet, ShiftWhen.Calm(SpellRules.ShinsuCalmMs))))
    case _             => Behavior(Strike.Melee)

  /** 动物：鸡（51）、鹿羊（52）、狼（53），原版 Animal = true，诱惑之光对它们无效（WorldServer.MonGen.cs）。 */
  def isAnimal(d: MonsterDef): Boolean = Set(51, 52, 53).contains(d.race)
