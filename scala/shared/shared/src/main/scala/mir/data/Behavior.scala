package mir.data

import mir.core.MonsterName

/**
 * 怪物行为的描述：怎么出招、会不会藏起来、能不能动、附加本领、多久换目标。每种怪写在怪物表 tables/monsters.tsv 的「出招」「藏身」「原地不动」
 * 「不主动打人」「本领」「换目标」几列（#1540，写法见表头和 mir.tuning.MonsterTable；之前按数据表 Race 在代码里分）。
 * 出处：ref/Mir176 GameSrv WorldServer.MonGen.cs CreateMonster（Race → 类）与 M2Server/Monster/Monsters 目录下的各类；
 * 按外观（RaceImg）的画法和特效在 mir.data.MonsterLook。执行在 MonsterAi。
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
   * 打范围内所有敌人（赤月恶魔 BigHeart；触龙神 CentipedeKing 附带中毒、麻痹；火龙神附带红毒，#1759）；venom：打到身上附带的毒；
   * mark：出手时在每个挨打的人脚下放的特效（赤月恶魔、千年树妖的地钉；触龙神、火龙神没有，火龙神的火雷是画法自带的 MonsterLook.rain）。
   */
  case Area(range: Int, venom: Option[Venom], mark: Option[GroundFx] = None)
  /**
   * 远程魔法：打目标（扣魔防），splash 格 > 0 时目标身边这么多格内的敌人一起挨（溅射），威力 = 攻击 × power（表里写百分数）；
   * 出手动作放完时 mark 特效罩到目标身上。外观带 MonsterLook.bolt 的（火龙神）改画成喷火球：转身、身上喷火、火球飞过去、炸开。火龙守护兽喷火（#1759：原版服务端没有它的出招逻辑，
   * 照官服攻略「轮流喷火」本服加；客户端画法照原版 TDragonStatue）。
   */
  case Bolt(range: Int, mark: Option[GroundFx], splash: Int, power: Double)
  /**
   * 两种出手按几率挑（#1759 火龙神：全屏和喷火球两种，照官服；用户 12-08 14:32 定加、14:56 定全屏 70%、单体 30%）：
   * 每次能出手时 rareNum/rareDen 的机会用 rare，其余用 usual。两种都不能再是 Mix。
   */
  case Mix(usual: Strike, rare: Strike, rareNum: Int, rareDen: Int)
  /** 贴身自爆（爆裂蜘蛛 ExplosionSpider），活 60 秒也会自爆 */
  case Explode
  /**
   * 守卫（SuperGuard.AttackTarget）：不走动，目标多远都一刀砸上去（原版瞬间挂到目标身后砍一下再回原位），
   * 按攻击力扣防御。多远算掉目标由 MonsterAi.hunt 管（超过 14 格就不追了）。
   */
  case Warp
  /** 不攻击，只放小怪（角蝇巢 BeeQueen、幻影蜘蛛 SpiderHouse）；below：小怪出在脚下一格 */
  case Spawn(child: MonsterName, below: Boolean)

/** 范围攻击打到身上附带的毒。 */
enum Venom:
  /** 带毒：有机会中绿毒，其中一部分是麻痹（触龙神 CentipedeKing） */
  case Green
  /** 红毒：有机会中红毒（挨打加深），本服加（火龙神，#1759） */
  case Red

/** 对什么免疫（怪物表「免疫」列，#1759 火龙神「毒不了、不吃麻痹」）。 */
enum Ward(val label: String):
  /** 中不了毒（绿毒、红毒） */
  case Poison extends Ward("中毒")
  /** 不会被麻痹 */
  case Paralysis extends Ward("麻痹")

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
   * 神兽变身（ObjMon.pas TElfMonster / TElfWarriorMonster）：到时候就原地变成另一种形态（变成哪种看宝宝表 pets.tsv「变身成」，#1539），
   * 主人、宝宝等级、召唤加成、血量比例带过去。两种形态都按宝宝等级定走路、出手间隔（SpellRules.shinsuWalkMs / shinsuHitMs），出现时从地下钻出来。
   */
  case Shapeshift(when: ShiftWhen)

/** 神兽什么时候变身。「有仗打」= 自己有目标，或主人正打着谁、刚挨过别的玩家打（原版 Master.TargetCret / LastHiter）。 */
enum ShiftWhen:
  /** 一有仗打就变（小神兽 → 大神兽） */
  case Engaged
  /** 连续一段时间没仗打就钻下去变（大神兽 → 小神兽，时长见 SpellRules.ShinsuCalmMs，原版 60 秒） */
  case Calm

/** 已经有目标时，多久重找一次最近的敌人、换成更近的（没目标时每回合都找）。 */
enum Retarget:
  /** 每隔 ms 毫秒（绝大多数怪：AtMonster 一族 Run 每 8 秒 SearchTarget） */
  case Every(ms: Int)
  /** 每次能出手时（食人花、触龙神：StickMonster.Run 攻击间隔一到就 SearchTarget） */
  case EachAttack
  /** 有目标就一直追着（僵尸 LightingZombi.Run 只在没目标时找；守卫按 SuperGuard 另算） */
  case Never

final case class Behavior(
    strike: Strike,
    hiding: Hiding = Hiding.Never,
    /** 原地不动（StickMode） */
    rooted: Boolean = false,
    /** 不主动打人（鸡、鹿、羊） */
    passive: Boolean = false,
    extras: List[Extra] = Nil,
    /** 多久换一次目标：怪物表「换目标」列每种怪都要写，没有兜底（#1582） */
    retarget: Retarget
)

object Behavior:
  /**
   * 赤月恶魔（race 115 TBigHeartMonster，千年树妖、暗之赤月恶魔同类）出手时每个挨打的人脚下冒的地钉：服务端 ObjMon2.pas
   * AttackTarget 对每个目标发 RM_10205 type 1 → 客户端 ClMain.pas DrawEffectHum type 1 = Mon14 410 起 6 帧、每帧 120ms（#1435）。
   */
  val BigHeartSpike: GroundFx = GroundFx("mon14", 410, 6, 120)

  /** 出招格子里能写的脚下特效（#1759 起按名字认，素材编号在 MonsterLook.groundMarks） */
  def Marks: Map[String, GroundFx] = MonsterLook.groundMarks(BigHeartSpike)

