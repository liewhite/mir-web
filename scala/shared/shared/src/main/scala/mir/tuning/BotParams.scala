package mir.tuning

import mir.model.{Job, Skill}

/** 人机挑目标先看的一条（bot-tactics.tsv 的 targetOrder，#1580）：对得上的排在前面 */
enum BotPrey(val label: String):
  /** 血低于 switchLowHpPct */
  case LowHp     extends BotPrey("残血")
  case Wizard    extends BotPrey("法师")
  case PetTaoist extends BotPrey("带宝宝的道士")
  case Taoist    extends BotPrey("道士")
  case Warrior   extends BotPrey("战士")

/** 追杀挑目标先看的一类（bot-tactics.tsv 的 huntOrder，#1723）：先写的那类里有能打的就打那类 */
enum HuntPrey(val label: String):
  /** 要追杀的人（组层给的，赏金猎人是悬赏的目标） */
  case Mark extends HuntPrey("目标")
  /** Grudge.Ms 内最后打过自己的 */
  case OwnAttacker extends HuntPrey("打自己的")
  /** 目标带着的宝宝、雇佣兵（连它们的宝宝），离自己近的先打 */
  case MarkRetinue extends HuntPrey("目标的随从")

/** 护主挑目标先看的一类（bot-tactics.tsv 的 escortOrder，#1710；用户 12-07 定的仇恨顺序）：先写的那类里有能打的就打那类 */
enum EscortPrey(val label: String):
  /** Grudge.Ms 内最后打过主人的（人、怪、宝宝） */
  case MasterAttacker extends EscortPrey("打主人的")
  /** Grudge.Ms 内最后打过自己的 */
  case OwnAttacker extends EscortPrey("打自己的")
  /** 主人正在打的 */
  case MasterTarget extends EscortPrey("主人的目标")
  /** 主人 escortLeash 格内的野怪和没主人的人机；别人（不是主人和他的队友）已归属的不打 */
  case NearMonster extends EscortPrey("主人附近的怪")

/**
 * 一招是哪一类：
 *  - Attack 对目标出手（可带「@人/@怪」条件，#1711）；
 *  - Support 辅助（不对敌人，没目标时也放；道士放完辅助下一招要先攻击，#1604）；
 *  - Maneuver 走位（躲近战，#1716）：不算出手也不算辅助，不影响道士辅助和攻击轮流。
 */
enum MoveKind(val label: String):
  case Attack   extends MoveKind("攻击招")
  case Support  extends MoveKind("辅助招")
  case Maneuver extends MoveKind("走位招")

/**
 * 人机的一招（bot-tactics.tsv 的 warriorMoves 等，#1707）：每次想事情按表里写的先后从头试，第一招放出去了就停。
 * jobs 哪些职业的出招菜单里有它；kind 是哪一类（MoveKind）。
 * 攻击魔法招（spell 有值）什么时候放、放给谁在 mir.rules.CastPlan（#1834 起人机和玩家智能挂机共用），其余招（战士招、辅助、躲近战）在 mir.world.BotAi
 * （招式本身是代码，加新招 = 这里加一项、CastPlan 或 BotAi 加一种做法）。
 * spell：这一招放的魔法；ranged：远程打目标的攻击魔法（法师道士兜底时看还有没有蓝放它们；火墙、地狱雷光只打身边，不算）。
 * 菜单里只有会推进打架的动作，没有「等一下」这类招（#1707 防发呆）。
 */
enum BotMove(val label: String, val jobs: Set[Job], val kind: MoveKind, val spell: Option[Skill] = None, val ranged: Boolean = false):
  /**
   * 逐日剑法（#1772，用户 12-08 定「好了就放」）：目标在面前一条直线上逐日够得着的格子里（skills.tsv sunSwordReach），
   * 没蓄就蓄上（冷却好了才蓄得上），蓄好了朝目标出一刀（不用贴身）
   */
  case SunSword extends BotMove("逐日", Set(Job.Warrior), MoveKind.Attack)
  /** 贴身、烈火没蓄好时蓄上烈火再砍 */
  case FireSword extends BotMove("烈火", Set(Job.Warrior), MoveKind.Attack)
  /** 砍得到就砍（身边敌人够 wideHitFoes 个开半月，刺杀位出刀） */
  case Strike extends BotMove("砍", Set(Job.Warrior), MoveKind.Attack)
  /** 和目标在一条直线上、隔 rushMinDist～rushMaxDist 格、面前冲得过去时野蛮冲撞 */
  case Rush extends BotMove("冲撞", Set(Job.Warrior), MoveKind.Attack)
  /** 自己没有魔法盾就开 */
  case MagicShield extends BotMove("魔法盾", Set(Job.Wizard), MoveKind.Support)
  /** 目标在施法距离内就冰咆哮 */
  case IceStorm extends BotMove("冰咆哮", Set(Job.Wizard), MoveKind.Attack, Some(Skill.IceStorm), ranged = true)
  /** 目标在施法距离内就雷电术（#1711，雇佣兵法师打怪用） */
  case Thunder extends BotMove("雷电", Set(Job.Wizard), MoveKind.Attack, Some(Skill.Thunder), ranged = true)
  /** 目标在施法距离内就灭天火（#1772；冷却 3 秒，冷却中就算没放成） */
  case HeavenFire extends BotMove("灭天火", Set(Job.Wizard), MoveKind.Attack, Some(Skill.HeavenFire), ranged = true)
  /** 目标在施法距离内、没在减速就寒冰掌（#1772，用户 12-08 定「寒冰掌减速玩家」：减上了就换别的招输出） */
  case FrostPalm extends BotMove("寒冰掌", Set(Job.Wizard), MoveKind.Attack, Some(Skill.FrostPalm), ranged = true)
  /** 目标贴到 fireWallNear 格内、脚下没有火（谁放的都算）就在他脚下铺火墙（#1772） */
  case FireWall extends BotMove("火墙", Set(Job.Wizard), MoveKind.Attack, Some(Skill.FireWall))
  /**
   * 怪多就多铺火墙（#1834，用户 12-09 定智能挂机「敌人多就多铺火墙」）：身边 fireWallNear 格内的敌人至少 fireWallsFoes 个时，
   * 挑其中脚下没火的一个（目标优先，再挑离自己近的）铺在他脚下；每次轮到都再找一格没火的，所以怪越多铺得越多
   */
  case FireWalls extends BotMove("多铺火墙", Set(Job.Wizard), MoveKind.Attack, Some(Skill.FireWall))
  /**
   * 地狱雷光（#1834）：自己 thunderStormRadius 格（skills.tsv）内的敌人至少 thunderStormFoes 个、其中不死系至少占 thunderStormUndeadPct% 才放
   * （它打非不死系只有一成伤害，spell-vs.tsv）
   */
  case ThunderStorm extends BotMove("地狱雷光", Set(Job.Wizard), MoveKind.Attack, Some(Skill.ThunderStorm))
  /** 目标在施法距离内就流星火雨（#1834，用户 12-09「流星火雨好了就放」；冷却中就算没放成） */
  case MeteorRain extends BotMove("流星火雨", Set(Job.Wizard), MoveKind.Attack, Some(Skill.MeteorRain), ranged = true)
  /** 目标在施法距离内就大火球（#1834：低级法师还没学雷电时挂机用） */
  case GreatFireBall extends BotMove("大火球", Set(Job.Wizard), MoveKind.Attack, Some(Skill.GreatFireBall), ranged = true)
  /** 目标在施法距离内就火球术（#1834：同上） */
  case FireBall extends BotMove("火球术", Set(Job.Wizard), MoveKind.Attack, Some(Skill.FireBall), ranged = true)
  /** 骷髅（48 级起白虎）不满就补召 */
  case SummonSkeleton extends BotMove("补召骷髅", Set(Job.Taoist), MoveKind.Support)
  /** 神兽不满就补召 */
  case SummonShinsu extends BotMove("补召神兽", Set(Job.Taoist), MoveKind.Support)
  /** 施法距离内组里（试炼房只有自己）没满血、没在回血的，给最残的加血 */
  case Healing extends BotMove("治愈", Set(Job.Taoist), MoveKind.Support)
  /** 施法距离内组里没神圣战甲术的补上 */
  case HolyArmor extends BotMove("神圣战甲", Set(Job.Taoist), MoveKind.Support)
  /** 施法距离内组里没幽灵盾的补上 */
  case SoulShield extends BotMove("幽灵盾", Set(Job.Taoist), MoveKind.Support)
  /** 自己身上没有无极真气就放（#1772，用户 12-08 定「自动无极真气」；只加自己，冷却中就算没放成） */
  case UltEnhancer extends BotMove("无极真气", Set(Job.Taoist), MoveKind.Support)
  /** 目标在施法距离内、还能再中毒就下毒 */
  case Poisoning extends BotMove("下毒", Set(Job.Taoist), MoveKind.Attack, Some(Skill.Poisoning))
  /** 目标在施法距离内就灵魂火符 */
  case SoulFireBall extends BotMove("火符", Set(Job.Taoist), MoveKind.Attack, Some(Skill.SoulFireBall), ranged = true)
  /** 目标在施法距离内就噬血术（#1772，用户 12-08 定「优先噬血术而不是火符」：排在火符前，冷却 3 秒里放火符） */
  case BloodBite extends BotMove("噬血", Set(Job.Taoist), MoveKind.Attack, Some(Skill.BloodBite), ranged = true)
  /**
   * 被近战贴身时躲到靠山（组里的战士，没有就自己的宝宝）身边、跑一步就到的安全格（#1716，用户 12-07 定，遛人）：
   * 没有靠山、没被贴身、找不到地方躲就算没放成，接着试下一招。
   */
  case Dodge extends BotMove("躲近战", Set(Job.Wizard, Job.Taoist), MoveKind.Maneuver)

  /** 辅助招（道士放完辅助下一招要先攻击，#1604） */
  def support: Boolean = kind == MoveKind.Support

  /** 攻击魔法招：玩家智能挂机的出招表只能写这种（#1834；辅助归设置里的自动开关） */
  def attackSpell: Boolean = kind == MoveKind.Attack && spell.isDefined

/**
 * 出招的条件（#1711）：当前目标是哪一类才放。人 = 玩家角色（真人和人机），怪 = 怪物（含宝宝）。
 * 群（#1834，用户 12-09 定「目标周围非不死系数量多就放冰咆哮」）：目标周围 skills.tsv blastRadius 格内（含目标）不是不死系的敌人至少 crowdFoes 个。
 * 怎么判在 mir.rules.CastPlan.fits。
 */
enum BotMark(val label: String):
  case Person extends BotMark("人")
  case Beast  extends BotMark("怪")
  case Crowd  extends BotMark("群")

/**
 * 出招先后里的一项（#1711）：一招，可带条件 on（空 = 不限）。表里写「招式」或「招式@条件」，如「雷电@怪 冰咆哮@人」。
 * 只有对敌人的招（攻击招）能带条件。
 */
final case class BotPlay(move: BotMove, on: Option[BotMark]):
  def label: String = move.label + on.fold("")(c => s"${BotPlay.At}${c.label}")
  override def toString: String = label

object BotPlay:
  /** 招式和条件之间的分隔 */
  val At = "@"

  /** 不带条件的一招 */
  def any(m: BotMove): BotPlay = BotPlay(m, None)

  /** 读一项：招式要是这个职业的（menu），条件要认得，辅助招不带条件 */
  def parse(menu: Seq[BotMove])(raw: String): Either[String, BotPlay] =
    def move(m: String) = menu.find(_.label == m).toRight(s"「$m」要是 ${menu.map(_.label).mkString("、")} 之一")
    def mark(c: String) = BotMark.values.find(_.label == c).toRight(s"「$raw」的条件「$c」要是 ${BotMark.values.map(_.label).mkString("、")} 之一")
    raw.split(At, -1).toList match
      case m :: Nil => move(m).map(any)
      case m :: c :: Nil =>
        for
          mv <- move(m)
          on <- mark(c)
          _  <- Either.cond(mv.kind == MoveKind.Attack, (), s"「$raw」：${mv.label}是${mv.kind.label}，不对敌人，不能带条件")
        yield BotPlay(mv, Some(on))
      case _ => Left(s"「$raw」只能有一个 ${At}（写成「招式」或「招式${At}条件」）")

/**
 * 人机打法表 bot-tactics.tsv（#1575，#1572 第 3 批；#1743 只留「怎么打」）：一个人机自己怎么打——反应快慢、换目标冷却、各挑目标策略的先后、
 * 出招先后、喝药门槛、躲近战、学会的技能等级。挑目标用哪种策略由来路定（mir.world.Crew.aim），走位和刷法的通用数在 bot-rules.tsv（BotRuleParams），
 * 站点上的警戒、叫帮手、补齐在 bot-spots.tsv，各档的等级、药量、掉率在 bot-ranks.tsv。
 * 规则代码经 mir.rules.BotTactics（BotTactics.of(档) / standard 取一列，再 `t(BotParams.键)`）现查，换表后在场的人机下一次想事情就按新数
 * （技能等级只管换表后新刷出的人机）。
 * #1707 起是宽表（StyledKeySchema）：一种风格一列，「标准」列每格都写，别的风格空格子照标准；人机档表 bot-ranks.tsv「风格」选用哪一列。
 */
object BotParams extends StyledKeySchema("bot-tactics.tsv", "标准"):
  /** 标准风格的列名：人机档表「风格」空着就是它 */
  def Standard: String = baseColumn

  /** 反应延迟：每次想下一步至少隔这么久（毫秒），再加 0～botThinkJitterMs−1 的随机 */
  val botThinkMs          = int("botThinkMs", 50, 10_000)
  val botThinkJitterMs    = int("botThinkJitterMs", 1, 10_000)
  /** 换目标的冷却（毫秒）：锁定后这么久内不换（目标死了、离开、进安全区除外），防止玩家轮流上去拉仇恨遛它 */
  val switchCooldownMs = long("switchCooldownMs", 0, 600_000)
  /** 身边这么近、血比例低于 switchLowHpPct 的另一个玩家，过了冷却可以改打他 */
  val switchNear       = int("switchNear", 0, 50)
  val switchLowHpPct   = int("switchLowHpPct", 0, 100)
  /** 喝药：血低于这个百分比喝一瓶慢回的，低于 urgentHpPct 用急救药；蓝低于 manaPct 喝蓝。药喝完了也不逃，打到死（用户 12-01 #1519） */
  val potionHpPct      = int("potionHpPct", 0, 100)
  val urgentHpPct      = int("urgentHpPct", 0, 100)
  val manaPct          = int("manaPct", 0, 100)
  /** 两次喝药至少隔多久（同玩家自动喝药） */
  val botPotionGapMs      = long("botPotionGapMs", 0, 60_000)
  /** 人机学会的技能都是这一级（换表后新刷出的人机按新数） */
  val skillLevel       = int("skillLevel", 0, 3)
  /** 战士身边能打到的敌人有这么多个起就开半月 */
  val wideHitFoes      = int("wideHitFoes", 1, 8)
  /** 战士和目标隔这么多格（含两端）、在一条直线上时放野蛮冲撞 */
  val rushMinDist      = int("rushMinDist", 2, 20)
  val rushMaxDist      = int("rushMaxDist", 2, 20)
  /** 法师「火墙」招：目标离自己这么多格内（含）才在他脚下铺火墙（#1772：贴上来的近战站着砍就挨烧，远处跑动的不铺）；「多铺火墙」数这么多格内的敌人、也铺在这么多格内 */
  val fireWallNear     = int("fireWallNear", 1, 20)
  /** 「多铺火墙」（#1834）：身边 fireWallNear 格内敌人至少这么多个才铺 */
  val fireWallsFoes    = int("fireWallsFoes", 1, 50)
  /** 「地狱雷光」（#1834）：自己 thunderStormRadius 格内敌人至少这么多个 */
  val thunderStormFoes = int("thunderStormFoes", 1, 50)
  /** 「地狱雷光」：其中不死系至少占这么多 %（0 = 不看不死系） */
  val thunderStormUndeadPct = int("thunderStormUndeadPct", 0, 100)
  /** 招式条件「@群」（#1834）：目标周围 blastRadius 格内（含目标）不是不死系的敌人至少这么多个 */
  val crowdFoes = int("crowdFoes", 1, 50)
  /** 守点警戒挑目标的先后（对得上前一条的先挑，都一样按远近；#1580） */
  val targetOrder      = choices("targetOrder", BotPrey.values.toSeq, _.label, 0)
  /** 有目标时多久没走动、没出手算发呆（毫秒）：打日志、强行走向目标（#1707 看门狗） */
  val botStallMs       = long("botStallMs", 1000, 600_000)
  /** 太阳水（一口回血回蓝）：血或蓝低于各自的百分比就喝（没带就不喝；带不带看 bot-supplies.tsv） */
  val sunHpPct         = int("sunHpPct", 0, 100)
  val sunMpPct         = int("sunMpPct", 0, 100)

  /** 护主先挑哪类（#1710） */
  val escortOrder = choices("escortOrder", EscortPrey.values.toSeq, _.label, 1)
  /** 追杀（赏金猎人，#1723）挑目标的先后 */
  val huntOrder   = choices("huntOrder", HuntPrey.values.toSeq, _.label, 1)

  // ---------- 出招先后（#1707）：从头试，第一招放出去就停；都放不了就「够得着砍、够不着走过去」 ----------
  // #1711 起一招可带条件：「雷电@怪」只在目标是怪时放
  private def movesOf(job: Job): Seq[BotMove] = BotMove.values.toSeq.filter(_.jobs(job))
  private def plays(name: String, job: Job): Key[Vector[BotPlay]] = tokens(name, 0)(BotPlay.parse(movesOf(job)))
  val warriorMoves = plays("warriorMoves", Job.Warrior)
  val wizardMoves  = plays("wizardMoves", Job.Wizard)
  val taoistMoves  = plays("taoistMoves", Job.Taoist)

  /** 这个职业的出招先后 */
  def moves(job: Job): Key[Vector[BotPlay]] = job match
    case Job.Warrior => warriorMoves
    case Job.Wizard  => wizardMoves
    case Job.Taoist  => taoistMoves

  // ---------- 遛人（#1716，用户 12-07 定）：躲近战、魔法盾一破就补 ----------
  /** 躲哪些职业的敌人（玩家） */
  val dodgeFrom = choices("dodgeFrom", Job.values.toSeq, _.label, 0)
  /** 这么多格内（含）算贴身 */
  val dodgeNear = int("dodgeNear", 1, 10)
  /** 在一条直线上（横竖斜）这么多格内（含）也算（够得着冲撞）；0 = 不看直线 */
  val dodgeLine = int("dodgeLine", 0, 10)
  /** 这么久（毫秒）内打过我的才躲（正盯着我打的也躲） */
  val dodgeHitMs = long("dodgeHitMs", 0, 60_000)
  /** 两次躲之间最少隔多久（毫秒），防止来回抖 */
  val dodgeGapMs = long("dodgeGapMs", 0, 60_000)
  /** 组里哪些职业当靠山 */
  val coverJobs = choices("coverJobs", Job.values.toSeq, _.label, 0)
  /** 躲到离最近的靠山最多这么多格 */
  val coverLeash = int("coverLeash", 1, 10)
  /** 魔法盾没了（打破、到时）马上想一次，不等下一轮（1 开 0 关） */
  val shieldReflex = flag("shieldReflex")

  ascending(rushMinDist, rushMaxDist)

  /**
   * 玩家智能挂机用的那一列（#1834，用户 12-09 定）：法师、道士开着自动打怪、被打还手时照这一列的 wizardMoves / taoistMoves 挑招，
   * 门槛（fireWallNear、fireWallsFoes、thunderStorm*）也取这一列；别的键不管玩家。
   */
  val Autopilot = "挂机"

  /** 挂机那一列要有，它的法师、道士出招只能是攻击魔法招（辅助在设置里的自动开关，躲近战是人机的走位） */
  override def verify(t: Tables, catalog: mir.data.Catalog): List[String] = check(t.botTactics)

  def check(s: Styles): List[String] =
    s(Autopilot).fold(List(s"$file：要有「$Autopilot」一列（玩家智能挂机的出招，#1834）")) { v =>
      List(wizardMoves, taoistMoves).flatMap { key =>
        v(key).filterNot(_.move.attackSpell).map(p => s"$file：「$Autopilot」列 ${key.name} 的「${p.label}」不是攻击魔法招（挂机的辅助用设置里的自动开关）")
      }
    }


/**
 * 人机通用的走位和刷法 bot-rules.tsv（#1743 由 bot-tactics.tsv 拆出：原来每种风格一格、各风格从没改过）：键值表（读法见 KeyValueSchema），
 * 组层跟队形、守点闲逛、巡逻游荡、跟着主人和护主拴绳、刷出落点、找路。规则代码现查 `Tuning.current.botRules(BotRuleParams.键)`，换表即生效。
 */
object BotRuleParams extends KeyValueSchema("bot-rules.tsv"):
  /** 没目标时离组里第一个人超过这么多格就往回走 */
  val regroup       = int("regroup", 1, 50)
  /** 守点的没目标时回站点中心，离中心这么多格内闲逛 */
  val homeLeash     = int("homeLeash", 0, 50)
  /** 没目标闲逛时每次想事情有这么多 % 的机会随便走一步 */
  val botWanderPct  = int("botWanderPct", 0, 100)
  /** 巡逻、游荡时离领头的超过这么多格就先追上 */
  val marchKeepUp   = int("marchKeepUp", 1, 50)
  /** 巡逻、游荡时走到要去的点这么近就算到了，换下一个 */
  val waypointReach = int("waypointReach", 0, 50)
  /** 路被挡住走不动时转过去等这么久（毫秒）再想 */
  val stuckWaitMs   = int("stuckWaitMs", 0, 10_000)
  /** 找路最多搜这么多格（防止大图上找路太费） */
  val botPathNodes  = int("botPathNodes", 100, 100_000)
  /** 刷出、瞬移回站点时在那一点这么多格内找空地 */
  val spawnSpread   = int("spawnSpread", 0, 30)
  /** 跟着主人的人机没目标时离主人超过这么多格就走过去 */
  val followNear    = int("followNear", 1, 10)
  /** 护主：离主人超过这么多格就放下目标回去；主人这么多格内的才打 */
  val escortLeash   = int("escortLeash", 1, 30)
  /** 游荡每一段挑离自己这么多格（含）到 roamMaxDist 格的一格走过去 */
  val roamMinDist   = int("roamMinDist", 1, 200)
  val roamMaxDist   = int("roamMaxDist", 1, 200)
  /** 游荡一段走了这么久（毫秒）还没到（路不通、被堵）就换一格 */
  val roamGiveUpMs  = long("roamGiveUpMs", 1000, 600_000)
  /** 站点 X、Y 空着（整图随机落点）时，落点离本图每个真人至少这么多格 */
  val landingAway   = int("landingAway", 0, 200)

  ascending(roamMinDist, roamMaxDist)
