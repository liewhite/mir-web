package mir.tuning

import mir.model.{Job, Skill}

/**
 * 一招是哪一类：
 *  - Attack 对目标出手（可带「@人/@怪」条件，#1711）；
 *  - Support 辅助（不对敌人，没目标时也放；道士放完辅助下一招要先攻击，#1604）。
 * 走位不是招：#1853 起法师道士有目标时按分挑站位（mir.world.BotSteps），原「躲近战」招（#1716）并进去了。
 */
enum MoveKind(val label: String):
  case Attack   extends MoveKind("攻击招")
  case Support  extends MoveKind("辅助招")

/**
 * 人机的一招（bot-tactics.tsv，#1707）。jobs 哪些职业的菜单里有它；kind 是哪一类（MoveKind）。
 * #1851 起法师道士分两层写：「先做的事」（wizardMoves / taoistMoves：魔法盾这类硬规则、写在这里就必放的出招池招式，按先后试）和
 * 「出招池」（wizardSpells / taoistSpells：攻击魔法，#1852 起还有道士的补召、治愈、加防、无极真气，按预计效果打分挑，mir.rules.CastScore）；
 * 战士照旧只有一串先后（warriorMoves）。走位不在这里（#1853 BotSteps 打分）。
 * spell：这一招放的魔法；ranged：远程打目标的攻击魔法（法师道士兜底时看还有没有蓝放它们；火墙、地狱雷光、下毒只打身边或不伤血，不算）。
 * 菜单里只有会推进打架的动作，没有「等一下」这类招（#1707 防发呆）。
 */
enum BotMove(val label: String, val jobs: Set[Job], val kind: MoveKind, val spell: Option[Skill] = None, val ranged: Boolean = false, val pooled: Boolean = false):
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
  /** 冰咆哮：目标周围 blastRadius 格 */
  case IceStorm extends BotMove("冰咆哮", Set(Job.Wizard), MoveKind.Attack, Some(Skill.IceStorm), ranged = true)
  /** 雷电术（打不死系加成在 spell-vs.tsv） */
  case Thunder extends BotMove("雷电", Set(Job.Wizard), MoveKind.Attack, Some(Skill.Thunder), ranged = true)
  /** 灭天火（冷却 3 秒、38 级起才学会） */
  case HeavenFire extends BotMove("灭天火", Set(Job.Wizard), MoveKind.Attack, Some(Skill.HeavenFire), ranged = true)
  /** 寒冰掌：只打人（#1773 为减速，#1775），对方没在减速时另算减速的分 */
  case FrostPalm extends BotMove("寒冰掌", Set(Job.Wizard), MoveKind.Attack, Some(Skill.FrostPalm), ranged = true)
  /** 火墙：铺在施法距离内、脚下没火的敌人脚下（用户 12-09 #1860 去掉 #1772 的「2 格内才铺」），按 fireWallTicks 跳算伤害 */
  case FireWall extends BotMove("火墙", Set(Job.Wizard), MoveKind.Attack, Some(Skill.FireWall))
  /** 地狱雷光：自己身边 thunderStormRadius 格（skills.tsv），打非不死系只有一成伤害（spell-vs.tsv） */
  case ThunderStorm extends BotMove("地狱雷光", Set(Job.Wizard), MoveKind.Attack, Some(Skill.ThunderStorm))
  /** 流星火雨：砸目标周围 meteorRadius 格，砸几下（冷却 10 秒、47 级起才学会，#1849 人机照等级学） */
  case MeteorRain extends BotMove("流星火雨", Set(Job.Wizard), MoveKind.Attack, Some(Skill.MeteorRain), ranged = true)
  /** 大火球 */
  case GreatFireBall extends BotMove("大火球", Set(Job.Wizard), MoveKind.Attack, Some(Skill.GreatFireBall), ranged = true)
  /** 火球术 */
  case FireBall extends BotMove("火球术", Set(Job.Wizard), MoveKind.Attack, Some(Skill.FireBall), ranged = true)
  /** 骷髅（48 级起白虎）不满就补召；进出招池时按「多一个满血的自己人 × summonWorthPct%」算分（#1852） */
  case SummonSkeleton extends BotMove("补召骷髅", Set(Job.Taoist), MoveKind.Support, Some(Skill.SummonSkeleton), pooled = true)
  /** 神兽不满就补召 */
  case SummonShinsu extends BotMove("补召神兽", Set(Job.Taoist), MoveKind.Support, Some(Skill.SummonShinsu), pooled = true)
  /** 施法距离内组里（试炼房只有自己）没满血、没在回血的，给最残的加血；进攻击招池时按回得上的血算分（#1852） */
  case Healing extends BotMove("治愈", Set(Job.Taoist), MoveKind.Support, Some(Skill.Healing), pooled = true)
  /** 施法距离内组里没神圣战甲术的补上；进攻击招池时按加的防 × armorHits 算挡掉的血（#1852） */
  case HolyArmor extends BotMove("神圣战甲", Set(Job.Taoist), MoveKind.Support, Some(Skill.HolyArmor), pooled = true)
  /** 施法距离内组里没幽灵盾的补上 */
  case SoulShield extends BotMove("幽灵盾", Set(Job.Taoist), MoveKind.Support, Some(Skill.SoulShield), pooled = true)
  /** 自己身上没有无极真气就放（#1772，用户 12-08 定「自动无极真气」；只加自己，冷却中就算没放成）；进出招池时按「这一下最好的攻击招 × 多打几成 × enhanceHits」算（#1852） */
  case UltEnhancer extends BotMove("无极真气", Set(Job.Taoist), MoveKind.Support, Some(Skill.UltEnhancer), pooled = true)
  /** 下毒：目标还能中毒（带着它没中的药粉、不免疫），按毒的预计伤害算分 */
  case Poisoning extends BotMove("下毒", Set(Job.Taoist), MoveKind.Attack, Some(Skill.Poisoning))
  /** 灵魂火符 */
  case SoulFireBall extends BotMove("火符", Set(Job.Taoist), MoveKind.Attack, Some(Skill.SoulFireBall), ranged = true)
  /** 噬血术（冷却 3 秒、47 级起才学会）：伤害之外吸回的血也算分 */
  case BloodBite extends BotMove("噬血", Set(Job.Taoist), MoveKind.Attack, Some(Skill.BloodBite), ranged = true)

  /** 辅助招（道士放完辅助下一招要先攻击，#1604） */
  def support: Boolean = kind == MoveKind.Support

  /** 攻击魔法招 */
  def attackSpell: Boolean = kind == MoveKind.Attack && spell.isDefined

  /** 能进出招池（wizardSpells / taoistSpells）按分挑的：攻击魔法，和会算分的辅助（道士的补召、治愈、加防、无极真气，#1852；魔法盾仍只在「先做的事」） */
  def scored: Boolean = attackSpell || pooled

/**
 * 出招的条件（#1711）：瞄谁才放。人 = 玩家角色（真人和人机），怪 = 怪物（含宝宝）。
 * 打分（#1851）时：带了条件的招只瞄这一类，算分也只算这一类（如「雷电@怪」= 雷电只用来打怪）。
 */
enum BotMark(val label: String):
  case Person extends BotMark("人")
  case Beast  extends BotMark("怪")

  /** 是人（isPerson）的对象对得上这个条件 */
  def admits(isPerson: Boolean): Boolean = this match
    case Person => isPerson
    case Beast  => !isPerson

/**
 * 出招里的一项（#1711）：一招，可带条件 on（空 = 不限）。表里写「招式」或「招式@条件」，如「雷电@怪 冰咆哮@人」。
 * 只有对敌人的招（攻击招）能带条件。
 */
final case class BotPlay(move: BotMove, on: Option[BotMark]):
  def label: String = move.label + on.fold("")(c => s"${BotPlay.At}${c.label}")
  override def toString: String = label

  /** 是人（isPerson）的对象对得上条件（没写条件 = 都对得上） */
  def admits(isPerson: Boolean): Boolean = on.forall(_.admits(isPerson))

object BotPlay:
  /** 招式和条件之间的分隔 */
  val At = "@"

  /** 不带条件的一招 */
  def any(m: BotMove): BotPlay = BotPlay(m, None)

  /** 读一项：招式要是菜单里的（menu），条件要认得，辅助招不带条件 */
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
 * 人机打法表 bot-tactics.tsv（#1575，#1572 第 3 批；#1743 只留「怎么打」；#1851 出招重做成分层 + 打分）：一个人机自己怎么打——反应快慢、
 * 对象价值（挑目标）、换目标、出招和打分、走位（#1853）、喝药门槛、学会的技能等级。挑目标时谁「能打」由来路定的策略管（mir.world.Crew.aim：守点警戒、护主、追杀），
 * 能打的里面先打谁按这张表的对象价值（#1851 代替原来的 targetOrder / escortOrder / huntOrder）。
 * 规则代码经 mir.rules.BotTactics（BotTactics.of(档) / standard 取一列，再 `t(BotParams.键)`）现查，换表后在场的人机下一次想事情就按新数
 * （技能等级只管换表后新刷出的人机）。
 * #1707 起是宽表（StyledKeySchema）：一种风格一列，「标准」列每格都要写，别的风格空格子照标准；人机档表 bot-ranks.tsv「风格」选用哪一列。
 */
object BotParams extends StyledKeySchema("bot-tactics.tsv", "标准"):
  /** 标准风格的列名：人机档表「风格」空着就是它 */
  def Standard: String = baseColumn

  /** 反应延迟：每次想下一步至少隔这么久（毫秒），再加 0～botThinkJitterMs−1 的随机 */
  val botThinkMs          = int("botThinkMs", 50, 10_000)
  val botThinkJitterMs    = int("botThinkJitterMs", 1, 10_000)
  /** 换目标的冷却（毫秒）：锁定后这么久内只在新目标的分高出 switchNowPct 时才换（目标死了、离开、不能打了除外） */
  val switchCooldownMs = long("switchCooldownMs", 0, 600_000)
  /** 「残血」的线：血低于上限的这个百分比（对象价值加 worthLowHp） */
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
  /** 有目标时多久没走动、没出手算发呆（毫秒）：打日志、强行走向目标（#1707 看门狗） */
  val botStallMs       = long("botStallMs", 1000, 600_000)
  /** 太阳水（一口回血回蓝）：血或蓝低于各自的百分比就喝（没带就不喝；带不带看 bot-supplies.tsv） */
  val sunHpPct         = int("sunHpPct", 0, 100)
  val sunMpPct         = int("sunMpPct", 0, 100)

  // ---------- 对象价值（#1851，用户 12-09 定）：挑目标、给每招算分都乘它；100 = 一只普通的怪 ----------
  /** 玩家角色（真人和人机）按职业的基础价值；带宝宝的道士用 worthPetTaoist */
  val worthWarrior   = int("worthWarrior", 0, 10_000)
  val worthWizard    = int("worthWizard", 0, 10_000)
  val worthTaoist    = int("worthTaoist", 0, 10_000)
  val worthPetTaoist = int("worthPetTaoist", 0, 10_000)
  /** 随从（宝宝、雇佣兵这类有主人的） */
  val worthPet       = int("worthPet", 0, 10_000)
  /** 野怪 */
  val worthMonster   = int("worthMonster", 0, 10_000)
  /** 残血（血低于 switchLowHpPct）另加 */
  val worthLowHp     = int("worthLowHp", 0, 10_000)
  /** 护主：Grudge.Ms 内打过主人的另加 */
  val worthHitMaster = int("worthHitMaster", 0, 10_000)
  /** 护主：主人正在打的另加 */
  val worthMasterTarget = int("worthMasterTarget", 0, 10_000)
  /** 追杀：要追杀的人另加 */
  val worthMark      = int("worthMark", 0, 10_000)
  /**
   * 出招打分时正锁定的目标比别的敌人值钱这么多 %（#1860，用户 12-09 定：法术先落在正在打的那个身上，咬住一个打到死再换）：
   * 没锁定的敌人价值按 100 ÷（100 + 它）折算，锁定的和自己人不变（不把治愈压下去）；挂机列管挂机正在打的那只
   */
  val focusEdgePct   = int("focusEdgePct", 0, 10_000)
  /** 威胁：threatMs 内打掉我和同伴（组层的同伴、主人）的血，每打掉对方血上限的 1% 加 threatPct÷100 */
  val threatPct      = int("threatPct", 0, 100_000)
  /** 威胁算最近多久（毫秒；记录只留 world.tsv grudgeMs 那么久，写得更长也只算那么久） */
  val threatMs       = long("threatMs", 0, 600_000)
  /** 换目标的粘性：过了换目标冷却，新目标的分要比现在的高出这么多 %（分 = 价值 ÷ 走过去加出手的时间）才换 */
  val stickPct       = int("stickPct", 0, 10_000)
  /** 冷却里也马上换：新目标的分比现在的高出这么多 %（有人突然打主人、悬赏目标出了安全区） */
  val switchNowPct   = int("switchNowPct", 0, 100_000)

  // ---------- 攻击招打分（#1851）：每招 × 落点算「波及的每个对象价值 × 对它的效果」之和 ----------
  /** 预计这一下能打死的对象：效果再加这么多 % */
  val killBonusPct   = int("killBonusPct", 0, 10_000)
  /** 寒冰掌打到没在减速的人：这一下的效果再加这么多 %（减速的价值） */
  val slowWorthPct   = int("slowWorthPct", 0, 10_000)
  /** 下毒：毒的预计总伤害按这么多 % 算效果 */
  val poisonWorthPct = int("poisonWorthPct", 0, 10_000)
  /** 噬血术吸回自己的血、治愈术回的血（都不超过少掉的血）按这么多 % 算效果 */
  val healWorthPct   = int("healWorthPct", 0, 10_000)

  // ---------- 辅助招打分（#1852）：和攻击招同一把尺子，「对象价值 × 挡掉或回复的血」 ----------
  /** 自己人（自己、组里的同伴、主人、同一主人的其他雇佣兵）的价值；治愈残血（低于 switchLowHpPct）的另加 worthLowHp */
  val worthAlly      = int("worthAlly", 0, 10_000)
  /** 神圣战甲、幽灵盾：加的防（防御/魔防上限）× 这个数 = 预计挡掉的血 */
  val armorHits      = int("armorHits", 0, 1_000)
  /** 无极真气：这一下最好的攻击招的分 × 多打的百分数 × 这个数（往后几下攻击魔法都多打几成） */
  val enhanceHits    = int("enhanceHits", 0, 1_000)
  /** 补召：多一个满血的自己人（价值 worthAlly）× 这么多 % 算效果 */
  val summonWorthPct = int("summonWorthPct", 0, 10_000)
  /** 省蓝：每耗一点蓝扣这么多分（价值 100 的对象打掉 1% 血算 10000 分，招的分在一万到百万，要写到上千才有感觉；0 = 不管蓝耗） */
  val manaWorth   = int("manaWorth", 0, 10_000)
  /** 火墙：预计每个站在火里的对象挨几跳 */
  val fireWallTicks  = int("fireWallTicks", 1, 100)
  /**
   * 挑招的锐度（用户 12-09 16:14 定，像大模型的温度）：在入围的招里按「分的 k 次方」占比抽；k 越大越接近只选最高分，
   * 写「最高」= 不抽，固定选最高分
   */
  val castSharpness  = optInt("castSharpness", 1, 20, Best)
  /** 入围门槛：分数不低于最高分的这么多 % 才进抽签（100 = 只有最高分的） */
  val castShortlistPct = int("castShortlistPct", 0, 100)

  /** castSharpness 写这个 = 固定选最高分 */
  def Best: String = "最高"

  // ---------- 出招（#1707；#1851 分层）：战士一串先后；法师道士「先做的事」+「攻击招池」 ----------
  // #1711 起一招可带条件：「雷电@怪」只在瞄的是怪时放
  private def movesOf(job: Job): Seq[BotMove] = BotMove.values.toSeq.filter(_.jobs(job))
  private def plays(name: String, job: Job, min: Int): Key[Vector[BotPlay]] = tokens(name, min)(BotPlay.parse(movesOf(job)))
  private def pool(name: String, job: Job): Key[Vector[BotPlay]] = tokens(name, 0)(BotPlay.parse(movesOf(job).filter(_.scored)))
  val warriorMoves = plays("warriorMoves", Job.Warrior, 0)
  val wizardMoves  = plays("wizardMoves", Job.Wizard, 0)
  val taoistMoves  = plays("taoistMoves", Job.Taoist, 0)
  /** 出招池（#1851 攻击魔法；#1852 道士的辅助也进）：按分挑 */
  val wizardSpells = pool("wizardSpells", Job.Wizard)
  val taoistSpells = pool("taoistSpells", Job.Taoist)

  /** 这个职业「先做的事」（战士是全部出招先后） */
  def moves(job: Job): Key[Vector[BotPlay]] = job match
    case Job.Warrior => warriorMoves
    case Job.Wizard  => wizardMoves
    case Job.Taoist  => taoistMoves

  /** 这个职业的攻击招池；战士没有 */
  def spells(job: Job): Option[Key[Vector[BotPlay]]] = job match
    case Job.Warrior => None
    case Job.Wizard  => Some(wizardSpells)
    case Job.Taoist  => Some(taoistSpells)

  // ---------- 走位（#1853，用户 12-09 16:26 定「走位进打分」；代替 #1716 的「躲近战」招）、魔法盾一破就补 ----------
  /**
   * 走位时自己预计挨的打（贴身的敌人、敲人的火墙）按自己价值的百分之几算进站位的分（法师、道士各一个）：
   * 0 = 不为躲打挪步、不绕火墙（#1562 「不退步不躲火墙」），只为放更好的招靠近
   */
  val wizardSafetyPct = int("wizardSafetyPct", 0, 10_000)
  val taoistSafetyPct = int("taoistSafetyPct", 0, 10_000)
  /** 谁算贴身的威胁：这些职业的敌人（玩家），另加盯着我打的近战怪（宝宝） */
  val dodgeFrom = choices("dodgeFrom", Job.values.toSeq, _.label, 0)
  /** 近战的人离我这么多格内（含）就打得到我（刺杀） */
  val dodgeNear = int("dodgeNear", 1, 10)
  /** 在一条直线上（横竖斜）这么多格内（含）也算打得到（冲撞）；0 = 不看直线 */
  val dodgeLine = int("dodgeLine", 0, 10)
  /** 这么久（毫秒）内打过我的才算威胁（正盯着我打的也算） */
  val dodgeHitMs = long("dodgeHitMs", 0, 60_000)
  /** 在施法距离内挪一步后，至少隔这么久（毫秒）才再挪，中间照常放技能，防止一直跑不出手 */
  val dodgeGapMs = long("dodgeGapMs", 0, 60_000)
  /** 魔法盾没了（打破、到时）马上想一次，不等下一轮（1 开 0 关） */
  val shieldReflex = flag("shieldReflex")

  /** 这个职业走位时自己挨打算几成；战士不按分走位 */
  def safety(job: Job): Option[Key[Int]] = job match
    case Job.Warrior => None
    case Job.Wizard  => Some(wizardSafetyPct)
    case Job.Taoist  => Some(taoistSafetyPct)

  ascending(rushMinDist, rushMaxDist)

  /**
   * 玩家智能挂机用的那一列（#1834，用户 12-09 定）：法师、道士开着自动打怪、被打还手时照这一列的 wizardSpells / taoistSpells 打分挑招，
   * 打分的键（focusEdgePct、fireWallTicks、killBonusPct、slowWorthPct、poisonWorthPct、healWorthPct、manaWorth、castSharpness、castShortlistPct）
   * 也取这一列；别的键（含 wizardMoves / taoistMoves，挂机的辅助走设置里的自动开关）不管玩家。
   */
  val Autopilot = "挂机"

  /** 挂机那一列要有，它的出招池只写攻击魔法（玩家的辅助走设置里的自动开关，#1852） */
  override def verify(t: Tables, catalog: mir.data.Catalog): List[String] = check(t.botTactics)

  def check(s: Styles): List[String] =
    s(Autopilot).fold(List(s"$file：要有「$Autopilot」一列（玩家智能挂机的出招，#1834）")) { v =>
      Job.values.toList.flatMap(spells).flatMap { k =>
        v(k).filterNot(_.move.attackSpell).map(_.label) match
          case Vector() => Nil
          case bad      => List(s"$file：「$Autopilot」列 ${k.name} 只能写攻击招，${bad.mkString("、")} 走设置里的自动开关（#1852）")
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

  /** 人机挑攻击招的调试日志（#1851）：1 = 每次按分挑招都在服务端日志记一条各招的分和挑中的（Chronicle.BotCast），0 = 不记 */
  val castLog       = flag("castLog")

  ascending(roamMinDist, roamMaxDist)
