package mir.rules

import mir.core.ItemName
import mir.model.{EquipSlot, Job, Sex}
import mir.tuning.{BotAim, BotParams, BotPlay, BotPrey, BotRank, EscortPrey, HuntPrey, Tuning}
import mir.model.DeathDrop
import mir.model.Skill

/**
 * 人机（#1440，用户 11-29 定，原版没有）：穿整套装备、主动打玩家、会放技能、互相配合。
 * 现在用在各图的人机站点（#1570 卧龙山庄起，#1626 起站点表 bot-spots.tsv 各图通用：守点或沿路线巡逻）和试炼房的对手（#1515，TrialRules）；
 * 攻沙巴克（#1441）12-03 #1626 删了。
 * 人机是服务端里没人操作的玩家角色：走、打、放技能、喝药和真人走同一套规则（Combat、技能处理器、PlayerOps.useItem），不作弊；
 * 阵营算野怪（Look.side），杀它不涨 PK 值，被它杀不算 PK（死了掉什么看死亡掉落表 death-drop.tsv「人机」那行，#1573）；不存档、不算在线人数。打法在 mir.world.BotAi。
 * 各档的数在人机档表 bot-ranks.tsv（名字、一组几个职业、等级、经验、掉率、套装、带的药符、风格（bot-tactics.tsv 的哪一列，#1707 起代替原「喝药方式」列）、补齐、放大和快慢），
 * 套装在 bot-outfits.tsv，另掉的在 bot-drops.tsv，打法的旋钮（反应延迟、喝药门槛、技能等级、叫帮手范围等，BotTactics）在 bot-tactics.tsv（#1575）。
 * 道士照玩家的上限召满骷髅（48 级起是白虎）和神兽各 SpellRules.SummonsEach 只，死了有符有蓝就补召（用户 11-29 17:35 #1441）。
 */
object BotSquads:
  /** 人机档表里的一档：每次用到时查现在生效的表，换表后新刷出、新死的人机按新数 */
  def rank(key: String): Option[BotRank] = Tuning.current.botRanks(key)

  /** 这一档的打法（bot-ranks.tsv「风格」那一列，#1707）；表里没这档了照标准 */
  def tactics(key: String): BotTactics = rank(key).fold(BotTactics.standard)(BotTactics.of)

  /** 一身装备（装备位 → 物品名）：这一档的套装里这个职业的（bot-outfits.tsv），衣服按性别；套装里没这个职业就光着 */
  def outfit(rk: BotRank, job: Job, sex: Sex): Map[EquipSlot, ItemName] =
    Tuning.current.botOutfits(rk.outfit, job).fold(Map.empty)(_.on(sex))

  /** 学会的技能（等级都是 BotTactics.SkillLevel）：本职业打法里用得上的（用户 12-02 #1562 定的简化打法，见 mir.world.BotAi） */
  def skills(job: Job): List[Skill] = job match
    case Job.Warrior =>
      List(Skill.OneSword, Skill.SpiritSword, Skill.PowerHit, Skill.LongHit, Skill.WideHit, Skill.FireSword, Skill.Rush)
    case Job.Wizard =>
      List(Skill.IceStorm, Skill.MagicShield, Skill.Thunder) // 雷电：雇佣兵法师打怪（#1711）
    case Job.Taoist =>
      List(Skill.Healing, Skill.Poisoning, Skill.SoulFireBall, Skill.SoulShield, Skill.HolyArmor, Skill.SummonSkeleton, Skill.SummonShinsu)

  /**
   * 包裹里带的（不会掉，数量在 bot-ranks.tsv，哪种物品在 bot-tactics.tsv 这档风格那一列，#1580、#1707）：药（含太阳水），道士再带护身符和红绿药粉（数量就是次数），写 0 的不带。
   * 带了就喝，不看这张图的许喝药规矩（用户 12-07 #1707：只一个开关；试炼房对手只配蓝药、卧龙山庄不配急救药太阳水，都写在档表里）。
   */
  def supplies(rk: BotRank, job: Job): List[(ItemName, Int)] =
    val tac     = BotTactics.of(rk)
    def n(k: BotParams.Key[String]) = ItemName(tac.k(k))
    val t       = rk.supplies
    val potions = List(n(BotParams.hpPotion) -> t.hpPotions, n(BotParams.mpPotion) -> t.mpPotions, n(BotParams.urgentPotion) -> t.urgent,
      n(BotParams.sunPotion) -> t.sun)
    val charms  = if job == Job.Taoist then List(n(BotParams.talisman) -> t.talisman, n(BotParams.greyPowder) -> t.greyPowder, n(BotParams.yellowPowder) -> t.yellowPowder) else Nil
    potions.filter(_._2 > 0) ++ charms.filter(_._2 > 0)

  /** 死的时候掉什么：身上每件按这一档的掉率独立判，包裹（药、符）不掉 */
  def deathDrop(rk: BotRank): DeathDrop = DeathDrop(bagPerTenThousand = 0, wornPerTenThousand = rk.wornDropPerTenThousand)

/**
 * 人机打法的旋钮（#1440，难度：用户要「比较大」；不让人遛：用户 11-29 15:52 补充）：bot-tactics.tsv 的一列（一种风格，#1707）。
 * 数都在 bot-tactics.tsv（#1575，每个键的意思写在表的「说明」列）。别存着用：每次从 BotTactics.of / standard 现取，换表后在场的人机下一次想事情就按新数。
 */
final class BotTactics private (v: BotParams.Values):
  /** 这一列里一个键的值 */
  def k[A](key: BotParams.Key[A]): A = v(key)

  /** 反应延迟：每次想下一步至少隔这么久（毫秒），再加 0～ThinkJitterMs−1 的随机 */
  def ThinkMs: Int       = k(BotParams.botThinkMs)
  def ThinkJitterMs: Int = k(BotParams.botThinkJitterMs)
  // 警戒范围各处不同（#1593，mir.world.Watch）：站点上的组在 bot-spots.tsv「范围」，试炼房在 trial-room.tsv
  /** 换目标的冷却（毫秒）：锁定后这么久内不换（目标死了、离开、进安全区除外），防止玩家轮流上去拉仇恨遛它 */
  def SwitchCooldownMs: Long = k(BotParams.switchCooldownMs)
  /** 身边这么近、血比例低于 SwitchLowHpPct 的另一个玩家，过了冷却可以改打他 */
  def SwitchNear: Int     = k(BotParams.switchNear)
  def SwitchLowHpPct: Int = k(BotParams.switchLowHpPct)
  /** 喝药：血低于这个百分比喝一瓶慢回的，低于 UrgentHpPct 用急救药；蓝低于 ManaPct 喝蓝。药喝完了也不逃，打到死（用户 12-01 #1519） */
  def PotionHpPct: Int = k(BotParams.potionHpPct)
  def UrgentHpPct: Int = k(BotParams.urgentHpPct)
  def ManaPct: Int     = k(BotParams.manaPct)
  /** 太阳水：血低于 SunHpPct 或蓝低于 SunMpPct 就喝（#1707） */
  def SunHpPct: Int = k(BotParams.sunHpPct)
  def SunMpPct: Int = k(BotParams.sunMpPct)
  /** 两次喝药至少隔多久（同玩家自动喝药） */
  def PotionGapMs: Long = k(BotParams.botPotionGapMs)
  /** 没目标时离同组的人超过这么远就往回走 */
  def Regroup: Int = k(BotParams.regroup)
  /** 没目标时回站点中心，离中心 HomeLeash 格内闲逛 */
  def HomeLeash: Int = k(BotParams.homeLeash)
  /** 站点上的人机：一个挨打，身边几格内的人机一起记仇（#1591） */
  def HelpRange: Int = k(BotParams.botHelpRange)
  /** 人机学会的技能都是这一级（换表后新刷出的人机按新数） */
  def SkillLevel: Int = k(BotParams.skillLevel)
  /** 没目标闲逛时每次想事情有这么多 % 的机会随便走一步 */
  def WanderPct: Int = k(BotParams.botWanderPct)
  /** 战士身边能打到的敌人有这么多个起就开半月 */
  def WideHitFoes: Int = k(BotParams.wideHitFoes)
  /** 战士和目标隔这么多格（含两端）、在一条直线上时放野蛮冲撞 */
  def RushMinDist: Int = k(BotParams.rushMinDist)
  def RushMaxDist: Int = k(BotParams.rushMaxDist)
  /** 巡逻时离领头的超过这么多格就先追上 */
  def MarchKeepUp: Int = k(BotParams.marchKeepUp)
  /** 巡逻时走到路线上的点这么近就算到了，换下一个 */
  def WaypointReach: Int = k(BotParams.waypointReach)
  /** 路被挡住走不动时转过去等这么久（毫秒）再想 */
  def StuckWaitMs: Int = k(BotParams.stuckWaitMs)
  /** 找路最多搜这么多格（防止大图上找路太费） */
  def PathNodes: Int = k(BotParams.botPathNodes)
  /** 刷出时在刷点这么多格内找空地 */
  def SpawnSpread: Int = k(BotParams.spawnSpread)
  /** 挑目标的先后（对得上前一条的先挑，都一样按远近；#1580） */
  def TargetOrder: Vector[BotPrey] = k(BotParams.targetOrder)
  /** 有目标时多久没走动没出手算发呆（#1707 看门狗） */
  def StallMs: Long = k(BotParams.botStallMs)
  /** 这个职业的出招先后（#1707；#1711 起每招可带「对人/对怪」条件） */
  def moves(job: Job): Vector[BotPlay] = k(BotParams.moves(job))
  /** 挑目标的策略（#1710）：守点警戒、护主、追杀（#1723） */
  def Aim: BotAim = k(BotParams.targeting)
  /** 护主先挑哪类（#1710） */
  def EscortOrder: Vector[EscortPrey] = k(BotParams.escortOrder)
  /** 护主的拴绳：离主人超过这么多格放下目标回去，主人这么多格内的才打（#1710） */
  def EscortLeash: Int = k(BotParams.escortLeash)
  /** 跟着主人的人机没目标时离主人超过这么多格就走过去（#1710） */
  def FollowNear: Int = k(BotParams.followNear)
  /** 追杀先挑哪类（#1723 赏金猎人） */
  def HuntOrder: Vector[HuntPrey] = k(BotParams.huntOrder)
  /** 遛人（#1716）：躲哪些职业的敌人；多近算贴身、直线上多远也算；多久内打过我才躲；两次躲最少隔多久 */
  def DodgeFrom: Vector[Job] = k(BotParams.dodgeFrom)
  def DodgeNear: Int         = k(BotParams.dodgeNear)
  def DodgeLine: Int         = k(BotParams.dodgeLine)
  def DodgeHitMs: Long       = k(BotParams.dodgeHitMs)
  def DodgeGapMs: Long       = k(BotParams.dodgeGapMs)
  /** 组里哪些职业当靠山、躲到离靠山最多几格（#1716） */
  def CoverJobs: Vector[Job] = k(BotParams.coverJobs)
  def CoverLeash: Int        = k(BotParams.coverLeash)
  /** 魔法盾一没就马上想一次（#1716） */
  def ShieldReflex: Boolean = k(BotParams.shieldReflex)
  /** 游荡（#1722）：每段挑多远的格子、走多久没到就换 */
  def RoamMinDist: Int   = k(BotParams.roamMinDist)
  def RoamMaxDist: Int   = k(BotParams.roamMaxDist)
  def RoamGiveUpMs: Long = k(BotParams.roamGiveUpMs)
  /** 整图随机落点离真人至少几格（#1722） */
  def LandingAway: Int = k(BotParams.landingAway)
  /** 补齐时刻上下浮动几 %（#1722） */
  def RefillJitterPct: Int = k(BotParams.refillJitterPct)

object BotTactics:
  /** 「标准」那一列 */
  def standard: BotTactics = BotTactics(Tuning.current.botTactics.base)

  /** 某种风格那一列；表里没有这一列（换表校验会拦，只防万一）照标准 */
  def of(style: String): BotTactics = Tuning.current.botTactics(style).fold(standard)(BotTactics(_))

  /** 这一档用的风格 */
  def of(rk: BotRank): BotTactics = of(rk.style)

  /**
   * 一个玩家按挑目标的先后排的键（逐条：对得上为 false，false 排在前面，按字典序比）：lowHp = 血低于 SwitchLowHpPct，
   * withPets = 带着宝宝。
   */
  def preyRank(order: Vector[BotPrey], lowHp: Boolean, job: Job, withPets: Boolean): Vector[Boolean] =
    order.map {
      case BotPrey.LowHp     => !lowHp
      case BotPrey.Wizard    => job != Job.Wizard
      case BotPrey.PetTaoist => !(job == Job.Taoist && withPets)
      case BotPrey.Taoist    => job != Job.Taoist
      case BotPrey.Warrior   => job != Job.Warrior
    }
