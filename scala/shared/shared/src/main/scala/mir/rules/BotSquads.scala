package mir.rules

import mir.core.ItemName
import mir.model.{EquipSlot, GearTier, Job, Sex}
import mir.tuning.{BotParams, BotTier, Tuning}
import mir.model.DeathDrop
import mir.model.Skill

/**
 * 人机（#1440，用户 11-29 定，原版没有）：战法道三人一组、穿本职业整套装备、主动打玩家、会放技能、互相配合。
 * 现在用在攻沙巴克（#1441，SiegeRules）和试炼房的对手（#1515，TrialRules）；牛魔寺庙大厅刷人机 11-29 撤掉，代码 12-01 #1536 删了。
 * 人机是服务端里没人操作的玩家角色：走、打、放技能、喝药和真人走同一套规则（Combat、技能处理器、PlayerOps.useItem），不作弊；
 * 阵营算野怪（Look.side），杀它不涨 PK 值，被它杀不算 PK（死了掉什么看死亡掉落表 death-drop.tsv「人机」那行，#1573）；不存档、不算在线人数。打法在 mir.world.BotAi。
 * 用户定的数和自己定的难度旋钮在数值表（#1479 迁入，数和谁哪天定的写在表里）：各档的攻沙巴克比例、等级、经验、
 * 每件装备掉率、带药量、道士带的符和药粉在 bots.tsv（mir.tuning.BotTier），每档每职业穿什么在 bot-outfits.tsv（#1536）。
 * 打法的旋钮（反应延迟、找人范围、喝药门槛、技能等级等，BotTactics）在 bot-tactics.tsv（#1575）。
 * 道士照玩家的上限召满骷髅（48 级起是白虎）和神兽各 SpellRules.SummonsEach 只，死了有符有蓝就补召（用户 11-29 17:35 #1441）。
 */
object BotSquads:
  /** 没目标时回地盘（Squad.home），离地盘 HomeLeash 格内闲逛（表 bot-tactics.tsv） */
  def HomeLeash: Int = BotTactics.k(BotParams.homeLeash)

  /** 一档人机的数（人机表 bots.tsv 的一行）：每次用到时查现在生效的表，换表后新刷出、新死的人机按新数 */
  def tierOf(t: GearTier): BotTier = Tuning.current.bots(t)

  /** 一组人机：先战士、再法师、再道士 */
  val squadJobs: List[Job] = List(Job.Warrior, Job.Wizard, Job.Taoist)

  /** 一个人机位：几档、第几组（组号在一张图里不重复）、什么职业 */
  final case class Slot(tier: GearTier, squad: Int, job: Job):
    /** 头顶的名字：档位 + 职业 + 组号，带「·」，玩家起不了这种名字（角色名只许汉字字母数字下划线），不会和真人重名 */
    def name: String = s"${tier.label}${job.label}·${squad + 1}"
    /** 这档现在的数 */
    def rules: BotTier = tierOf(tier)

  /** 一身装备（装备位 → 物品名）：人机装备表 bot-outfits.tsv 里这档这职业的，衣服按性别（#1536 从代码搬进表） */
  def outfit(tier: GearTier, job: Job, sex: Sex): Map[EquipSlot, ItemName] = Tuning.current.botOutfits(tier, job).on(sex)

  /** 学会的技能（等级都是 SkillLevel）：本职业打法里用得上的（用户 12-02 #1562 定的简化打法，见 mir.world.BotAi） */
  def skills(job: Job): List[Skill] = job match
    case Job.Warrior =>
      List(Skill.OneSword, Skill.SpiritSword, Skill.PowerHit, Skill.LongHit, Skill.WideHit, Skill.FireSword, Skill.Rush)
    case Job.Wizard =>
      List(Skill.IceStorm, Skill.MagicShield)
    case Job.Taoist =>
      List(Skill.Healing, Skill.Poisoning, Skill.SoulFireBall, Skill.SoulShield, Skill.HolyArmor, Skill.SummonSkeleton, Skill.SummonShinsu)

  /** 人机学会的技能都是这一级（表 bot-tactics.tsv；换表后新刷出的人机按新数） */
  def SkillLevel: Int = BotTactics.k(BotParams.skillLevel)

  /**
   * 包裹里带的（不会掉，数量都在 bots.tsv，哪种物品在 bot-tactics.tsv，#1580）：药，道士再带护身符和红绿药粉（数量就是次数）。
   * 这张图不许喝的药由 Bots 刷出时按 DrugRule 去掉（试炼房只带蓝药，#1515、#1562）。
   */
  def supplies(t: BotTier, job: Job): List[(ItemName, Int)] =
    def n(k: BotParams.Key[String]) = ItemName(BotTactics.k(k))
    val potions = List(n(BotParams.hpPotion) -> t.hpPotions, n(BotParams.mpPotion) -> t.mpPotions, n(BotParams.urgentPotion) -> t.snow)
    val charms  = if job == Job.Taoist then List(n(BotParams.talisman) -> t.talisman, n(BotParams.greyPowder) -> t.greyPowder, n(BotParams.yellowPowder) -> t.yellowPowder) else Nil
    potions.filter(_._2 > 0) ++ charms.filter(_._2 > 0)

  /** 死的时候掉什么：身上每件按本档掉率独立判，包裹（药、符）不掉 */
  def deathDrop(t: BotTier): DeathDrop = DeathDrop(bagPerTenThousand = 0, wornPerTenThousand = t.dropPerTenThousand)

/**
 * 人机打法的旋钮（#1440，难度：用户要「比较大」；不让人遛：用户 11-29 15:52 补充）。
 * 数都在 bot-tactics.tsv（#1575，每个键的意思写在表的「说明」列），这里每次现查，换表后在场的人机下一次想事情就按新数。
 */
object BotTactics:
  /** 人机打法表里一个键现在的值 */
  def k[A](key: BotParams.Key[A]): A = Tuning.current.botTactics(key)

  /** 反应延迟：每次想下一步至少隔这么久（毫秒），再加 0～ThinkJitterMs−1 的随机 */
  def ThinkMs: Int       = k(BotParams.botThinkMs)
  def ThinkJitterMs: Int = k(BotParams.botThinkJitterMs)
  /** 主动找玩家的范围（格，切比雪夫）；同组有人锁定了谁，组里的人不管多远都去 */
  def AggroRange: Int = k(BotParams.aggroRange)
  /** 挨打后来帮忙：同组在这么远内的都改打那个人 */
  def HelpRange: Int = k(BotParams.helpRange)
  /** 换目标的冷却（毫秒）：锁定后这么久内不换（目标死了、离开、进安全区除外），防止玩家轮流上去拉仇恨遛它 */
  def SwitchCooldownMs: Long = k(BotParams.switchCooldownMs)
  /** 身边这么近、血比例低于 SwitchLowHpPct 的另一个玩家，过了冷却可以改打他 */
  def SwitchNear: Int     = k(BotParams.switchNear)
  def SwitchLowHpPct: Int = k(BotParams.switchLowHpPct)
  /** 喝药：血低于这个百分比喝一瓶慢回的，低于 UrgentHpPct 用急救药；蓝低于 ManaPct 喝蓝。药喝完了也不逃，打到死（用户 12-01 #1519） */
  def PotionHpPct: Int = k(BotParams.potionHpPct)
  def UrgentHpPct: Int = k(BotParams.urgentHpPct)
  def ManaPct: Int     = k(BotParams.manaPct)
  /** 两次喝药至少隔多久（同玩家自动喝药） */
  def PotionGapMs: Long = k(BotParams.botPotionGapMs)
  /** 没目标时离同组的人超过这么远就往回走 */
  def Regroup: Int = k(BotParams.regroup)
  /** 没目标闲逛时每次想事情有这么多 % 的机会随便走一步 */
  def WanderPct: Int = k(BotParams.botWanderPct)
  /** 战士身边能打到的敌人有这么多个起就开半月 */
  def WideHitFoes: Int = k(BotParams.wideHitFoes)
  /** 战士和目标隔这么多格（含两端）、在一条直线上时放野蛮冲撞 */
  def RushMinDist: Int = k(BotParams.rushMinDist)
  def RushMaxDist: Int = k(BotParams.rushMaxDist)
  /** 离要去的地方超过这么多格就跑（跑一下两格），近了就走 */
  def RunBeyond: Int = k(BotParams.runBeyond)
  /** 往前冲时离领头的超过这么多格就先追上 */
  def MarchKeepUp: Int = k(BotParams.marchKeepUp)
  /** 往前冲时走到路点这么近就算到了，换下一个 */
  def WaypointReach: Int = k(BotParams.waypointReach)
  /** 路被挡住走不动时转过去等这么久（毫秒）再想 */
  def StuckWaitMs: Int = k(BotParams.stuckWaitMs)
  /** 找路最多搜这么多格（防止大图上找路太费） */
  def PathNodes: Int = k(BotParams.botPathNodes)
  /** 刷出时在刷点这么多格内找空地 */
  def SpawnSpread: Int = k(BotParams.spawnSpread)
  /** 挑目标的先后（对得上前一条的先挑，都一样按远近；#1580） */
  def TargetOrder: Vector[mir.tuning.BotPrey] = k(BotParams.targetOrder)

  /**
   * 一个玩家按挑目标的先后排的键（逐条：对得上为 false，false 排在前面，按字典序比）：lowHp = 血低于 SwitchLowHpPct，
   * withPets = 带着宝宝。
   */
  def preyRank(order: Vector[mir.tuning.BotPrey], lowHp: Boolean, job: Job, withPets: Boolean): Vector[Boolean] =
    import mir.tuning.BotPrey
    order.map {
      case BotPrey.LowHp     => !lowHp
      case BotPrey.Wizard    => job != Job.Wizard
      case BotPrey.PetTaoist => !(job == Job.Taoist && withPets)
      case BotPrey.Taoist    => job != Job.Taoist
      case BotPrey.Warrior   => job != Job.Warrior
    }
