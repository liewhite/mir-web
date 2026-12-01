package mir.rules

import mir.core.ItemName
import mir.model.{EquipSlot, GearTier, Job, Sex}
import mir.tuning.{BotTier, Tuning}

/**
 * 人机（#1440，用户 11-29 定，原版没有）：战法道三人一组、穿本职业整套装备、主动打玩家、会放技能、互相配合。
 * 现在用在攻沙巴克（#1441，SiegeRules）和试炼房的对手（#1515，TrialRules）；牛魔寺庙大厅刷人机 11-29 撤掉，代码 12-01 #1536 删了。
 * 人机是服务端里没人操作的玩家角色：走、打、放技能、喝药和真人走同一套规则（Combat、技能处理器、PlayerOps.useItem），不作弊；
 * 阵营算野怪（Look.side），杀它不涨 PK 值，被它杀按普通死亡（不掉东西，#1474 只有被玩家杀才掉）；不存档、不算在线人数。打法在 mir.world.BotAi。
 * 用户定的数和自己定的难度旋钮在数值表（#1479 迁入，数和谁哪天定的写在表里）：各档的攻沙巴克比例、等级、经验、
 * 每件装备掉率、带药量、道士带的符和药粉在 bots.tsv（mir.tuning.BotTier），每档每职业穿什么在 bot-outfits.tsv（#1536）。
 * 代码里自己定的（难度旋钮，没进表）：技能都 3 级、反应延迟等打法（BotTactics）。
 * 道士照玩家的上限召满骷髅（48 级起是白虎）和神兽各 SpellRules.SummonsEach 只，死了有符有蓝就补召（用户 11-29 17:35 #1441）。
 */
object BotSquads:
  /** 没目标时回地盘（Squad.home），离地盘 HomeLeash 格内闲逛 */
  val HomeLeash: Int = 8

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

  /** 学会的技能（都是 3 级）：本职业打人用得上的 */
  def skills(job: Job): List[Skill] = job match
    case Job.Warrior =>
      List(Skill.OneSword, Skill.SpiritSword, Skill.PowerHit, Skill.LongHit, Skill.WideHit, Skill.FireSword, Skill.Rush)
    case Job.Wizard =>
      List(Skill.FireBall, Skill.Repel, Skill.Thunder, Skill.FireWall, Skill.FireBang, Skill.IceStorm, Skill.MagicShield)
    case Job.Taoist =>
      List(Skill.Healing, Skill.Poisoning, Skill.SoulFireBall, Skill.SoulShield, Skill.HolyArmor, Skill.Invisible, Skill.SummonSkeleton, Skill.SummonShinsu)

  val SkillLevel = 3

  /** 包裹里带的（不会掉，数量都在 bots.tsv）：药（drugs 为假时不带：不能用药的试炼房，#1515），道士再带护身符和红绿药粉（数量就是次数） */
  def supplies(t: BotTier, job: Job, drugs: Boolean = true): List[(ItemName, Int)] =
    def n(s: String) = ItemName(s)
    val potions = if !drugs then Nil else List(n("强效金创药") -> t.hpPotions, n("强效魔法药") -> t.mpPotions, n("万年雪霜") -> t.snow)
    val charms  = if job == Job.Taoist then List(n("护身符(大)") -> t.talisman, n("灰色药粉(大量)") -> t.greyPowder, n("黄色药粉(大量)") -> t.yellowPowder) else Nil
    potions.filter(_._2 > 0) ++ charms.filter(_._2 > 0)

  /** 死的时候掉什么：身上每件按本档掉率独立判，包裹（药、符）不掉 */
  def deathDrop(t: BotTier): DeathDrop = DeathDrop(bagPerTenThousand = 0, wornPerTenThousand = t.dropPerTenThousand)

/**
 * 人机打法的旋钮（#1440，难度：用户要「比较大」；不让人遛：用户 11-29 15:52 补充）。
 */
object BotTactics:
  /** 反应延迟：每次想下一步至少隔这么久（毫秒），像人一样有一点反应时间 */
  val ThinkMs: Int = 300
  /** 主动找玩家的范围（格，切比雪夫）；同组有人锁定了谁，组里的人不管多远都去 */
  val AggroRange: Int = 10
  /** 挨打后来帮忙：同组在这么远内的都改打那个人 */
  val HelpRange: Int = 15
  /** 换目标的冷却（毫秒）：锁定后这么久内不换（目标死了、离开、进安全区除外），防止玩家轮流上去拉仇恨遛它 */
  val SwitchCooldownMs: Long = 10_000
  /** 身边这么近、血比例低于 SwitchLowHpPct 的另一个玩家，过了冷却可以改打他 */
  val SwitchNear: Int = 2
  val SwitchLowHpPct: Int = 30
  /** 喝药：血低于这个百分比喝一瓶慢回的，低于 UrgentHpPct 用急救药；蓝低于 ManaPct 喝蓝。药喝完了也不逃，打到死（用户 12-01 #1519） */
  val PotionHpPct: Int = 50
  val UrgentHpPct: Int = 20
  val ManaPct: Int     = 30
  /** 两次喝药至少隔多久（同玩家自动喝药） */
  val PotionGapMs: Long = 1500
  /**
   * 法师、道士和目标保持的距离（格，用户 12-01 #1519「尽量和对手保持距离」）：贴身就退；近于 KeepMin 时退一步、回手放一招、再退，
   * 远于 CastRange 就往前。
   */
  val KeepMin: Int = 4
  /** 战士人机挨了贴身一刀后，有这么大机会（%）换到目标身边另一格再砍，逼玩家跟着转身走位（用户 12-01 #1519） */
  val SidestepPct: Int = 30
  /** 没目标时离同组的人超过这么远就往回走 */
  val Regroup: Int = 6
  /** 治愈队友：血低于这个百分比 */
  val HealPct: Int = 70
