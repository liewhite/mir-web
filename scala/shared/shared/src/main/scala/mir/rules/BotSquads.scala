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
 * 每件装备掉率、带药量在 bots.tsv（mir.tuning.BotTier）。
 * 代码里自己定的（难度旋钮，没进表）：每档穿哪几件（outfit）、技能都 3 级、反应延迟等打法（BotTactics）。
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

  private def n(s: String): ItemName = ItemName(s)

  /**
   * 一身装备（装备位 → 物品名）：照 GearTiers 的档位名单挑本职业的；衣服按性别。
   * 雷霆、终极档没有武器、头盔，拿赤月档的；终极档没有腰带靴子，拿雷霆档的。
   */
  def outfit(tier: GearTier, job: Job, sex: Sex): Map[EquipSlot, ItemName] =
    def dress(male: String, female: String) = n(if sex == Sex.Male then male else female)
    def jewels(neck: String, bracelet: String, ring: String) = Map(
      EquipSlot.Necklace  -> n(neck),
      EquipSlot.BraceletL -> n(bracelet),
      EquipSlot.BraceletR -> n(bracelet),
      EquipSlot.RingL     -> n(ring),
      EquipSlot.RingR     -> n(ring)
    )
    def feet(belt: String, boots: String) = Map(EquipSlot.Belt -> n(belt), EquipSlot.Boots -> n(boots))
    // 赤月档的武器、头盔（雷霆、终极档借用）
    val redWeapon = job match
      case Job.Warrior => "屠龙"
      case Job.Wizard  => "嗜魂法杖"
      case Job.Taoist  => "逍遥扇"
    val redHelmet = job match
      case Job.Warrior => "圣战头盔"
      case Job.Wizard  => "法神头盔"
      case Job.Taoist  => "天尊头盔"
    val thunderFeet = job match
      case Job.Warrior => feet("雷霆腰带", "雷霆战靴")
      case Job.Wizard  => feet("烈焰腰带", "烈焰魔靴")
      case Job.Taoist  => feet("光芒腰带", "光芒道靴")
    (tier, job) match
      case (GearTier.Woma, Job.Warrior) =>
        Map(EquipSlot.Weapon -> n("炼狱"), EquipSlot.Dress -> dress("重盔甲(男)", "重盔甲(女)"), EquipSlot.Helmet -> n("骷髅头盔")) ++
          jewels("幽灵项链", "幽灵手套", "龙之戒指")
      case (GearTier.Woma, Job.Wizard) =>
        Map(EquipSlot.Weapon -> n("魔杖"), EquipSlot.Dress -> dress("魔法长袍(男)", "魔法长袍(女)"), EquipSlot.Helmet -> n("道士头盔")) ++
          jewels("生命项链", "思贝儿手镯", "红宝石戒指")
      case (GearTier.Woma, Job.Taoist) =>
        Map(EquipSlot.Weapon -> n("银蛇"), EquipSlot.Dress -> dress("灵魂战衣(男)", "灵魂战衣(女)"), EquipSlot.Helmet -> n("道士头盔")) ++
          jewels("天珠项链", "心灵手镯", "铂金戒指")
      case (GearTier.Zuma, Job.Warrior) =>
        Map(EquipSlot.Weapon -> n("裁决之杖"), EquipSlot.Dress -> dress("战神盔甲(男)", "战神盔甲(女)"), EquipSlot.Helmet -> n("黑铁头盔")) ++
          jewels("绿色项链", "骑士手镯", "力量戒指")
      case (GearTier.Zuma, Job.Wizard) =>
        Map(EquipSlot.Weapon -> n("骨玉权杖"), EquipSlot.Dress -> dress("恶魔长袍(男)", "恶魔长袍(女)"), EquipSlot.Helmet -> n("黑铁头盔")) ++
          jewels("恶魔铃铛", "龙之手镯", "紫碧螺")
      case (GearTier.Zuma, Job.Taoist) =>
        Map(EquipSlot.Weapon -> n("龙纹剑"), EquipSlot.Dress -> dress("幽灵战衣(男)", "幽灵战衣(女)"), EquipSlot.Helmet -> n("黑铁头盔")) ++
          jewels("灵魂项链", "三眼手镯", "泰坦戒指")
      case (GearTier.Redmoon, Job.Warrior) =>
        Map(EquipSlot.Weapon -> n(redWeapon), EquipSlot.Dress -> dress("天魔神甲", "圣战宝甲"), EquipSlot.Helmet -> n(redHelmet)) ++
          jewels("圣战项链", "圣战手镯", "圣战戒指")
      case (GearTier.Redmoon, Job.Wizard) =>
        Map(EquipSlot.Weapon -> n(redWeapon), EquipSlot.Dress -> dress("法神披风", "霓裳羽衣"), EquipSlot.Helmet -> n(redHelmet)) ++
          jewels("法神项链", "法神手镯", "法神戒指")
      case (GearTier.Redmoon, Job.Taoist) =>
        Map(EquipSlot.Weapon -> n(redWeapon), EquipSlot.Dress -> dress("天尊道袍", "天师长袍"), EquipSlot.Helmet -> n(redHelmet)) ++
          jewels("天尊项链", "天尊手镯", "天尊戒指")
      case (GearTier.Thunder, Job.Warrior) =>
        Map(EquipSlot.Weapon -> n(redWeapon), EquipSlot.Dress -> dress("雷霆战甲(男)", "雷霆战甲(女)"), EquipSlot.Helmet -> n(redHelmet)) ++
          jewels("雷霆项链", "雷霆护腕", "雷霆战戒") ++ thunderFeet
      case (GearTier.Thunder, Job.Wizard) =>
        Map(EquipSlot.Weapon -> n(redWeapon), EquipSlot.Dress -> dress("烈焰魔衣(男)", "烈焰魔衣(女)"), EquipSlot.Helmet -> n(redHelmet)) ++
          jewels("烈焰项链", "烈焰护腕", "烈焰魔戒") ++ thunderFeet
      case (GearTier.Thunder, Job.Taoist) =>
        Map(EquipSlot.Weapon -> n(redWeapon), EquipSlot.Dress -> dress("光芒道袍(男)", "光芒道袍(女)"), EquipSlot.Helmet -> n(redHelmet)) ++
          jewels("光芒项链", "光芒护腕", "光芒道戒") ++ thunderFeet
      case (GearTier.Ultimate, _) =>
        val weapon = job match
          case Job.Warrior => "开天"
          case Job.Wizard  => "镇天"
          case Job.Taoist  => "玄天"
        val set = job match
          case Job.Warrior => jewels("战神项链", "战神手镯", "战神戒指")
          case Job.Wizard  => jewels("圣魔项链", "圣魔手镯", "圣魔戒指")
          case Job.Taoist  => jewels("真魂项链", "真魂手镯", "真魂戒指")
        Map(EquipSlot.Weapon -> n(weapon), EquipSlot.Dress -> dress("凤天魔甲", "凰天魔衣"), EquipSlot.Helmet -> n(redHelmet)) ++
          set ++ thunderFeet

  /** 学会的技能（都是 3 级）：本职业打人用得上的 */
  def skills(job: Job): List[Skill] = job match
    case Job.Warrior =>
      List(Skill.OneSword, Skill.SpiritSword, Skill.PowerHit, Skill.LongHit, Skill.WideHit, Skill.FireSword, Skill.Rush)
    case Job.Wizard =>
      List(Skill.FireBall, Skill.Repel, Skill.Thunder, Skill.FireWall, Skill.FireBang, Skill.IceStorm, Skill.MagicShield)
    case Job.Taoist =>
      List(Skill.Healing, Skill.Poisoning, Skill.SoulFireBall, Skill.SoulShield, Skill.HolyArmor, Skill.Invisible, Skill.SummonSkeleton, Skill.SummonShinsu)

  val SkillLevel = 3

  /** 包裹里带的（不会掉）：药（drugs 为假时不带：不能用药的试炼房，#1515），道士再带护身符和红绿药粉（数量就是次数） */
  def supplies(t: BotTier, job: Job, drugs: Boolean = true): List[(ItemName, Int)] =
    val potions = if !drugs then Nil else List(n("强效金创药") -> t.hpPotions, n("强效魔法药") -> t.mpPotions, n("万年雪霜") -> t.snow)
    val charms  = if job == Job.Taoist then List(n("护身符(大)") -> 600, n("灰色药粉(大量)") -> 500, n("黄色药粉(大量)") -> 500) else Nil
    potions ++ charms

  /** 这件身上的装备死的时候掉不掉（每件独立判） */
  def drops(t: BotTier)(using rng: Rng): Boolean = rng.random(10_000) < t.dropPerTenThousand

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
