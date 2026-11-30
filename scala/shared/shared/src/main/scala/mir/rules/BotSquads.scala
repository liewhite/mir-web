package mir.rules

import mir.core.{Exp, ItemName, MapId}
import mir.model.{EquipSlot, GearTier, Job, Sex}

/**
 * 人机（#1440，用户 11-29 定，原版没有）：牛魔寺庙大厅里刷战法道三人一组的人机，穿本职业整套装备，主动打玩家、会放技能、互相配合。
 * 人机是服务端里没人操作的玩家角色：走、打、放技能、喝药和真人走同一套规则（Combat、技能处理器、PlayerOps.useItem），不作弊；
 * 阵营算野怪（Look.side），杀它不涨 PK 值，被它杀按普通死亡（不掉东西，#1474 只有被玩家杀才掉）；不存档、不算在线人数。打法在 mir.world.BotAi。
 *
 * 用户定的数（11-29 #1440，改数先问用户）：
 *  - 地图：牛魔寺庙大厅 D2079，原有的牛魔王、暗之牛魔王、牛魔怪照旧刷；
 *  - 组数（越高档越少）：沃玛 4、祖玛 3、赤月 2、雷霆 1、终极 1，共 11 组 33 人；死后 10 分钟在图上随机位置重刷；
 *  - 掉落：只掉身上穿的装备，每件独立判：沃玛 5%、祖玛 4%、赤月 3%、雷霆 2.5%、终极 2%，不乘爆率倍率、没有 boss 保底；
 *  - 经验（实际拿到的，已含 ×100，不再乘 Rates.exp）：沃玛 20 万、祖玛 30 万、赤月 50 万、雷霆 80 万、终极 120 万。
 * 用户没定、这里自己定的（难度旋钮）：各档人机等级、带的药量、技能都 3 级、反应延迟（BotTactics）。
 * 道士照玩家的上限召满骷髅（48 级起是白虎）和神兽各 SpellRules.SummonsEach 只，死了有符有蓝就补召（用户 11-29 17:35 #1441）。
 */
object BotSquads:
  /** 刷人机的地图：牛魔寺庙大厅 */
  val map: MapId = MapId("D2079")

  /** 死后多久在图上随机位置重刷（毫秒） */
  val RespawnMs: Long = 10 * 60_000L

  /**
   * 门口缓冲区（用户 11-29 #1440 定：上线后人机堵在入口落点，进图就死）：
   * 离进图落点 DoorSafe 格以内的玩家人机不打（追着的人进去了就放下）；人机自己离落点 DoorKeepOut 格以内不进——
   * 比保护区再远一个技能射程，玩家也没法站在保护区里放技能白打人机。距离按切比雪夫。
   */
  val DoorSafe: Int    = 15
  val DoorKeepOut: Int = DoorSafe + SpellRules.CastRange + 1

  /** 这张图的进图落点（别的图传进来的门的落点、传送菜单的落点）；不刷人机的图为空。服务端判定和客户端画分界线共用。 */
  def doors(d: mir.data.GameData, m: MapId): Vector[mir.core.Cell] =
    if m != map then Vector.empty
    else (d.routes.filter(_.to == m).map(_.target) ++ d.teleports.filter(_.map == m).map(_.at)).distinct.toVector

  /** 离最近的落点几格（切比雪夫）；没有落点为 Int.MaxValue */
  def fromDoor(doors: Vector[mir.core.Cell], c: mir.core.Cell): Int = doors.map(_.chebyshev(c)).minOption.getOrElse(Int.MaxValue)
  /** 每组的地盘（开图时挑，尽量彼此分开）离落点至少这么远；没目标时回地盘，离地盘 HomeLeash 格内闲逛 */
  val HomeMinFromDoor: Int = 30
  val HomeLeash: Int       = 8

  /**
   * 一档人机：几组、多少级、打死给多少经验、身上每件装备掉落的概率（万分之几）、带几瓶药。
   * hpPotions / mpPotions 是慢回的强效金创药 / 强效魔法药，snow 是急救的万年雪霜（一下回 100 血 100 蓝）。
   */
  final case class Tier(
      tier: GearTier,
      squads: Int,
      level: Int,
      exp: Exp,
      dropPerTenThousand: Int,
      hpPotions: Int,
      mpPotions: Int,
      snow: Int
  )

  val tiers: List[Tier] = List(
    Tier(GearTier.Woma, squads = 4, level = 35, exp = Exp(200_000), dropPerTenThousand = 500, hpPotions = 6, mpPotions = 6, snow = 3),
    Tier(GearTier.Zuma, squads = 3, level = 40, exp = Exp(300_000), dropPerTenThousand = 400, hpPotions = 8, mpPotions = 8, snow = 4),
    Tier(GearTier.Redmoon, squads = 2, level = 44, exp = Exp(500_000), dropPerTenThousand = 300, hpPotions = 10, mpPotions = 10, snow = 5),
    Tier(GearTier.Thunder, squads = 1, level = 48, exp = Exp(800_000), dropPerTenThousand = 250, hpPotions = 12, mpPotions = 12, snow = 6),
    Tier(GearTier.Ultimate, squads = 1, level = 52, exp = Exp(1_200_000), dropPerTenThousand = 200, hpPotions = 15, mpPotions = 15, snow = 8)
  )

  /** 一组人机：先战士、再法师、再道士 */
  val squadJobs: List[Job] = List(Job.Warrior, Job.Wizard, Job.Taoist)

  /** 一个人机位：几档、第几组（组号在一张图里不重复）、什么职业（大厅的重刷时还是这个位） */
  final case class Slot(tier: Tier, squad: Int, job: Job):
    /** 头顶的名字：档位 + 职业 + 组号，带「·」，玩家起不了这种名字（角色名只许汉字字母数字下划线），不会和真人重名 */
    def name: String = s"${tier.tier.label}${job.label}·${squad + 1}"

  /** 某档的数（攻沙巴克按档位配人机时用，#1441） */
  def tierOf(t: GearTier): Tier = tiers.find(_.tier == t).getOrElse(tiers.head)

  /** 大厅的全部人机位，按档位、组、职业排好（组号全图连着编） */
  val hallSlots: List[Slot] =
    val squads = for
      t  <- tiers
      sq <- (0 until t.squads).toList
    yield t
    squads.zipWithIndex.flatMap((t, key) => squadJobs.map(job => Slot(t, key, job)))

  /**
   * 大厅开不开人机：11-29 16:33 上线后人机堵门，用户 17:10 定撤掉大厅人机、人机只用在攻沙巴克（#1441），所以关着。
   * 人机本身（打法、装备、掉落、门口缓冲区）都留着，攻沙巴克接着用。
   */
  val HallOpen: Boolean = false

  /** 开图时这张图刷的人机位 */
  def slots(m: MapId): List[Slot] = if HallOpen && m == map then hallSlots else Nil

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

  /** 包裹里带的（不会掉）：药，道士再带护身符和红绿药粉（数量就是次数） */
  def supplies(t: Tier, job: Job): List[(ItemName, Int)] =
    val potions = List(n("强效金创药") -> t.hpPotions, n("强效魔法药") -> t.mpPotions, n("万年雪霜") -> t.snow)
    val charms  = if job == Job.Taoist then List(n("护身符(大)") -> 600, n("灰色药粉(大量)") -> 500, n("黄色药粉(大量)") -> 500) else Nil
    potions ++ charms

  /** 这件身上的装备死的时候掉不掉（每件独立判） */
  def drops(t: Tier)(using rng: Rng): Boolean = rng.random(10_000) < t.dropPerTenThousand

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
  /** 喝药：血低于这个百分比喝一瓶慢回的，低于 FleeHpPct 用急救药并边退边喝；蓝低于 ManaPct 喝蓝 */
  val PotionHpPct: Int = 50
  val FleeHpPct: Int   = 20
  val ManaPct: Int     = 30
  /** 两次喝药至少隔多久（同玩家自动喝药） */
  val PotionGapMs: Long = 1500
  /** 法师、道士和目标保持的距离（格）：近于 KeepMin 就往后退，远于 CastRange 就往前 */
  val KeepMin: Int = 3
  /** 没目标时离同组的人超过这么远就往回走 */
  val Regroup: Int = 6
  /** 治愈队友：血低于这个百分比 */
  val HealPct: Int = 70
