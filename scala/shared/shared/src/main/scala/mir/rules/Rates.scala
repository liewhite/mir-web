package mir.rules

import mir.core.{Exp, MonsterName}
import mir.data.{DropDef, ItemDef, SkillDef, Span}
import mir.model.Job

/** 爆率上怪分两档：普通怪和 boss（数据表没有这个标记，名单见 Rates.bosses）。 */
enum MonsterRank:
  case Common, Boss

/**
 * 倍率（用户 11-23 在 #1137 定：大幅降低升级难度、大幅提高爆率、每只怪能爆什么不变；爆率 11-24 在 #1241 改定）。
 * 原版数值在 game.json 里不动，只在这里换算。照 TS 版 game/src/world/rates.ts 移植。
 * 全局倍数（经验、爆率、熟练度、诱惑、每只最多掉几件、掉落保护、骷髅赶路）#1452 起在数值表 tables/rates.tsv（数值和谁哪天定的都写在表里），
 * 这里只是按名字取现在生效的那份（mir.tuning.Tuning）；其余的还在代码里，逐张迁入表。
 */
object Rates:
  private def t = mir.tuning.Tuning.current.rates
  /** 打怪经验倍数（表 rates.tsv） */
  def exp: Int = t.exp
  /** 掉落概率倍数（所有怪、所有物品），最高 100%（表 rates.tsv） */
  def drop: Int = t.drop
  /** boss 掉高级装备（要求 20 级以上，或要求攻击/魔法/道术）的概率下限；普通怪没有保底（#1241） */
  val bossHighEquipMin: Double = 0.1
  val highEquipLevel: Int      = 20
  /**
   * 爆率算 boss 的怪（用户 11-24 在 #1241 定手写名单）：教主和王及其「暗之」版本；守卫、城墙不算。
   * 新加 boss 往这里补（TS 版 rates.ts 的 BOSSES 同步）。
   */
  val bosses: Set[MonsterName] = Set(
    "沃玛教主", "祖玛教主", "千年树妖", "石墓尸王", "牛魔王", "赤月恶魔", "双头金刚", "双头血魔", "黄泉教主", "虹魔教主",
    "暗之沃玛教主", "暗之牛魔王", "暗之双头金刚", "暗之双头血魔", "暗之黄泉教主", "暗之虹魔教主",
    "魔龙教主",   // 1.80 魔龙血域（#1313）
    "暗之魔龙教主", // 幻境十层，本服加（用户 11-26，#1329）
    "暗之赤月恶魔", // 幻境十层，本服加（用户 11-26，#1331）
    // 圣域四档怪（用户 11-26，#1332）：血 12000、攻 200~300
    "圣域血魔", "圣域金刚", "圣域修罗", "圣域教主", "圣域魔魂", "圣域牛魔王"
  ).map(MonsterName(_))
  def rankOf(m: MonsterName): MonsterRank = if bosses(m) then MonsterRank.Boss else MonsterRank.Common
  // 刷新间隔封顶和随之打折的爆率见 Respawn（11-30 #1471 起按怪配表，取代 #1262 的 boss 最长 2 小时）
  /**
   * boss（Rates.bosses）走路每格最多多少毫秒（用户 11-26 在 #1333 定：所有 boss 移动加快，接近人的跑步速度）。
   * 人跑步 2 格 600 毫秒＝每秒 3.3 格；boss 取它的九成左右：每格 333 毫秒，服务端 50 毫秒一步取整后实际每格约 350 毫秒＝每秒约 2.9 格，
   * 追得上走路的人（每秒 1.7 格），跑步的人能慢慢拉开。数据表更快的照数据表；本来不走的（走路间隔 0、原地不动的）照旧不动。
   */
  val bossWalkMs: Int = 333

  /** 怪平时的走路间隔（毫秒）：数据表的 WALK_SPD，boss 再封顶 bossWalkMs */
  def walkMs(m: MonsterName, tableMs: Int): Int = rankOf(m) match
    case MonsterRank.Boss   => math.min(tableMs, bossWalkMs)
    case MonsterRank.Common => tableMs
  /** 怪掉的东西只给归属者和他的队友捡的时间（毫秒，表 rates.tsv），见 Ward */
  def lootWardMs: Long = t.lootWardMs
  /** 召唤骷髅没仗打、往主人身边赶时每格最多多少毫秒（表 rates.tsv），打怪追怪照原版公式 SpellRules.skeletonWalkMs */
  def petCatchUpMs: Int = t.petCatchUpMs
  /** 打死一只怪最多掉几件物品（金币不算；一叠可叠物算一件；表 rates.tsv），多了按 DropRules.cap 留最稀有的 */
  def maxDropsPerKill: Int = t.maxDropsPerKill
  /** 诱惑之光收服概率倍数，最高 100%（表 rates.tsv） */
  def tame: Int = t.tame
  /** 战士的攻击、防御、魔防（上下限都乘，含装备加成，四舍五入）倍数（用户 11-24 在 #1176 定 1.5，11-25 在 #1285 提到 1.8） */
  val warriorBody: Double = 1.8
  /** 法师攻击魔法（火球、雷电、冰咆哮、火墙等）算出的伤害再乘的倍数，四舍五入；不动魔法面板和魔法盾（用户 11-25 在 #1285 定 1.3，11-27 在 #1372 提到 1.5） */
  val mageSpell: Double = 1.5
  /**
   * 战士在装备攻速之外白送的攻速档（每档两刀间隔 −60 毫秒，不穿攻速装 900 → 720 毫秒；用户 11-26 在 #1349 定 +3 档：
   * 算上怪的防御后大多数怪法师输出比战士高）。和装备攻速叠加，仍受攻速档上限、间隔下限和挥刀动画的限制。
   */
  val warriorHitSpeed: Int = 3
  /**
   * 神兽（两种形态）的成长（用户 11-25 在 #1285 要削弱初始攻防魔防和成长）：技能每级 +30%（骷髅 35%），
   * 道术上限每点加血 +1.6%（骷髅 1.8%）。
   * - 攻击：数据表打 85 折、每点道术 +1.2%（#1285；11-26 #1245 从 1.6% 降到 1.2%）；
   *   11-26 #1334 用户定「数量不变，攻击、防御魔防都砍一点，仍随道术涨」：底数改打 65 折。
   * - 防御、魔防：打 85 折；每点道术 +1.2% → +0.6%（#1334，同上）。赤月档道士的大神兽防 49 → 40，
   *   光芒套的宝宝在祖玛仍几乎不掉血，打赤月、魔龙的怪会掉血。
   */
  val shinsuGrowth: SummonGrowth = SummonGrowth(
    levelPermille = 300,
    hp = StatGrowth(basePermille = 1000, scPermille = 16),
    attack = StatGrowth(basePermille = 650, scPermille = 12),
    guard = StatGrowth(basePermille = 850, scPermille = 6)
  )
  /** 技能每级要的熟练度除以这个数（向上取整、至少 1；表 rates.tsv） */
  def skillTrain: Int = t.skillTrain

  /** 技能从 level（0..2）升到 level+1 实际要的熟练度：数据表数值 ÷ skillTrain。 */
  def trainNeed(d: SkillDef, level: Int): Int = trainNeed(d, level, t)
  /** 同上，按给定的一份全局倍率算（和 TS 版对照时用 TS 的倍率） */
  def trainNeed(d: SkillDef, level: Int, g: mir.tuning.GlobalRates): Int = math.max(1, (d.train(level) + g.skillTrain - 1) / g.skillTrain)

  /** 职业倍率作用到一段属性区间上（只有战士有）。 */
  def jobSpan(job: Job, s: Span): Span = job match
    case Job.Warrior =>
      def scale(v: Int) = math.floor(v * warriorBody + 0.5).toInt
      Span(scale(s.lo), scale(s.hi))
    case _ => s

  /** 职业白送的攻速档（只有战士有）。 */
  def jobHitSpeed(job: Job): Int = job match
    case Job.Warrior => warriorHitSpeed
    case _           => 0

  /** 一行爆率实际的掉落概率（0..1）：原版 × drop；boss 的高级装备至少 bossHighEquipMin。item 为空表示金币。 */
  def dropChance(rank: MonsterRank, d: DropDef, item: Option[ItemDef]): Double = dropChance(rank, d, item, t)
  /** 同上，按给定的一份全局倍率算（和 TS 版对照时用 TS 的倍率） */
  def dropChance(rank: MonsterRank, d: DropDef, item: Option[ItemDef], g: mir.tuning.GlobalRates): Double =
    val scaled = math.min(1.0, d.numerator.toDouble / d.denominator * g.drop)
    rank match
      case MonsterRank.Boss if item.exists(isHighEquip) => math.max(scaled, bossHighEquipMin)
      case _                                           => scaled

  /** 打死一只怪给的经验：数据表经验 × 复活折扣（复活一次减半），取整后乘经验倍数。 */
  def killExp(baseExp: Int, scale: Double): Exp = Exp(math.floor(baseExp * scale).toLong * exp)

  def isHighEquip(d: ItemDef): Boolean = ItemKind.of(d) match
    case ItemKind.Equip(_) => d.need != 0 || d.needLevel >= highEquipLevel
    case _                 => false
