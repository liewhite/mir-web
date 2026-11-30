package mir.rules

import mir.core.MonsterName
import mir.data.{MonsterDef, SkillDef, Span}
import mir.model.PoisonKind
import mir.tuning.{Tuning, Versus}

/** 一次下的毒：持续秒数和强度（绿毒是每跳掉的血，红毒是挨打加深的百分比）。 */
final case class PoisonDose(secs: Int, power: Int)

/** 宝宝的身板：血上限、攻击、防御、魔防（召唤加成或收服时定下，跟着主人换图带走）。 */
final case class PetBody(hp: Int, dc: Span, ac: Span, mac: Span)

object PetBody:
  /** 数据表原样的身板（野怪、收服的宝宝） */
  def of(d: MonsterDef): PetBody = PetBody(d.hp, d.dc, d.ac, d.mac)

/**
 * 召唤宝宝的加成：主人这个召唤技能的等级、道术上限。宝宝换形态（神兽变身）时按新形态的数据表底数重算身板，
 * 跟着主人换图带走。
 * 用户 11-28 在 #1406 定：跟着主人现在的技能等级和道术上限变（换装、升级、技能升级时重算，涨跌都跟，血按比例保留），
 * 不再像 #1209 那样定死在召唤那一刻；见 Vitals.refreshSummons。
 */
final case class Summoning(level: Int, scMax: Int):
  def body(d: MonsterDef): PetBody = SpellRules.summonedBody(d, level, scMax)

/**
 * 宝宝一项属性（血、攻击、防御魔防）的成长（千分数，免得算出 1.5400000001 这种尾数）：
 * basePermille 数据表底数打几折，scPermille 每点主人道术上限加多少（不封顶）。
 */
final case class StatGrowth(basePermille: Int, scPermille: Int):
  def base: Double                = basePermille / 1000.0
  def scBoost(scMax: Int): Double = (1000 + math.max(scMax, 0) * scPermille) / 1000.0
  /** 技能说明用：每点道术加的百分数（「1.8」） */
  def scPctText: String = StatGrowth.pct(scPermille)
  /** 技能说明用：底数折扣（「0.85」），不打折为 None */
  def baseText: Option[String] = Option.when(basePermille != 1000)(StatGrowth.ratio(basePermille))

object StatGrowth:
  private def plain(d: BigDecimal): String = d.bigDecimal.stripTrailingZeros.toPlainString
  def pct(permille: Int): String   = plain(BigDecimal(permille) / 10)
  def ratio(permille: Int): String = plain(BigDecimal(permille) / 1000)

/**
 * 召唤出来的宝宝品种：slot 占哪个召唤技能的名额，growth 按哪份成长算；走路出手节奏见 MonsterAi.petPace。
 * 白虎（#1336）占骷髅的名额，成长和节奏同神兽。
 */
enum PetBreed:
  case Skeleton, Shinsu, WhiteTiger
  def slot: MonsterName = this match
    case Skeleton | WhiteTiger => SpellRules.SkeletonPet
    case Shinsu                => SpellRules.ShinsuPet
  /** 召出它的技能（宝宝加成按主人这个技能现在的等级算，#1406） */
  def skill: Skill = this match
    case Skeleton | WhiteTiger => Skill.SummonSkeleton
    case Shinsu                => Skill.SummonShinsu
  def growth: SummonGrowth = this match
    case Skeleton             => SpellRules.StandardGrowth
    case Shinsu | WhiteTiger  => Rates.shinsuGrowth

/**
 * 召唤宝宝的成长：levelPermille 每级技能加血、攻多少；血、攻击、防御魔防（guard）各一份底数折扣和道术加成。
 */
final case class SummonGrowth(levelPermille: Int, hp: StatGrowth, attack: StatGrowth, guard: StatGrowth):
  def levelBoost(level: Int): Double = (1000 + level * levelPermille) / 1000.0

/**
 * 技能的数值公式：威力、持续秒数、成功率、范围。出处 ref/Mir176 MagicManager.cs（配置取 GameSvrConf 默认值），
 * 野蛮冲撞出自 PlayObject.Base.cs DoMotaebo。
 * 只算数、不改状态；随机数经 Rng 传入（技能说明用「全取最小 / 全取最大」的 Rng 求精确上下限，#1165）。
 * 技能等级 level 为 0–3。
 */
object SpellRules:
  private def round(x: Double): Int = math.floor(x + 0.5).toInt

  // ---------------- 范围与时间（配置默认值） ----------------

  /** 魔法锁定范围：目标格离自己超过这么多格放不出（MagicAttackRage） */
  val CastRange = 8
  /** 放完一个魔法到能放下一个（毫秒），也是带冷却的魔法的最短冷却 */
  val SpellIntervalMs = 800
  /** 爆裂火焰、冰咆哮：目标周围几格（FireBoomRage / SnowWindRange） */
  val BlastRadius = 1
  /** 地狱雷光：自己周围几格（ElecBlizzardRange） */
  val ThunderStormRadius = 2
  /** 地狱火、疾光电影打多远 */
  val HellFireLength  = 5
  val LightningLength = 8
  /** 火墙每隔多久烧一次（FireBurnEvent.Run） */
  val FireWallTickMs = 3000
  /** 幽灵盾、神圣战甲术：目标周围几格的自己人（MagMakeDefenceArea 的 3） */
  val DefenceRadius = 3
  /** 群体治疗术、集体隐身术、困魔咒：目标周围几格 */
  val GroupRadius = 1
  /**
   * 诱惑之光收服的宝宝最多几只（原版 MagTammingCount 5 只；用户 11-27 在 #1383 取消上限，11-29 在 #1431 改定 6 只）。
   * 只算诱惑来的，召唤的（isSummoned）不占名额；已经收了更多的不收走，只是不满上限前不能再诱惑。
   * 能收哪些怪见 TameMaxHp（原版的 50 级上限 MagTammingLevel 用户 11-28 在 #1414 去掉）。
   */
  val TamedMax = 6
  /** 已有 tamed 只诱惑来的宝宝时，诱惑之光为什么一定放不了（放之前提示，不扣蓝）；None 表示还有名额。 */
  def tameCapBlocker(tamed: Int): Option[String] =
    Option.when(tamed >= TamedMax)(s"诱惑来的宝宝最多 $TamedMax 只")
  /**
   * 召唤骷髅、召唤神兽召出的宝宝，同种各最多几只（原版 1 只；用户 11-24 在 #1176 定 3 只，11-27 在 #1374 改成 2 只，骷髅 2 + 神兽 2 一共 4 只）。
   * 已经召出更多的不收走，只是不满上限前不能再召。
   */
  val SummonsEach     = 2
  val SkeletonPet     = MonsterName("变异骷髅")
  val ShinsuPet       = MonsterName("神兽")
  /** 神兽有仗打时变成的大神兽（原版 g_Config.sDragon1），没仗打 60 秒变回 ShinsuPet */
  val ShinsuWarrior   = MonsterName("神兽1")
  /** 大神兽连续多久没仗打变回小神兽（TElfWarriorMonster.Run 6 * 10 * 1000） */
  val ShinsuCalmMs    = 60_000
  /**
   * 白虎：道士 WhiteTigerLevel 级起「召唤骷髅」召出的是它，占骷髅的名额（用户 11-26 在 #1336 定）。
   * 原版没有召唤白虎，外观是 1.80 客户端 Mon23 的白虎（Appr 222），贴身物理攻击；
   * 数值和大神兽一样：数据表行由素材管线照 ShinsuWarrior 抄（tools/data/baihu.json 的 StatsFrom），成长、走路出手间隔同神兽。
   */
  val WhiteTigerPet   = MonsterName("白虎")
  val WhiteTigerLevel = 48
  /** 「召唤骷髅」这次召出哪种宝宝：按道士等级 */
  def skeletonSkillPet(casterLevel: Int): MonsterName =
    if casterLevel >= WhiteTigerLevel then WhiteTigerPet else SkeletonPet
  /** 召唤出来的宝宝是哪个品种，不是召唤的为 None */
  def breedOf(pet: MonsterName): Option[PetBreed] =
    if pet == SkeletonPet then Some(PetBreed.Skeleton)
    else if pet == ShinsuPet || pet == ShinsuWarrior then Some(PetBreed.Shinsu)
    else if pet == WhiteTigerPet then Some(PetBreed.WhiteTiger)
    else None
  /** 召唤出来的宝宝占哪个召唤技能的名额（同种计数用；大神兽算神兽，白虎算骷髅），不是召唤的为 None */
  def summonedAs(pet: MonsterName): Option[MonsterName] = breedOf(pet).map(_.slot)
  /** 是不是召唤出来的宝宝（不占诱惑之光的名额） */
  def isSummoned(pet: MonsterName): Boolean = summonedAs(pet).isDefined
  /** 圣言术：怪物等级上限（MagTurnUndeadLevel） */
  val TurnUndeadLevelLimit = 50

  // ---------------- 威力 ----------------

  /**
   * 法师攻击魔法的威力：GetAttackPower(GetPower(MPow) + 魔法下限, 魔法上限 - 下限 + 1)（火球、雷电、地狱火、疾光电影、爆裂火焰、地狱雷光、冰咆哮、火墙每跳），
   * 再乘技能所属职业的「攻击技能」百分比（职业加成表 jobs.tsv，本服法师加强），四舍五入。
   * 这几个威力都吃人物幸运（luck，见 Rules.luckyPower；用户 11-26 #1320 定魔法道术也做）。
   */
  def mcDamage(d: SkillDef, level: Int, mc: Span, luck: Int)(using Rng): Int =
    Rates.jobBonus(d.job).spell(Rules.luckyPower(Rules.skillPower(Rules.magicBase(d.power), level, d.defPower) + mc.lo, mc.hi - mc.lo + 1, luck))

  /** 灵魂火符的威力（道术），再乘道士的「攻击技能」百分比（职业加成表，现在是 100%）。 */
  def scDamage(d: SkillDef, level: Int, sc: Span, luck: Int)(using Rng): Int =
    Rates.jobBonus(d.job).spell(Rules.luckyPower(Rules.skillPower(Rules.magicBase(d.power), level, d.defPower) + sc.lo, sc.hi - sc.lo + 1, luck))

  /** 治愈术、群体治疗术回多少血：GetAttackPower(GetPower(MPow) + 道术下限×2, (上限 - 下限)×2 + 1)。 */
  def heal(d: SkillDef, level: Int, sc: Span, luck: Int)(using Rng): Int =
    Rules.luckyPower(Rules.skillPower(Rules.magicBase(d.power), level, d.defPower) + sc.lo * 2, (sc.hi - sc.lo) * 2 + 1, luck)

  /**
   * 治愈术、群体治疗术不是一下回满，而是进目标的「待回治疗量」慢慢回（ObjBase.pas RM_MAGHEALING 与回复节拍）：
   * 放出后 HealingDelayMs 落到目标身上，累计不超过 HealingPoolCap；每拍回 HealingPerTick 点，
   * 一拍的间隔看目标等级（healingTickMs）；目标血满或死了，没回完的作废。
   */
  val HealingDelayMs = 800
  val HealingPoolCap = 300
  val HealingPerTick = 5

  /** 回复节拍：600 − min(400, 等级×10) 毫秒（20 级以上 200 毫秒）。 */
  def healingTickMs(level: Int): Int = 600 - math.min(400, level * 10)

  /** 待回治疗量再加一份：加完不到上限就累加，到了就是上限。 */
  def addHealing(pool: Int, amount: Int): Int = if pool + amount < HealingPoolCap then pool + amount else HealingPoolCap

  /** 怪在技能伤害比例表里算哪一类：不死系优先，再看是不是动物（玩家是 Versus.Human，见 SpellCtx.versusOf）。 */
  def versusOf(d: MonsterDef): Versus =
    if d.undead > 0 then Versus.Undead
    else if Behavior.isAnimal(d) then Versus.Animal
    else Versus.Common

  /**
   * 魔法打到某类对象的威力：乘技能伤害比例表 tables/spell-vs.tsv 的百分比（#1452）。
   * 原版的雷电术、疾光电影打不死系 ×1.5、地狱雷光只对不死系全额（MagElecBlizzard）都写在表里。
   */
  def versus(d: SkillDef, vs: Versus, power: Int): Int = Tuning.current.spellVs(d.name, vs, power)

  // ---------------- 持续时间（秒） ----------------

  /** 火墙烧多久：GetPower(10) + 魔法随机值/2。 */
  def fireWallSecs(d: SkillDef, level: Int, mc: Span)(using Rng): Int =
    Rules.skillPower(10, level, d.defPower) + (Rules.rpow(mc) >> 1)

  /** 魔法盾持续：GetPower(魔法随机值 + 15)。 */
  def shieldSecs(d: SkillDef, level: Int, mc: Span)(using Rng): Int =
    Rules.skillPower(15 + Rules.rpow(mc), level, d.defPower)

  /** 幽灵盾、神圣战甲术持续：GetAttackPower(GetPower13(60) + 道术下限×10, 道术上限 - 下限 + 1)。 */
  def defenceUpSecs(d: SkillDef, level: Int, sc: Span, luck: Int)(using Rng): Int =
    Rules.luckyPower(Rules.skillPower13(60, level, d.defPower) + sc.lo * 10, sc.hi - sc.lo + 1, luck)

  /** 幽灵盾、神圣战甲术加多少（加在魔防/防御上限）：被加者等级/7 + 1（RecalcAbilitys）。 */
  def defenceUpAmount(targetLevel: Int): Int = targetLevel / 7 + 1

  /** 隐身术、集体隐身术持续：GetPower13(30) + 道术随机值×3。 */
  def invisibleSecs(d: SkillDef, level: Int, sc: Span)(using Rng): Int =
    Rules.skillPower13(30, level, d.defPower) + Rules.rpow(sc) * 3

  /** 困魔咒困住多久：GetPower13(40) + 道术随机值×3。 */
  def holyCurtainSecs(d: SkillDef, level: Int, sc: Span)(using Rng): Int =
    Rules.skillPower13(40, level, d.defPower) + Rules.rpow(sc) * 3

  /** 绿毒每隔多久掉一次血（毫秒） */
  val PoisonTickMs = 2000

  /**
   * 施毒术下一次毒（用户 11-24 在 #1212 定）：只掷一次道术随机值，持续时间和强度都由它和技能等级确定地算出，技能本身不随机。
   * - 持续秒数：绿毒 GetPower13(40)、红毒 GetPower13(30)（施毒术没有默认威力，按等级是定数），+ 道术随机值×2
   * - 绿毒每跳掉血：道术随机值÷2 + 技能等级 + 1
   * - 红毒挨打加深百分比：10 + 技能等级×5 + 道术随机值÷2
   */
  def poisonDose(d: SkillDef, level: Int, sc: Span, kind: PoisonKind)(using Rng): PoisonDose =
    val roll = Rules.rpow(sc)
    kind match
      case PoisonKind.Green => PoisonDose(Rules.skillPower13(40, level, d.defPower) + roll * 2, roll / 2 + level + 1)
      case PoisonKind.Red   => PoisonDose(Rules.skillPower13(30, level, d.defPower) + roll * 2, 10 + level * 5 + roll / 2)

  /** 中红毒挨打的伤害：加深 pct%（四舍五入）。 */
  def redPoisonDamage(damage: Int, pct: Int): Int = round(damage * (100 + pct) / 100.0)

  /** 心灵启示看穿多久：GetPower13(道术随机值×2 + 30)。 */
  def showHpSecs(d: SkillDef, level: Int, sc: Span)(using Rng): Int =
    Rules.skillPower13(Rules.rpow(sc) * 2 + 30, level, d.defPower)

  // ---------------- 成功率 ----------------

  /** 困魔咒能不能困住这只怪：Random(4) + (施法者等级 - 1) > 怪物等级。 */
  def holyCurtainCatches(casterLevel: Int, monsterLevel: Int)(using rng: Rng): Boolean =
    rng.random(4) + (casterLevel - 1) > monsterLevel

  /** 瞬息移动成功：Random(11) < 等级×2 + 4。 */
  def spaceMoveWorks(level: Int)(using rng: Rng): Boolean = rng.random(11) < level * 2 + 4

  /** 心灵启示成功：Random(6) <= 等级 + 3。 */
  def showHpWorks(level: Int)(using rng: Rng): Boolean = rng.random(6) <= level + 3

  /** 圣言术把不死系直接打死：Random(2) + (施法者等级 - 1) > 怪物等级，怪物等级 < 50，再 Random(100) < 等级×7 + 15 + 等级差。 */
  def turnUndeadKills(casterLevel: Int, monsterLevel: Int, level: Int)(using rng: Rng): Boolean =
    rng.random(2) + (casterLevel - 1) > monsterLevel &&
      monsterLevel < TurnUndeadLevelLimit &&
      rng.random(100) < level * 7 + 15 + (casterLevel - monsterLevel)

  /** 抗拒火环推开一个比自己等级低的对象：成功时推几格，失败为 None（MagPushArround）。 */
  def repelPush(casterLevel: Int, targetLevel: Int, level: Int)(using rng: Rng): Option[Int] =
    Option.when(casterLevel > targetLevel && rng.random(20) < 6 + level * 3 + (casterLevel - targetLevel)) {
      1 + math.max(0, level - 1) + rng.random(2)
    }

  // ---------------- 野蛮冲撞 ----------------

  /** 野蛮冲撞多久能放一次（DoMotaeboTick 的 3 秒） */
  val RushCooldownMs = 3000

  /** 一次最多冲几格：max(2, 技能等级 + 1)。 */
  def rushSteps(level: Int): Int = math.max(2, level + 1)

  /** 能不能把挡路的推开一格：比自己等级低，且 Random(20) < 技能等级×4 + 6 + 等级差（DoMotaeboCanMotaebo）。 */
  def rushPushes(casterLevel: Int, targetLevel: Int, level: Int)(using rng: Rng): Boolean =
    casterLevel > targetLevel && rng.random(20) < level * 4 + 6 + (casterLevel - targetLevel)

  /**
   * 撞到的对象挨多少（扣防御前）：Random((n+1)×10) + (n+1)×10。
   * n = 技能等级 + 1 - 推着它走的格数（不小于 0），推得越少撞得越狠。
   */
  def rushImpact(level: Int, pushedSteps: Int)(using rng: Rng): Int =
    val n = math.max(0, level + 1 - pushedSteps)
    rng.random((n + 1) * 10) + (n + 1) * 10

  /** 空冲撞墙、自己挨多少（扣防御前）：Random(n×10) + (n+1)×3，n = 技能等级 + 1。 */
  def rushCrash(level: Int)(using rng: Rng): Int =
    val n = level + 1
    rng.random(n * 10) + (n + 1) * 3

  // ---------------- 诱惑之光 ----------------

  /**
   * 诱惑之光能收的怪最大血量上限（含）。
   * 原版按等级挡（MagTammingLevel 50 级、不超过施法者 2 级、不死系不行），用户 11-28 在 #1414 改定：只看血量，
   * 最大血量 1500 及以下都能诱惑（不死系也行），不看怪物和施法者等级；boss 和练功师、宝箱、稻草人类仍不行。
   * 11-28 用户在 #1416 把上限放宽到 2000（为了鹰卫；连带放开血巨人、虹魔蝎卫和圣域普通怪），boss 仍不能诱惑。
   */
  val TameMaxHp = 2000

  /** 练功师、宝箱、稻草人类：摆设性质的怪，诱惑之光不收（用户 11-28 在 #1414 定）。按名字认，数据表的 Race 和别的怪共用。 */
  def isTameFixture(name: MonsterName): Boolean =
    val n = name.value
    n == "练功师" || n == "宝箱" || n.contains("稻草人")

  /**
   * 诱惑之光不收的 boss：Rates.bosses（数值表 monster-ranks.tsv 里的 boss），加上它们带数字后缀的变体（如沃玛教主1），再加触龙神（Rates.bosses 里没有它，
   * 爆率按普通怪算，但它是猪洞 boss，用户 11-28 在 #1414 定不能诱惑）。
   */
  def isTameBoss(name: MonsterName): Boolean =
    val base = MonsterName(name.value.reverse.dropWhile(_.isDigit).reverse)
    Rates.bosses(name) || Rates.bosses(base) || base.value == "触龙神"

  /** 诱惑之光眼里这只怪属于哪一类。 */
  enum TameKind:
    /** 能不能收只看血量 */
    case Ordinary
    /** 鸡、鹿、羊、狼（原版 Animal = true，诱惑无效） */
    case Animal
    /** boss（isTameBoss） */
    case Boss
    /** 练功师、宝箱、稻草人类 */
    case Fixture

  /** 诱惑之光的对象：最大血量和类别（不看等级、不分不死系，#1414）。 */
  final case class TameTarget(maxHp: Int, kind: TameKind)

  object TameTarget:
    def of(d: MonsterDef, maxHp: Int): TameTarget =
      val kind =
        if Behavior.isAnimal(d) then TameKind.Animal
        else if isTameBoss(d.name) then TameKind.Boss
        else if isTameFixture(d.name) then TameKind.Fixture
        else TameKind.Ordinary
      TameTarget(maxHp, kind)

  /** 诱惑一次的结果。 */
  enum TameOutcome:
    /** 收为宝宝 */
    case Tamed
    /** 被定住若干秒（原版 HolySeize：不动不打，挨打解除） */
    case Seized(secs: Int)
    /** 发狂若干秒（原版 CrazyMode：见谁打谁） */
    case Crazy(secs: Int)
    /** 被诱惑之光打死（原版小概率） */
    case Killed
    /** 什么也没发生 */
    case NoEffect

  /**
   * 诱惑之光为什么一定不会成功（放之前就告诉玩家，不扣蓝）；None 表示有机会。
   * 原版这些情况也会走一遍流程、可能定住或惹怒怪物，这里改成直接提示，免得白放。
   */
  def tameBlocker(t: TameTarget): Option[String] = t.kind match
    case TameKind.Animal  => Some("鸡、鹿、羊、狼这类动物不能诱惑")
    case TameKind.Boss    => Some("boss 不能诱惑")
    case TameKind.Fixture => Some("练功师、宝箱、稻草人不能诱惑")
    case TameKind.Ordinary =>
      Option.when(t.maxHp > TameMaxHp)(s"$TameMaxHp 血以上的怪不能诱惑")

  /** 原版收服那一关的 n：Random(n) == 0 才收服，n = 最大血量/100（≤2 取 2，否则翻倍）。 */
  private def tameRollSize(maxHp: Int): Int =
    val n0 = maxHp / 100
    if n0 <= 2 then 2 else n0 * 2

  /**
   * 诱惑一只怪（MagTamming，不可诱惑的情况已由 tameBlocker 挡掉）：
   * 1. Random(4 - 技能等级) == 0 才起作用（3 级必起作用）；
   * 2. 一半机会只是定住 (技能等级×5 + 10) 秒；
   * 3. 另一半：Random(3) != 0 时惹怒（发狂 10–29 秒）；
   * 4. 收服：Random(n) == 0，n 见 tameRollSize；失败时 1/14 被打死。
   * 原版第 3、4 步之间还有一关「Random(施法者等级 + 20 + 技能等级×5) > 怪物等级 + 10」，用户 11-28 在 #1414 定去掉：成功率只看血量和技能等级。
   */
  def tame(level: Int, t: TameTarget)(using rng: Rng): TameOutcome =
    // 倍率：先按「原版收服概率 × Rates.tame」判一次；没收服再走原版流程决定定住/发狂/打死（流程里的收服改为没效果）
    if rng.random(1_000_000) < math.round(tameChance(level, t) * 1_000_000).toInt then TameOutcome.Tamed
    else
      tameOriginal(level, t) match
        case TameOutcome.Tamed => TameOutcome.NoEffect
        case other             => other

  /** 一次诱惑收服的概率（含倍率，最高 1）：各关相乘 × Rates.tame。一定不行的由 tameBlocker 挡。 */
  def tameChance(level: Int, t: TameTarget): Double =
    math.min(1.0, 1.0 / (4 - level) * 0.5 * (1.0 / 3) / tameRollSize(t.maxHp) * Rates.tame)

  /** 原版 MagTamming 的流程（去掉等级那一关，#1414；技能说明用它算定住、发狂、打死的概率）。 */
  def tameOriginal(level: Int, t: TameTarget)(using rng: Rng): TameOutcome =
    if rng.random(4 - level) != 0 then TameOutcome.NoEffect
    else if rng.random(2) != 0 then TameOutcome.Seized(level * 5 + 10)
    else if rng.random(3) != 0 then TameOutcome.Crazy(rng.random(20) + 10)
    else if rng.random(tameRollSize(t.maxHp)) == 0 then TameOutcome.Tamed
    else if rng.random(14) == 0 then TameOutcome.Killed
    else TameOutcome.NoEffect

  /**
   * 魔法盾挡掉的伤害比例：技能 0–3 级 40%/50%/60%/70%（挨打至少还掉 1 点）。
   * 本服原定 30%/40%/50%/60%，用户 11-27 在 #1372 定每级 +10%。
   */
  def shieldAbsorb(level: Int): Double = Vector(0.4, 0.5, 0.6, 0.7).lift(level).getOrElse(0.4)

  /** 一个魔法盾最多挡掉多少伤害，挡满就破：技能 0–3 级 200/400/600/800（原版没有上限，用户 11-27 在 #1373 定）。 */
  def shieldCap(level: Int): Int = Vector(200, 400, 600, 800).lift(level).getOrElse(200)

  /** 开着魔法盾挨一下：taken 实际掉的血，absorbed 这个盾累计挡掉的，broken 这下之后盾破了。 */
  final case class ShieldHit(taken: Int, absorbed: Int, broken: Boolean)

  /** 挡掉 shieldAbsorb 的比例（至少还掉 1 点），但不超过盾剩下的量；挡满 shieldCap 就破。 */
  def shieldHit(level: Int, absorbedSoFar: Int, incoming: Int): ShieldHit =
    val cap   = shieldCap(level)
    val would = incoming - math.max(1, math.round(incoming * (1 - shieldAbsorb(level))).toInt)
    val block = math.max(0, math.min(would, cap - absorbedSoFar))
    val total = absorbedSoFar + block
    ShieldHit(incoming - block, total, total >= cap)

  /**
   * 召唤骷髅（原版每级 +35%）；道术加成是本服加的（#1209），#1258 用户 11-25 定每点道术上限 +1.8%、不封顶。
   * 血、攻击、防御魔防都不打折、每点 +1.8%（#1334 削神兽时用户 11-26 定「骷髅不要削弱」）。神兽另有一份（Rates.shinsuGrowth）。
   */
  val StandardGrowth = SummonGrowth(
    levelPermille = 350,
    hp = StatGrowth(basePermille = 1000, scPermille = 18),
    attack = StatGrowth(basePermille = 1000, scPermille = 18),
    guard = StatGrowth(basePermille = 1000, scPermille = 18)
  )

  /** 召唤出来的这种宝宝按哪份成长算（神兽两种形态、白虎同一份）。 */
  def growthOf(pet: MonsterName): SummonGrowth =
    breedOf(pet).fold(StandardGrowth)(_.growth)

  /**
   * 召唤出来的宝宝：血、攻击、防御魔防各按自己那份成长 × 底数折扣 × 道术加成；技能等级加成只乘血量和攻击。
   * 几个倍数先乘在一起再四舍五入一次。
   */
  def summonedBody(base: MonsterDef, level: Int, scMax: Int): PetBody =
    val g     = growthOf(base.name)
    val lv    = g.levelBoost(level)
    val guard = g.guard.base * g.guard.scBoost(scMax)
    PetBody(
      scaled(base.hp, g.hp.base * (lv * g.hp.scBoost(scMax))),
      scaled(base.dc, g.attack.base * (lv * g.attack.scBoost(scMax))),
      scaled(base.ac, guard),
      scaled(base.mac, guard)
    )

  private def scaled(v: Int, k: Double): Int    = math.floor(v * k + 0.5).toInt
  private def scaled(s: Span, k: Double): Span = Span(scaled(s.lo, k), scaled(s.hi, k))

  /** 召唤骷髅的走路、出手间隔（毫秒）：1200 - 技能等级×250（0 级 1200、3 级 450）、3000 - 技能等级×600（0 级 3000、3 级 1200）（WhiteSkeleton.cs RecalcAbilitys；出手 #1276）。 */
  def skeletonWalkMs(level: Int): Int = 1200 - level * 250
  def skeletonHitMs(level: Int): Int  = 3000 - level * 600

  /** 宝宝往主人身边赶时每格最多多少毫秒：只有召唤骷髅加快（Rates.petCatchUpMs，#1275），别的宝宝照自己的走路间隔。 */
  def catchUpMs(pet: MonsterName): Option[Int] =
    breedOf(pet).filter(_ == PetBreed.Skeleton).map(_ => Rates.petCatchUpMs)

  /** 收服后宝宝走路、出手间隔的上限（毫秒）：1500 - 等级×200、2000 - 等级×200。 */
  def petWalkCap(level: Int): Int   = 1500 - level * 200
  def petAttackCap(level: Int): Int = 2000 - level * 200

  /** 神兽两种形态的走路、出手间隔（毫秒），level 是宝宝等级（召唤技能等级）：500 - 等级×50、1500 - 等级×100（ObjMon.pas ResetElfMon）。 */
  def shinsuWalkMs(level: Int): Int = 500 - level * 50
  def shinsuHitMs(level: Int): Int  = 1500 - level * 100
