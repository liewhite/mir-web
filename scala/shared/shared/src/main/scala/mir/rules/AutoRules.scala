package mir.rules

import mir.data.ItemKind

/**
 * 自动功能（设置里的开关，#1483 起由客户端 mir.auto.Pilot 执行）的门槛和间隔。设置窗的说明文字也从这里取，改了说明跟着变。
 */
object AutoRules:
  /** 自动技能放不出来（没符、没蓝）时隔多久再试；不刷提示 */
  val CastRetryMs = 3000

  /** 自动治愈术：血（加上还没回完的治疗量）低于上限的这个百分比就治（#1307） */
  val HealBelowPercent = 70

  /** 自动治愈术两次之间至少隔多久：等上一发落到身上（SpellRules.HealingDelayMs）算进待回治疗量，免得重复治 */
  val HealRetryMs = SpellRules.HealingDelayMs + 400

  /** 自动隐身：出手（打怪、放技能）现身后等这么久才补，不在打架时来回隐身耗符（#1307） */
  val ReHideAfterMs = 5000

  /** 自动打怪找怪的范围（格，#1307） */
  val HuntRadius = 8

  /**
   * 自动随机（#1350）：落地、上次出手、亲手走动之后都静下来这么久，附近还是没怪可打才飞（给掉落、宝宝跟上、玩家看一眼留时间，
   * 也免得一秒飞几次）。
   */
  val RandomQuietMs = 3000

  /** 血少自动随机（#1482）飞走后隔多久才再飞：落地后先喝药，还在挨打、血没回上来再飞 */
  val FleeGapMs = 3000

  /** 自动随机飞不了（没有随机传送卷、这张图不让随机）时，提示一次后隔多久再试 */
  val RandomRetryMs = 60_000

  /**
   * 持续施法（#1308）管的技能：对着选中的敌人放、放一次打一次的攻击技能。
   * 不含施毒术（自动施毒另管）、火墙（留在地上持续烧）、抗拒火环、困魔咒、诱惑之光这类不是用来打血的，
   * 也不含地狱火、地狱雷光（只打身前几格或身边，目标在远处时白耗蓝）。
   */
  val Sustained: Set[Skill] = Set(
    Skill.FireBall, Skill.GreatFireBall, Skill.Lightning, Skill.Thunder, Skill.FireBang, Skill.IceStorm, Skill.TurnUndead,
    Skill.SoulFireBall
  )

  /** 持续施法放不出来（没蓝、没符）停下后，自动打怪、还手隔多久再试这个技能（期间用普通攻击） */
  val BarrageRetryMs = 10000

  /** 自动施毒两次尝试之间至少隔多久（绿毒下完接着下红毒，不用等 CastRetryMs） */
  val PoisonRetryMs = 1000

  /** 自动打怪配持续施法时，还没亲手放过攻击技能就按这个顺序用学会的第一个 */
  val DefaultBarrage: List[Skill] = List(Skill.SoulFireBall, Skill.Thunder, Skill.GreatFireBall, Skill.FireBall)

  /** 自动喝普通药（红药档、蓝药）两次之间至少隔多久 */
  val PotionGapMs = 1500

  /** 自动喝救急药两次之间至少隔多久（和普通药分开计，刚喝完红药血又掉到救急线也能马上喝） */
  val RescueGapMs = 1000

  /**
   * 挑一瓶药（#1482）：只在这一档的药里（普通药慢慢回 / 救急药一口回）挑能回 amount 的、回得最多的。
   * 不跨档：红药档不喝太阳水、疗伤药这类救急药（#1379：原来按回复量打五折混着挑，带着疗伤药会先喝掉它）。
   */
  def pickPotion[A](carried: Iterable[(A, ItemKind.Potion)], tier: PotionTier, amount: ItemKind.Potion => Int): Option[A] =
    carried.filter((_, k) => tier.holds(k) && amount(k) > 0).maxByOption((_, k) => amount(k)).map(_._1)

/**
 * 自动喝药的档（用户 11-30 #1482：「自动喝药加血分为两档，第一档是喝红药，第二档是喝瞬间恢复的药用来救急」）。
 * 蓝没分档：普通蓝药优先，身上没有才用救急药（照原来的逻辑）。
 */
enum PotionTier:
  /** 普通药：金创药、魔法药，分几跳慢慢回 */
  case Regular
  /** 救急药：太阳水、强效太阳水、万年雪霜、疗伤药，一口回 */
  case Rescue

  def holds(k: ItemKind.Potion): Boolean = this match
    case Regular => !k.instant
    case Rescue  => k.instant
