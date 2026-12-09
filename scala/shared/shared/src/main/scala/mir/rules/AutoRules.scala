package mir.rules

import mir.data.{ItemDef, ItemKind}
import mir.tuning.{AutoParams, Tuning}
import mir.model.{ItemBonus, PickupKind, Skill, SpecialFloor}

/**
 * 自动功能（设置里的开关，#1483 起由客户端 mir.auto.Pilot 执行）的门槛和间隔。设置窗的说明文字也从这里取，改了说明跟着变。
 * 数都在 auto.tsv（#1575），每次现查，页面收到新表就按新数。
 */
object AutoRules:
  /** 自动功能表里一个键现在的值 */
  private def k(key: AutoParams.Key[Int]): Int = Tuning.current.auto(key)

  /** 自动技能放不出来（没符、没蓝）时隔多久再试；不刷提示 */
  def CastRetryMs: Int = k(AutoParams.castRetryMs)

  /** 自动治愈术：血（加上还没回完的治疗量）低于上限的这个百分比就治（#1307） */
  def HealBelowPercent: Int = k(AutoParams.healBelowPct)

  /** 自动治愈术两次之间至少隔多久：等上一发落到身上（SpellRules.HealingDelayMs）算进待回治疗量，免得重复治 */
  def HealRetryMs: Int = SpellRules.HealingDelayMs + k(AutoParams.healRetryExtraMs)

  /** 自动隐身：出手（打怪、放技能）现身后等这么久才补，不在打架时来回隐身耗符（#1307） */
  def ReHideAfterMs: Int = k(AutoParams.reHideAfterMs)

  /** 自动打怪找怪的范围（格，#1307） */
  def HuntRadius: Int = k(AutoParams.huntRadius)

  /** 智能挂机用魔法打的（法师、道士）找怪的范围（格，#1854）：施法范围外的走近再放 */
  def CastHuntRadius: Int = k(AutoParams.castHuntRadius)

  /** 自动打怪走过去打时，比直着走最多多绕几步（#1854）：再远的不追 */
  def HuntDetourSteps: Int = k(AutoParams.huntDetourSteps)

  /**
   * 自动随机（#1350）：落地、上次出手、亲手走动之后都静下来这么久，附近还是没怪可打才飞（给掉落、宝宝跟上、玩家看一眼留时间，
   * 也免得一秒飞几次）。
   */
  def RandomQuietMs: Int = k(AutoParams.randomQuietMs)

  /** 血少自动随机（#1482）飞走后隔多久才再飞：落地后先喝药，还在挨打、血没回上来再飞 */
  def FleeGapMs: Int = k(AutoParams.fleeGapMs)

  /** 自动随机飞不了（没有随机传送卷、这张图不让随机）时，提示一次后隔多久再试 */
  def RandomRetryMs: Int = k(AutoParams.randomRetryMs)

  /**
   * 持续施法（#1308）管的技能：对着选中的敌人放、放一次打一次的攻击技能。
   * 不含施毒术（自动施毒另管）、火墙（留在地上持续烧）、抗拒火环、困魔咒、诱惑之光这类不是用来打血的，
   * 也不含地狱火、地狱雷光（只打身前几格或身边，目标在远处时白耗蓝）。
   */
  val Sustained: Set[Skill] = Set(
    Skill.FireBall, Skill.GreatFireBall, Skill.Lightning, Skill.Thunder, Skill.FireBang, Skill.IceStorm, Skill.TurnUndead,
    Skill.SoulFireBall, Skill.FrostPalm, Skill.HeavenFire, Skill.MeteorRain, // 法师新技能 #1765
    Skill.BloodBite // 道士新技能 #1766（气功波、无极真气不打血，不进）
  )

  /** 持续施法放不出来（没蓝、没符）停下后，自动打怪、还手隔多久再试这个技能（期间用普通攻击） */
  def BarrageRetryMs: Int = k(AutoParams.barrageRetryMs)

  /** 自动施毒两次尝试之间至少隔多久（绿毒下完接着下红毒，不用等 CastRetryMs） */
  def PoisonRetryMs: Int = k(AutoParams.poisonRetryMs)

  /**
   * 设置窗挂机页底部写的这个职业的智能挂机用哪些招（#1834，#1839 从「自动打怪」说明挪出来；#1851 起不分先后、按分挑）：
   * bot-tactics.tsv「挂机」列这个职业的攻击招池，照表写、带条件；只有法师、道士有，战士没有。
   */
  def autopilotOrder(job: mir.model.Job): Option[String] =
    mir.tuning.BotParams.spells(job).map(k => BotTactics.of(mir.tuning.BotParams.Autopilot)(k).map(_.label).mkString("、"))

  /** 战士自动打怪配持续施法时，还没亲手放过攻击技能就按这个顺序用学会的第一个（法师道士 #1834 起按出招表） */
  val DefaultBarrage: List[Skill] = List(Skill.SoulFireBall, Skill.Thunder, Skill.GreatFireBall, Skill.FireBall)

  /** 自动喝普通药（红药档、蓝药）两次之间至少隔多久 */
  def PotionGapMs: Int = k(AutoParams.autoPotionGapMs)

  /** 自动喝救急药两次之间至少隔多久（和普通药分开计，刚喝完红药血又掉到救急线也能马上喝） */
  def RescueGapMs: Int = k(AutoParams.rescueGapMs)

  /** 亲手走动后多久不自动走动（#1582 从 Pilot 搬进表） */
  def ManualQuietMs: Int = k(AutoParams.manualQuietMs)

  /** 发出指令后等服务端回音最多多久（期间同一件事不再发） */
  def EchoMs: Int = k(AutoParams.echoMs)

  /** 自动随机后多久内到达的算自己飞来的 */
  def FlightEchoMs: Int = k(AutoParams.flightEchoMs)

  /** 闲着时隔多久挑一次下一件事 */
  def LookEveryMs: Int = k(AutoParams.lookEveryMs)

  /** 自动技能的回音：服务端施法动作的开始时刻最多比发出时刻早多久还算这一发的 */
  def CastEchoLagMs: Int = k(AutoParams.castEchoLagMs)

  /** 自动打怪一次最多试几只怪的路（由近到远） */
  def HuntTries: Int = k(AutoParams.huntTries)

  /** 自动打怪、捡东西找路最多算多少格 */
  def PathNodes: Int = k(AutoParams.autoPathNodes)

  /** 自动捡东西捡多远以内的（格） */
  def LootRadius: Int = k(AutoParams.lootRadius)

  /** 被打还手：打自己的敌人在这么多格以内才还手 */
  def FightBackRange: Int = k(AutoParams.fightBackRange)

  /**
   * 这件地上装备算不算小极品（#1628，用户 12-03 定「比正常属性高 2 点以上提示并自动拾取」）：极品总点数（RandomUpgrade.points，
   * #1656 起各属性 × 价格的合计，稀有属性 1 点算 2 点）过了玩家设置里拖动条那一挡（#1662，用户 12-04 定 1–10 点自己选），
   * 返回总点数。聊天栏提示和不管档位自动捡都按它。
   */
  def smallSpecial(floor: SpecialFloor, bonus: Option[ItemBonus]): Option[Int] =
    bonus.map(RandomUpgrade.points).filter(floor.admits)

  /**
   * 自动捡时这种物品归哪一类（#1715）：auto.tsv「specialPickups」名单里的归「特殊」（设置里单独一个勾选，不看原来的类别和
   * 装备档位滑条），其余按 ItemKind.pickupKind。每次现查表。
   */
  def pickupClass(d: ItemDef): PickupClass =
    if Tuning.current.auto(AutoParams.specialPickups).contains(d.name.value) then PickupClass.Special
    else PickupClass.Ordinary(ItemKind.pickupKind(d))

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
  /** 普通药：金创药、魔法药，攒进待回池慢慢回（Refill） */
  case Regular
  /** 救急药：太阳水、强效太阳水、万年雪霜、疗伤药，一口回 */
  case Rescue

  def holds(k: ItemKind.Potion): Boolean = this match
    case Regular => !k.instant
    case Rescue  => k.instant

/** 自动捡物的类别（#1715）：特殊名单里的东西，或按物品种类分的那几类（PickupKind） */
enum PickupClass:
  case Special
  case Ordinary(kind: PickupKind)
