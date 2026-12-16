package mir.tuning

/**
 * 技能参数表 skills.tsv（#1574）：键值表（读法见 KeyValueSchema），技能公式里的系数、每级数值、冷却、范围、概率、时长。
 * 公式的形状在 mir.rules.SpellRules / SwordRules / SkillCost 里（每个键用在哪写在表的「说明」列），这里只认键、类型和允许范围。
 * 规则代码用 `Tuning.current.skills(SkillParams.键)` 现查，换表后马上生效。
 */
object SkillParams extends KeyValueSchema("skills.tsv"):
  // ---------- 魔法通用 ----------
  val castRange          = int("castRange", 1, 30)
  val spellIntervalMs    = int("spellIntervalMs", 100, 10_000)
  val spellIntervalMinMs = int("spellIntervalMinMs", 100, 10_000)
  ascending(spellIntervalMinMs, spellIntervalMs)
  val skillCutStepPct    = int("skillCutStepPct", 0, 100)
  val skillCutMaxPct     = int("skillCutMaxPct", 0, 90)
  val power13FixedDiv    = int("power13FixedDiv", 1, 100)
  val blastRadius        = int("blastRadius", 0, 10)
  val thunderStormRadius = int("thunderStormRadius", 0, 10)
  val hellFireLength     = int("hellFireLength", 1, 20)
  val lightningLength    = int("lightningLength", 1, 20)
  // 伤害落地的时刻（#1582）
  val flyMsPerCell       = int("flyMsPerCell", 0, 1_000)
  val strikeDelayMs      = int("strikeDelayMs", 0, 10_000)
  val burstDelayMs       = int("burstDelayMs", 0, 10_000)
  val groupRadius        = int("groupRadius", 0, 10)
  val defenceRadius      = int("defenceRadius", 0, 10)

  // ---------- 持续时间 ----------
  val fireWallBase      = int("fireWallBase", 0, 1_000)
  val fireWallTickMs    = int("fireWallTickMs", 100, 60_000)
  val fireWallMcDiv     = int("fireWallMcDiv", 1, 100)
  val defenceUpBase     = int("defenceUpBase", 0, 1_000)
  val defenceUpScLoMul  = int("defenceUpScLoMul", 0, 100)
  val defenceUpLevelDiv = int("defenceUpLevelDiv", 1, 100)
  val invisibleBase     = int("invisibleBase", 0, 1_000)
  val invisibleScMul    = int("invisibleScMul", 0, 100)
  val holyCurtainBase   = int("holyCurtainBase", 0, 1_000)
  val holyCurtainScMul  = int("holyCurtainScMul", 0, 100)
  val showHpSecsBase    = int("showHpSecsBase", 0, 1_000)
  val showHpSecsScMul   = int("showHpSecsScMul", 0, 100)

  // ---------- 治愈 ----------
  val healScMul          = int("healScMul", 0, 100)
  val healDelayMs        = int("healDelayMs", 0, 10_000)
  val healPoolCap        = int("healPoolCap", 1, 1_000_000)
  val healPerTick        = int("healPerTick", 1, 10_000)
  val healTickBaseMs     = int("healTickBaseMs", 50, 10_000)
  val healTickPerLevelMs = int("healTickPerLevelMs", 0, 1_000)
  val healTickMaxCutMs   = int("healTickMaxCutMs", 0, 10_000)

  // ---------- 施毒 ----------
  val poisonTickMs        = int("poisonTickMs", 100, 60_000)
  val poisonSecsScMul     = int("poisonSecsScMul", 0, 100)
  val poisonRollDiv       = int("poisonRollDiv", 1, 100)
  val greenPoisonSecsBase = int("greenPoisonSecsBase", 0, 1_000)
  val redPoisonSecsBase   = int("redPoisonSecsBase", 0, 1_000)
  val redPoisonBasePct    = int("redPoisonBasePct", 0, 1_000)
  val redPoisonPerLevelPct = int("redPoisonPerLevelPct", 0, 1_000)

  // ---------- 成功率 ----------
  val holyCurtainRoll      = int("holyCurtainRoll", 1, 1_000)
  val spaceMoveRoll        = int("spaceMoveRoll", 1, 1_000)
  val spaceMoveBase        = int("spaceMoveBase", 0, 1_000)
  val spaceMovePerLevel    = int("spaceMovePerLevel", 0, 1_000)
  val showHpRoll           = int("showHpRoll", 1, 1_000)
  val showHpOddsBase       = int("showHpOddsBase", 0, 1_000)
  val turnUndeadLevelRoll  = int("turnUndeadLevelRoll", 1, 1_000)
  val turnUndeadLevelLimit = int("turnUndeadLevelLimit", 1, 1_000)
  val turnUndeadBasePct       = int("turnUndeadBasePct", 0, 100)
  val turnUndeadPerLevelPct   = int("turnUndeadPerLevelPct", 0, 100)
  val repelRoll            = int("repelRoll", 1, 1_000)
  val repelBase            = int("repelBase", 0, 1_000)
  val repelPerLevel        = int("repelPerLevel", 0, 1_000)
  val repelExtraRoll       = int("repelExtraRoll", 1, 100)

  // ---------- 野蛮冲撞 ----------
  val rushCooldownMs    = int("rushCooldownMs", 0, 600_000)
  val rushMinSteps      = int("rushMinSteps", 1, 20)
  val rushRoll          = int("rushRoll", 1, 1_000)
  val rushBase          = int("rushBase", 0, 1_000)
  val rushPerLevel      = int("rushPerLevel", 0, 1_000)
  val rushImpactUnit    = int("rushImpactUnit", 1, 10_000)
  val rushCrashRollUnit = int("rushCrashRollUnit", 1, 10_000)
  val rushCrashPerStep  = int("rushCrashPerStep", 0, 10_000)
  val rushPushTwoLevel  = int("rushPushTwoLevel", 0, 4)

  // ---------- 诱惑之光 ----------
  val tameHitRollBase      = int("tameHitRollBase", 4, 100)
  val tameSeizeOdds     = int("tameSeizeOdds", 1, 1_000)
  val tameSeizeBase     = int("tameSeizeBase", 0, 3_600)
  val tameSeizePerLevel = int("tameSeizePerLevel", 0, 3_600)
  val tameCrazyOdds     = int("tameCrazyOdds", 1, 1_000)
  val tameCrazyBase     = int("tameCrazyBase", 0, 3_600)
  val tameCrazyRoll     = int("tameCrazyRoll", 1, 3_600)
  val tameHpUnit        = int("tameHpUnit", 1, 1_000_000)
  val tameRollMin       = int("tameRollMin", 1, 1_000_000)
  val tameRollMul       = int("tameRollMul", 1, 1_000)
  val tameKillOdds      = int("tameKillOdds", 1, 1_000_000)

  // ---------- 召唤宝宝 ----------
  val shinsuCalmMs           = int("shinsuCalmMs", 0, 3_600_000)
  val skeletonWalkBaseMs     = int("skeletonWalkBaseMs", 100, 10_000)
  val skeletonWalkPerLevelMs = int("skeletonWalkPerLevelMs", 0, 1_000)
  val skeletonHitBaseMs      = int("skeletonHitBaseMs", 100, 10_000)
  val skeletonHitPerLevelMs  = int("skeletonHitPerLevelMs", 0, 1_000)
  val petWalkCapBaseMs       = int("petWalkCapBaseMs", 100, 10_000)
  val petWalkCapPerLevelMs   = int("petWalkCapPerLevelMs", 0, 1_000)
  val petHitCapBaseMs        = int("petHitCapBaseMs", 100, 10_000)
  val petHitCapPerLevelMs    = int("petHitCapPerLevelMs", 0, 1_000)
  val shinsuWalkBaseMs       = int("shinsuWalkBaseMs", 100, 10_000)
  val shinsuWalkPerLevelMs   = int("shinsuWalkPerLevelMs", 0, 1_000)
  val shinsuHitBaseMs        = int("shinsuHitBaseMs", 100, 10_000)
  val shinsuHitPerLevelMs    = int("shinsuHitPerLevelMs", 0, 1_000)

  // ---------- 剑术 ----------
  val oneSwordHitPerLevel = int("oneSwordHitPerLevel", 0, 100)
  val spiritSwordHitNum   = int("spiritSwordHitNum", 0, 100)
  val spiritSwordHitDen   = int("spiritSwordHitDen", 1, 100)
  val powerHitEveryBase   = int("powerHitEveryBase", 4, 100)
  val powerHitBonus       = int("powerHitBonus", 0, 1_000)
  val longHitLevelOffset  = int("longHitLevelOffset", 0, 100)
  val wideHitMp           = int("wideHitMp", 0, 1_000)
  val smartWideHitMin     = int("smartWideHitMin", 1, 8)
  val wideHitTurns        = intSeq("wideHitTurns", 1, 7, 1)
  val fireBasePct         = int("fireBasePct", 0, 1_000)
  val firePerLevelPct     = int("firePerLevelPct", 0, 1_000)
  val fireCooldownMs      = int("fireCooldownMs", 0, 600_000)
  // 逐日剑法（#1764）
  val sunSwordReach       = int("sunSwordReach", 1, 10)
  val sunSwordBasePct     = int("sunSwordBasePct", 0, 1_000)
  val sunSwordPerLevelPct = int("sunSwordPerLevelPct", 0, 1_000)
  val sunSwordFalloffDiv  = int("sunSwordFalloffDiv", 1, 100)
  val sunSwordCooldownMs  = int("sunSwordCooldownMs", 0, 600_000)
  // 狮子吼（#1764）
  val lionRoarRadius      = perLevel("lionRoarRadius", 0, 10)
  val lionRoarMs          = perLevel("lionRoarMs", 0, 60_000)
  val lionRoarLevelGap    = int("lionRoarLevelGap", 0, 100)
  val lionRoarPlayers     = flag("lionRoarPlayers")
  val lionRoarPets        = flag("lionRoarPets")
  // 寒冰掌、灭天火、流星火雨（#1765）
  val frostPalmDelayMs     = int("frostPalmDelayMs", 0, 10_000)
  val frostPalmPushRoll    = int("frostPalmPushRoll", 1, 1_000)
  val frostPalmPushBase    = int("frostPalmPushBase", 0, 1_000)
  val frostPalmPushPerLevel = int("frostPalmPushPerLevel", 0, 1_000)
  // 寒冰掌减速（#1773）
  val frostPalmSlowPct     = perLevel("frostPalmSlowPct", 0, 100)
  val frostPalmSlowMs      = int("frostPalmSlowMs", 0, 60_000)
  val frostPalmSlowStepPct = int("frostPalmSlowStepPct", 100, 1_000)
  val heavenFireDelayMs    = int("heavenFireDelayMs", 0, 10_000)
  val heavenFireDrainPct   = int("heavenFireDrainPct", 0, 1_000)
  val meteorRadius         = int("meteorRadius", 0, 10)
  val meteorHitsMs         = intSeq("meteorHitsMs", 0, 10_000, 1)
  // 无极真气、噬血术（#1766；气功波和抗拒火环共用 repel*）
  val ultEnhancerPct       = perLevel("ultEnhancerPct", 0, 1_000)
  val ultEnhancerMs        = perLevel("ultEnhancerMs", 0, 600_000)
  val bloodBiteScMul       = int("bloodBiteScMul", 0, 100)
  val bloodBiteDelayMs     = int("bloodBiteDelayMs", 0, 10_000)
  val bloodBiteSuckMs      = int("bloodBiteSuckMs", 0, 10_000)
  val bloodBiteHealMs      = int("bloodBiteHealMs", 0, 10_000)
  val bloodBiteHealPct     = int("bloodBiteHealPct", 0, 1_000)
  val trainRoll           = int("trainRoll", 1, 1_000)
  /** 本服改过（#1584 从 rates.tsv 搬来）：技能每级要的熟练度除以这个数（向上取整、至少 1） */
  val skillTrain          = int("skillTrain", 1, 10_000)
  /** 原版：戴技巧项链时每次涨的熟练度乘这个数（#2090） */
  val fastTrainMul        = int("fastTrainMul", 1, 100)

  /** 「底数 − 等级 × 每级」的走路、出手间隔：宝宝最高到技能最高等级（召唤、诱惑的宝宝等级就是技能等级） */
  private val paces = List(
    skeletonWalkBaseMs -> skeletonWalkPerLevelMs, skeletonHitBaseMs -> skeletonHitPerLevelMs,
    shinsuWalkBaseMs -> shinsuWalkPerLevelMs, shinsuHitBaseMs -> shinsuHitPerLevelMs,
    petWalkCapBaseMs -> petWalkCapPerLevelMs, petHitCapBaseMs -> petHitCapPerLevelMs
  )

  /**
   * 几个键合起来才有意义的约束（#1581）：宝宝最高等级时的间隔要大于 0（不然宝宝每一步都能走、能打）；
   * 治愈术回复节拍 = 底数 − min(最多减, 等级 × 每级)，底数要大于最多减（节拍要大于 0）。
   */
  private val top = mir.model.Skill.MaxLevel
  paces.foreach { (base, per) =>
    constraint(v => v(base) - top * v(per) > 0)(v =>
      s"${base.name} − $top 级 × ${per.name} = ${v(base) - top * v(per)} 毫秒，宝宝 $top 级时间隔要大于 0"
    )
  }
  constraint(v => v(healTickBaseMs) > v(healTickMaxCutMs))(v =>
    s"healTickBaseMs（${v(healTickBaseMs)}）要大于 healTickMaxCutMs（${v(healTickMaxCutMs)}），不然回复节拍会到 0"
  )
