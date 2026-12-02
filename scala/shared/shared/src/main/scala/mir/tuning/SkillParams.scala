package mir.tuning

/**
 * 技能参数表 skills.tsv（#1574）：键值表（读法见 KeyValueSchema），技能公式里的系数、每级数值、冷却、范围、概率、时长。
 * 公式的形状在 mir.rules.SpellRules / SwordRules / Skill 里（每个键用在哪写在表的「说明」列），这里只认键、类型和允许范围。
 * 规则代码用 `Tuning.current.skills(SkillParams.键)` 现查，换表后马上生效。
 */
object SkillParams extends KeyValueSchema("skills.tsv"):
  val File: String = file

  // ---------- 魔法通用 ----------
  val castRange          = int("castRange", 1, 30)
  val spellIntervalMs    = int("spellIntervalMs", 100, 10_000)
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
  val shieldBase        = int("shieldBase", 0, 1_000)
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
  val redPoisonPctBase    = int("redPoisonPctBase", 0, 1_000)
  val redPoisonPctPerLevel = int("redPoisonPctPerLevel", 0, 1_000)

  // ---------- 成功率 ----------
  val holyCurtainRoll      = int("holyCurtainRoll", 1, 1_000)
  val spaceMoveRoll        = int("spaceMoveRoll", 1, 1_000)
  val spaceMoveBase        = int("spaceMoveBase", 0, 1_000)
  val spaceMovePerLevel    = int("spaceMovePerLevel", 0, 1_000)
  val showHpRoll           = int("showHpRoll", 1, 1_000)
  val showHpOddsBase       = int("showHpOddsBase", 0, 1_000)
  val turnUndeadLevelRoll  = int("turnUndeadLevelRoll", 1, 1_000)
  val turnUndeadLevelLimit = int("turnUndeadLevelLimit", 1, 1_000)
  val turnUndeadBase       = int("turnUndeadBase", 0, 100)
  val turnUndeadPerLevel   = int("turnUndeadPerLevel", 0, 100)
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
  val tameLevelCap      = int("tameLevelCap", 4, 100)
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
  val firePctBase         = int("firePctBase", 0, 1_000)
  val firePctPerLevel     = int("firePctPerLevel", 0, 1_000)
  val fireCooldownMs      = int("fireCooldownMs", 0, 600_000)
  val trainRoll           = int("trainRoll", 1, 1_000)

  def decode(s: Sheet): Either[List[String], Values] =
    decodeWith(s)(identity).flatMap(v => check(v) match
      case Nil  => Right(v)
      case errs => Left(errs))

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
  private def check(v: Values): List[String] =
    val top = mir.rules.Skill.MaxLevel
    val pace = paces.flatMap { (base, per) =>
      val at = v(base) - top * v(per)
      Option.when(at <= 0)(s"$file：${base.name} − $top 级 × ${per.name} = $at 毫秒，宝宝 $top 级时间隔要大于 0")
    }
    val heal = Option.when(v(healTickBaseMs) <= v(healTickMaxCutMs))(
      s"$file：healTickBaseMs（${v(healTickBaseMs)}）要大于 healTickMaxCutMs（${v(healTickMaxCutMs)}），不然回复节拍会到 0"
    )
    pace ++ heal
