package mir.tuning

/**
 * 怪物行为表 monster-ai.tsv（#1577，#1572 第 5 批）：键值表（读法见 KeyValueSchema），怪物思考节奏、找目标的范围、闲逛、藏身钻出、
 * 各种出招（吐毒、射箭、闪电、范围魔法、毒气、自爆、放小怪）的距离和毒、麻痹的机会与时长，僵尸复活、祖玛教主召小怪、沃玛教主狂暴。
 * 每种怪出哪种招、怎么藏身在怪物表 monsters.tsv；这里是各种招共用的数。
 * 规则代码（mir.world.MonsterAi、ExtraState）现查 `Tuning.current.monsterAi(MonsterAiParams.键)`，换表后下一回合思考起生效
 * （已经定好的复活时刻、已经召出的小怪不回改）。「几分之一」的键写分母：4 = 1/4 的机会。
 */
object MonsterAiParams extends KeyValueSchema("monster-ai.tsv"):
  // ---------- 思考与找目标 ----------
  val thinkBaseMs        = long("thinkBaseMs", 10, 10_000)
  val thinkJitterMs      = int("thinkJitterMs", 1, 10_000)
  val thinkSeizedMs      = long("thinkSeizedMs", 10, 10_000)
  val keepTargetRange    = int("keepTargetRange", 1, 100)
  val monsterSearch      = int("monsterSearch", 1, 100)
  val guardSearch        = int("guardSearch", 1, 100)
  val petSearch          = int("petSearch", 1, 100)
  val petLeash           = int("petLeash", 1, 100)
  val petFollowGap       = int("petFollowGap", 0, 100)
  val struckSwitchOdds   = int("struckSwitchOdds", 1, 1_000)
  val wanderPct      = int("wanderPct", 0, 100)
  val wanderPauseJitterMs = int("wanderPauseJitterMs", 1, 60_000)
  val pathMaxSteps       = int("pathMaxSteps", 1, 10_000)
  val stepFailPauseMs    = long("stepFailPauseMs", 0, 10_000)

  // ---------- 动作时长（#1582） ----------
  val actionFallbackMs   = int("actionFallbackMs", 1, 10_000)
  val struckMinMs        = int("struckMinMs", 0, 10_000)
  val walkMinMs          = int("walkMinMs", 0, 10_000)
  val digMinMs           = int("digMinMs", 0, 10_000)

  // ---------- 藏身 ----------
  val statueWakeRange    = int("statueWakeRange", 1, 100)
  val statueWakeAllRange = int("statueWakeAllRange", 0, 100)
  val buriedOutRange     = int("buriedOutRange", 1, 100)
  val centipedeOutRange  = int("centipedeOutRange", 1, 100)
  val centipedeRestMs    = long("centipedeRestMs", 0, 600_000)
  val centipedeUpMinMs   = long("centipedeUpMinMs", 0, 600_000)
  val centipedeHideRange = int("centipedeHideRange", 1, 100)
  val centipedeHideAfterMs = long("centipedeHideAfterMs", 0, 600_000)

  // ---------- 出招 ----------
  val explodeAfterMs       = long("explodeAfterMs", 0, 3_600_000L)
  val explodeRange         = int("explodeRange", 0, 10)
  val spitReach            = int("spitReach", 1, 20)
  val spitPoisonOdds       = int("spitPoisonOdds", 1, 1_000)
  val spitPoisonMs         = int("spitPoisonMs", 0, 600_000)
  val spitPoisonPower      = int("spitPoisonPower", 0, 1_000)
  val missileDelayBaseMs   = int("missileDelayBaseMs", 0, 10_000)
  val missileDelayPerCellMs = int("missileDelayPerCellMs", 0, 1_000)
  val missilePoisonOdds    = int("missilePoisonOdds", 1, 1_000)
  val missilePoisonMs      = int("missilePoisonMs", 0, 600_000)
  val missilePoisonPower   = int("missilePoisonPower", 0, 1_000)
  val boltFleeRange   = int("boltFleeRange", 0, 20)
  val boltFleeOdds    = int("boltFleeOdds", 1, 1_000)
  val boltReach       = int("boltReach", 1, 20)
  val boltLength      = int("boltLength", 1, 20)
  val areaDelayMs          = int("areaDelayMs", 0, 10_000)
  val areaPoisonDelayMs    = int("areaPoisonDelayMs", 0, 10_000)
  val areaPoisonOdds       = int("areaPoisonOdds", 1, 1_000)
  val areaParalyzeOdds     = int("areaParalyzeOdds", 1, 1_000)
  val areaPoisonMs         = int("areaPoisonMs", 0, 600_000)
  val areaPoisonPower      = int("areaPoisonPower", 0, 1_000)
  val areaParalyzeMs       = int("areaParalyzeMs", 0, 600_000)
  /** 带红毒的范围魔法（火龙神，#1759）：1/这个数 上红毒、持续、挨打加深 % */
  val areaRedPoisonOdds    = int("areaRedPoisonOdds", 1, 1_000)
  val areaRedPoisonMs      = int("areaRedPoisonMs", 0, 600_000)
  val areaRedPoisonPower   = int("areaRedPoisonPower", 0, 1_000)
  /** 远程魔法（火龙守护兽，#1759）：出手后多少毫秒伤害落下 */
  val magicShotDelayMs     = int("magicShotDelayMs", 0, 10_000)
  val gasParalyzeOdds      = int("gasParalyzeOdds", 1, 1_000)
  val gasParalyzeMs        = int("gasParalyzeMs", 0, 600_000)
  val minionSearch          = int("minionSearch", 1, 100)
  val minionMax      = int("minionMax", 0, 1_000)
  val minionDelayMs         = long("minionDelayMs", 0, 10_000)

  // ---------- 僵尸复活 ----------
  val reviveOdds       = int("reviveOdds", 1, 1_000)
  val reviveMaxTimes   = int("reviveMaxTimes", 1, 100)
  val reviveDelayMinS  = int("reviveDelayMinS", 0, 3_600)
  val reviveDelayRandS = int("reviveDelayRandS", 1, 3_600)
  val reviveCorpseExtraMs = long("reviveCorpseExtraMs", 0, 60_000)
  val reviveRetryMs    = long("reviveRetryMs", 1, 60_000)
  val reviveExpFactor  = decimal("reviveExpFactor", 0, 1)
  val reviveHpDiv      = int("reviveHpDiv", 1, 100)

  // ---------- 祖玛教主召小怪 ----------
  val zumaCheckMs     = long("zumaCheckMs", 1, 600_000)
  val zumaHpSteps     = int("zumaHpSteps", 1, 100)
  val zumaBatchMin    = int("zumaBatchMin", 0, 100)
  val zumaBatchRand   = int("zumaBatchRand", 1, 100)
  val zumaMaxMinions  = int("zumaMaxMinions", 0, 1_000)
  val zumaSpawnRadius = int("zumaSpawnRadius", 0, 20)
  val zumaMinions     = names("zumaMinions", 1)

  // ---------- 沃玛教主瞬移、狂暴 ----------
  val cowCheckMs       = long("cowCheckMs", 1, 600_000)
  val cowBlockedMin    = int("cowBlockedMin", 1, 8)
  val cowJumpRadius    = int("cowJumpRadius", 0, 20)
  val cowRageSteps     = int("cowRageSteps", 1, 100)
  val cowRageFromLevel = int("cowRageFromLevel", 0, 100)
  val rageReadyMs      = long("rageReadyMs", 0, 600_000)
  val rageReadyHitMs   = int("rageReadyHitMs", 1, 600_000)
  val rageCrazyMs      = long("rageCrazyMs", 0, 600_000)
  val rageCrazyHitMs   = int("rageCrazyHitMs", 1, 600_000)
  val rageCrazyWalkMs  = int("rageCrazyWalkMs", 1, 600_000)


  override def verify(t: Tables, catalog: mir.data.Catalog): List[String] = check(t.monsterAi, t.monsters)

  /** 召的小怪要在怪物表里有 */
  def check(v: Values, monsters: MonsterTable): List[String] =
    v(zumaMinions).filterNot(n => monsters.rows.contains(mir.core.MonsterName(n))).toList
      .map(n => s"$file：zumaMinions 里的「$n」怪物表 ${MonsterTable.File} 里没有")

  /** 祖玛教主召的小怪（按表里的先后） */
  def zumaMinionNames(v: Values): Vector[mir.core.MonsterName] = v(zumaMinions).map(mir.core.MonsterName(_))
