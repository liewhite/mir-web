package mir.tuning

/**
 * 人机打法参数表 bot-tactics.tsv（#1575，#1572 第 3 批）：键值表（读法见 KeyValueSchema），人机的反应快慢、找人和换目标的范围、
 * 喝药门槛、走位的距离、学会的技能等级。打法本身（先做什么后做什么）在 mir.world.BotAi，各档的等级、药量、掉率在 bots.tsv。
 * 规则代码经 mir.rules.BotTactics / BotSquads 现查 `Tuning.current.botTactics(BotParams.键)`，换表后在场的人机下一次想事情就按新数
 * （技能等级只管换表后新刷出的人机）。
 */
object BotParams extends KeyValueSchema("bot-tactics.tsv"):
  val File: String = file

  val thinkMs          = int("thinkMs", 50, 10_000)
  val thinkJitterMs    = int("thinkJitterMs", 1, 10_000)
  val aggroRange       = int("aggroRange", 0, 50)
  val helpRange        = int("helpRange", 0, 50)
  val switchCooldownMs = long("switchCooldownMs", 0, 600_000)
  val switchNear       = int("switchNear", 0, 50)
  val switchLowHpPct   = int("switchLowHpPct", 0, 100)
  val potionHpPct      = int("potionHpPct", 0, 100)
  val urgentHpPct      = int("urgentHpPct", 0, 100)
  val manaPct          = int("manaPct", 0, 100)
  val potionGapMs      = long("potionGapMs", 0, 60_000)
  val regroup          = int("regroup", 1, 50)
  val homeLeash        = int("homeLeash", 0, 50)
  val wanderPct        = int("wanderPct", 0, 100)
  val skillLevel       = int("skillLevel", 0, 3)
  val wideHitFoes      = int("wideHitFoes", 1, 8)
  val rushMinDist      = int("rushMinDist", 2, 20)
  val rushMaxDist      = int("rushMaxDist", 2, 20)
  val runBeyond        = int("runBeyond", 1, 50)
  val marchKeepUp      = int("marchKeepUp", 1, 50)
  val waypointReach    = int("waypointReach", 0, 50)
  val stuckWaitMs      = int("stuckWaitMs", 0, 10_000)
  val pathNodes        = int("pathNodes", 100, 100_000)
  val spawnSpread      = int("spawnSpread", 0, 30)

  def decode(s: Sheet): Either[List[String], Values] =
    decodeWith(s)(identity).flatMap { v =>
      Either.cond(v(rushMinDist) <= v(rushMaxDist), v, List(s"$file：rushMinDist（${v(rushMinDist)}）不能大于 rushMaxDist（${v(rushMaxDist)}）"))
    }
