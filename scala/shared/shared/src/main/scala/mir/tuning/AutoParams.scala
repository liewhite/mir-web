package mir.tuning

/**
 * 自动功能参数表 auto.tsv（#1575，#1572 第 3 批）：设置里各个自动开关（mir.auto.Pilot，在玩家页面上跑）的门槛和间隔。
 * 设置窗的说明文字从 mir.rules.AutoRules 现取；页面收到新表就按新数（说明文字下次打开设置时跟上）。
 */
object AutoParams extends KeyValueSchema("auto.tsv"):
  val File: String = file

  val castRetryMs      = int("castRetryMs", 0, 600_000)
  val healBelowPct     = int("healBelowPct", 1, 100)
  val healRetryExtraMs = int("healRetryExtraMs", 0, 60_000)
  val reHideAfterMs    = int("reHideAfterMs", 0, 600_000)
  val huntRadius       = int("huntRadius", 1, 30)
  val randomQuietMs    = int("randomQuietMs", 0, 600_000)
  val fleeGapMs        = int("fleeGapMs", 0, 600_000)
  val randomRetryMs    = int("randomRetryMs", 1_000, 3_600_000)
  val barrageRetryMs   = int("barrageRetryMs", 0, 600_000)
  val poisonRetryMs    = int("poisonRetryMs", 0, 600_000)
  val potionGapMs      = int("potionGapMs", 0, 60_000)
  val rescueGapMs      = int("rescueGapMs", 0, 60_000)
  // #1582 从 Pilot 搬进来
  val manualQuietMs    = int("manualQuietMs", 0, 60_000)
  val echoMs           = int("echoMs", 100, 60_000)
  val flightEchoMs     = int("flightEchoMs", 0, 60_000)
  val lookEveryMs      = int("lookEveryMs", 10, 10_000)
  val castEchoLagMs    = int("castEchoLagMs", 0, 10_000)
  val huntTries        = int("huntTries", 1, 100)
  val pathNodes        = int("pathNodes", 10, 100_000)
  val lootRadius       = int("lootRadius", 0, 30)
  val fightBackRange   = int("fightBackRange", 1, 30)

  def decode(s: Sheet): Either[List[String], Values] = decodeWith(s)(identity)
