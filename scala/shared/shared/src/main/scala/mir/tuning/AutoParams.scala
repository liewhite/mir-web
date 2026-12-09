package mir.tuning

/**
 * 自动功能参数表 auto.tsv（#1575，#1572 第 3 批）：设置里各个自动开关（mir.auto.Pilot，在玩家页面上跑）的门槛和间隔。
 * 设置窗的说明文字从 mir.rules.AutoRules 现取；页面收到新表就按新数（说明文字下次打开设置时跟上）。
 */
object AutoParams extends KeyValueSchema("auto.tsv"):
  val castRetryMs      = int("castRetryMs", 0, 600_000)
  val healBelowPct     = int("healBelowPct", 1, 100)
  val healRetryExtraMs = int("healRetryExtraMs", 0, 60_000)
  val reHideAfterMs    = int("reHideAfterMs", 0, 600_000)
  val huntRadius       = int("huntRadius", 1, 30)
  val castHuntRadius   = int("castHuntRadius", 1, 30) // #1854
  val huntDetourSteps  = int("huntDetourSteps", 0, 100) // #1854
  val randomQuietMs    = int("randomQuietMs", 0, 600_000)
  val fleeGapMs        = int("fleeGapMs", 0, 600_000)
  val randomRetryMs    = int("randomRetryMs", 1_000, 3_600_000)
  val barrageRetryMs   = int("barrageRetryMs", 0, 600_000)
  val poisonRetryMs    = int("poisonRetryMs", 0, 600_000)
  val autoPotionGapMs      = int("autoPotionGapMs", 0, 60_000)
  val rescueGapMs      = int("rescueGapMs", 0, 60_000)
  // #1582 从 Pilot 搬进来
  val manualQuietMs    = int("manualQuietMs", 0, 60_000)
  val echoMs           = int("echoMs", 100, 60_000)
  val flightEchoMs     = int("flightEchoMs", 0, 60_000)
  val lookEveryMs      = int("lookEveryMs", 10, 10_000)
  val castEchoLagMs    = int("castEchoLagMs", 0, 10_000)
  val huntTries        = int("huntTries", 1, 100)
  val autoPathNodes        = int("autoPathNodes", 10, 100_000)
  val lootRadius       = int("lootRadius", 0, 30)
  val fightBackRange   = int("fightBackRange", 1, 30)
  // #1715：自动捡的「特殊」一类（物品名单）
  val specialPickups   = names("specialPickups", 0)

  override def verify(t: Tables, catalog: mir.data.Catalog): List[String] = check(t.auto, t.items)

  /** 「特殊」名单里的物品在物品表里有 */
  def check(v: Values, items: ItemTable): List[String] =
    v(specialPickups).filter(n => items.item(mir.core.ItemName(n)).isEmpty).toList
      .map(n => s"$file：specialPickups 里的「$n」物品表 ${ItemTable.File} 里没有")

