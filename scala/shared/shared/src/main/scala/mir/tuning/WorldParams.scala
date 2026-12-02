package mir.tuning

/**
 * 世界表 world.tsv（#1577，#1572 第 5 批）：键值表（读法见 KeyValueSchema），视野、尸体和地上东西留多久、怪物归属和记仇多久、
 * 刷怪找落脚点、宝宝刷回找空格、回城复活回多少血蓝、怪掉金币的浮动。
 * 规则代码（mir.world 的 World、Spawner、Placement、Vitals、Roster、Entities、PlayerOps，mir.rules.LootClaim）现查
 * `Tuning.current.world(WorldParams.键)`，换表后马上生效（已经在地上的东西、已经倒下的尸体照原来的时刻消失）。
 */
object WorldParams extends KeyValueSchema("world.tsv"):
  val File: String = file

  val viewRange        = int("viewRange", 1, 30)
  val corpseMs         = long("corpseMs", 0, 3_600_000L)
  val itemKeepMs       = long("itemKeepMs", 1_000, 86_400_000L)
  val dropSearchRadius = int("dropSearchRadius", 0, 20)
  val claimHoldMs      = long("claimHoldMs", 0, 600_000)
  val engagedHoldMs    = long("engagedHoldMs", 0, 600_000)
  val engageMeleeReach = int("engageMeleeReach", 1, 20)
  val grudgeMs         = long("grudgeMs", 0, 3_600_000L)
  val spawnBatch       = int("spawnBatch", 1, 10_000)
  val spawnTries       = int("spawnTries", 1, 10_000)
  val spawnMinRadius   = int("spawnMinRadius", 0, 100)
  val spawnThinkJitterMs = int("spawnThinkJitterMs", 1, 60_000)
  val randomSpotTries  = int("randomSpotTries", 1, 100_000)
  val freeCellRadius   = int("freeCellRadius", 0, 100)
  val petSearchRadius  = int("petSearchRadius", 0, 100)
  val reviveHpDiv      = int("reviveHpDiv", 1, 100)
  val reviveMpDiv      = int("reviveMpDiv", 1, 100)
  val goldDropBaseDiv  = int("goldDropBaseDiv", 1, 100)

  def decode(s: Sheet): Either[List[String], Values] = decodeWith(s)(identity)
