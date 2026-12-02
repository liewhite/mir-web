package mir.tuning

import mir.model.AttackMode

/**
 * PK 表 pk.tsv（#1577，#1572 第 5 批）：键值表（读法见 KeyValueSchema），PK 值、灰名、进图保护、安全区半径、新角色的攻击模式。
 * 规则代码（mir.rules.Pk、SafeZone，mir.world.Justice、Character）现查 `Tuning.current.pk(PkParams.键)`，换表后马上生效
 * （已经灰名的人照原来的时刻恢复，已有角色的攻击模式不变）。
 */
object PkParams extends KeyValueSchema("pk.tsv"):
  val File: String = file

  val killPoints        = int("killPoints", 0, 100_000)
  val pointsPerLevel    = int("pointsPerLevel", 1, 100_000)
  val redLevel          = int("redLevel", 1, 1_000)
  val decayMs           = long("decayMs", 1_000, 86_400_000L)
  val flagMs            = long("flagMs", 0, 3_600_000L)
  val arrivalGraceMs    = long("arrivalGraceMs", 0, 60_000)
  val safeRadius        = int("safeRadius", 0, 100)
  val defaultAttackMode = choice("defaultAttackMode", AttackMode.values.toSeq, _.short)

  def decode(s: Sheet): Either[List[String], Values] = decodeWith(s)(identity)
