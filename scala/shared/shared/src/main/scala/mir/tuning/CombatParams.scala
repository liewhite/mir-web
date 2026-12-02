package mir.tuning

/**
 * 战斗参数表 combat.tsv（#1574）：键值表（读法见 KeyValueSchema），人物的准确敏捷底数、攻速和攻击间隔、幸运、自然回复、喝药节奏、武器磨损的原版点数。
 * 公式的形状在 mir.rules.Rules / Recovery / PotionRules / Durability 里（每个键用在哪写在表的「说明」列）。
 * 规则代码用 `Tuning.current.combat(CombatParams.键)` 现查，换表后马上生效。
 */
object CombatParams extends KeyValueSchema("combat.tsv"):
  val File: String = file

  val baseHit           = int("baseHit", 0, 1_000)
  val warriorAgility    = int("warriorAgility", 0, 1_000)
  val wizardAgility     = int("wizardAgility", 0, 1_000)
  val taoistAgility     = int("taoistAgility", 0, 1_000)
  val hitIntervalBaseMs = int("hitIntervalBaseMs", 100, 10_000)
  val hitIntervalStepMs = int("hitIntervalStepMs", 0, 1_000)
  val hitIntervalMinMs  = int("hitIntervalMinMs", 50, 10_000)
  val hitSpeedMaxLevel  = int("hitSpeedMaxLevel", 0, 100)
  val hitSpeedDiv       = int("hitSpeedDiv", 1, 100)
  val luckOddsBase      = int("luckOddsBase", 1, 1_000)
  val playerRegenMs     = int("playerRegenMs", 100, 600_000)
  val monsterRegenMs    = int("monsterRegenMs", 100, 600_000)
  val regenDiv          = int("regenDiv", 1, 10_000)
  val potionTicks       = int("potionTicks", 1, 100)
  val potionTickMs      = int("potionTickMs", 0, 60_000)
  val wearRollSize      = int("wearRollSize", 1, 1_000)
  val wearRollBase      = int("wearRollBase", 0, 1_000)

  def decode(s: Sheet): Either[List[String], Values] =
    decodeWith(s)(identity).flatMap { v =>
      // 原版每刀磨损点数 Random(大小) + 底数 的平均要是整数（本服按「1/weaponWearOdds × 原版这刀的点数 ÷ 平均」判磨不磨，见 Durability）
      val size = v(wearRollSize)
      val sum  = (0 until size).map(_ + v(wearRollBase)).sum
      Either.cond(sum % size == 0 && sum > 0, v, List(s"$file：wearRollSize、wearRollBase 算出的原版平均磨损点数（${sum}/${size}）要是正整数"))
    }
