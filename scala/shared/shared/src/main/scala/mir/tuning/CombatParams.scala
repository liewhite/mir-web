package mir.tuning

/**
 * 战斗参数表 combat.tsv（#1574）：键值表（读法见 KeyValueSchema），人物的准确敏捷底数、攻速和攻击间隔、幸运、自然回复、喝药节奏、武器磨损的原版点数；#1584 起本服改过的野怪挨打回血打折、宝宝脱战回血、武器磨损机会也在这里。
 * 公式的形状在 mir.rules.Rules / Recovery / Refill / Durability 里（每个键用在哪写在表的「说明」列）。
 * 规则代码用 `Tuning.current.combat(CombatParams.键)` 现查，换表后马上生效。
 */
object CombatParams extends KeyValueSchema("combat.tsv"):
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
  /** 普通药每拍从血池、蓝池各取 等级 ÷ potionPerTickLevelDiv + potionPerTickBase 点（#1728，节拍在 skills.tsv healTick*） */
  val potionPerTickBase     = int("potionPerTickBase", 1, 10_000)
  val potionPerTickLevelDiv = int("potionPerTickLevelDiv", 1, 10_000)
  /** 本服改过（#1760）：这么多毫秒内没挨打也没出手算脱离战斗，普通药每拍至少回血（蓝）上限的 potionCalmPerTickPct% */
  val potionCalmMs         = int("potionCalmMs", 0, 600_000)
  val potionCalmPerTickPct = int("potionCalmPerTickPct", 0, 100)
  // ---------- 本服改过的回血（#1584 从 rates.tsv 搬来） ----------
  /** 野怪挨打后这么多毫秒内自然回血打折 */
  val struckRegenMs     = int("struckRegenMs", 0, 600_000)
  /** 野怪挨打后打折期间，每跳只回原来的百分之几 */
  val struckRegenPct    = int("struckRegenPct", 0, 100)
  /** 宝宝这么多毫秒内没挨打也没出手算脱离战斗 */
  val petCalmMs         = int("petCalmMs", 0, 600_000)
  /** 脱离战斗的宝宝每隔多少毫秒回一次血 */
  val petCalmRegenMs    = int("petCalmRegenMs", 500, 600_000)
  /** 脱离战斗的宝宝每次回血上限的百分之几 */
  val petCalmRegenPct   = int("petCalmRegenPct", 1, 100)

  // ---------- 武器磨损 ----------
  val wearRollSize      = int("wearRollSize", 1, 1_000)
  val wearRollBase      = int("wearRollBase", 0, 1_000)
  /** 本服改过（#1584 从 rates.tsv 搬来）：强度 0 的武器每砍中一刀 1/这个数 的机会磨损（#1535） */
  val weaponWearOdds    = int("weaponWearOdds", 1, 1_000_000)
  /** 武器磨损一次掉多少持久（千分之一点，存档单位） */
  val weaponWearPerHitMilli = int("weaponWearPerHitMilli", 0, 65_535)

  // ---------- 魔法躲避（#1608） ----------
  /** 被魔法打中的概率 = (这个数%)^魔法躲避点数（用户 12-03 定 90，12-07 #1726 改 95） */
  val magicAvoidKeepPct = int("magicAvoidKeepPct", 0, 100)

  // ---------- 毒物躲避（#1688） ----------
  /** 中毒、麻痹的概率 = (这个数%)^毒物躲避点数（用户 12-06 定同魔法躲避，90） */
  val poisonAvoidKeepPct = int("poisonAvoidKeepPct", 0, 100)

  // ---------- 麻痹戒指（#1570） ----------
  /** 戴麻痹戒指近身砍中时 1/这个数 的机会麻痹对方（原版 AttackPosionRate） */
  val paralyzeRingOdds  = int("paralyzeRingOdds", 1, 1_000_000)
  /** 麻痹多久（原版 AttackPosionTime 5 秒） */
  val paralyzeRingMs    = int("paralyzeRingMs", 0, 600_000)

  // ---------- 护身戒指（#1731） ----------
  /** 戴护身戒指掉血时每 1 点血改扣这么多百分之一点蓝（原版 1.5 倍） */
  val manaGuardMpPct    = int("manaGuardMpPct", 1, 10_000)

  // ---------- 魔血套、虹魔套（#2091） ----------
  /** 魔血：每件把多少点魔法上限挪到血上限（原版 AniCount 25） */
  val manaToHealthPiece  = int("manaToHealthPiece", 0, 10_000)
  /** 魔血：项链、戒指、手镯三件齐再挪多少点（原版 50） */
  val manaToHealthSet    = int("manaToHealthSet", 0, 10_000)
  /** 虹魔：每件近身吸血百分之几（原版 AniCount 5） */
  val suckHealthPiecePct = int("suckHealthPiecePct", 0, 100)
  /** 虹魔：一下回不到这么多点就不回（原版 2） */
  val suckHealthMin      = int("suckHealthMin", 1, 10_000)
  /** 虹魔：三件齐加多少准确（原版 2） */
  val suckHealthSetHit   = int("suckHealthSetHit", 0, 100)

  // ---------- 复活戒指（#1735） ----------
  /** 两次复活至少隔多久（原版 dwRevivalTime 60 秒） */
  val revivalRingCooldownMs = int("revivalRingCooldownMs", 0, 86_400_000)
  /** 每复活一次扣多少持久，千分之一点（原版 1000 = 1 点） */
  val revivalRingDuraMilli  = int("revivalRingDuraMilli", 0, 1_000_000)

  // ---------- 传送戒指（#1975） ----------
  /** 两次定点传送至少隔多久（原版 dwUserMoveTime 10 秒） */
  val positionMoveCooldownMs = int("positionMoveCooldownMs", 0, 86_400_000)
  /** 点的那格站不了时，在周围几格内找最近能站的（大地图上一格不到两个像素，点不准） */
  val positionMoveSnapCells  = int("positionMoveSnapCells", 0, 20)

  // ---------- 探测项链（#2092） ----------
  /** 两次探测至少隔多久（原版 m_dwProbeTick 10 秒） */
  val probeCooldownMs = int("probeCooldownMs", 0, 86_400_000)

  // 原版每刀磨损点数 Random(大小) + 底数 的平均要是整数（本服按「1/weaponWearOdds × 原版这刀的点数 ÷ 平均」判磨不磨，见 Durability）
  constraint { v =>
    val sum = (0 until v(wearRollSize)).map(_ + v(wearRollBase)).sum
    sum % v(wearRollSize) == 0 && sum > 0
  }(v => s"wearRollSize、wearRollBase 算出的原版平均磨损点数（${(0 until v(wearRollSize)).map(_ + v(wearRollBase)).sum}/${v(wearRollSize)}）要是正整数")
