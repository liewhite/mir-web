package mir.tuning

import mir.data.{Catalog, SkillDef, Span}
import mir.model.{Job, PoisonKind}
import mir.rules.*
import mir.testkit.TestFiles
import zio.test.*
import mir.model.Skill

/**
 * 技能参数表 skills.tsv、战斗参数表 combat.tsv（#1574）：内置的数和搬表前代码里写死的一样；
 * 改了写法的公式和搬表前的原写法逐点（随机的逐次掷骰）一样；换表后规则立刻读新值；坏表整份不要。
 */
object SkillCombatParamsSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)
  private def skillDefs: List[SkillDef] = Skill.values.toList.flatMap(s => catalog.skill(s.id))

  private val good = Builtin.files
  private def errs(files: Map[String, String]): List[String] = Tables.decode(files).left.getOrElse(Nil)

  /** 把 file 这张键值表里这些键的值改掉 */
  private def setKeys(file: String, kv: (String, String)*): Map[String, String] =
    good.updated(file, good(file).split("\n", -1).map { line =>
      val cells = line.split("\t", -1)
      kv.find((k, _) => cells.head == k).fold(line)((k, v) => (Array(k, v) ++ cells.drop(2)).mkString("\t"))
    }.mkString("\n"))

  /** 搬表前 SpellRules、SwordRules、Skill、Rules、Recovery、Refill、Durability、Combat 里写死的数（键 → 值） */
  private val oldSkills = Map(
    "castRange" -> 8, "spellIntervalMs" -> 800, "spellIntervalMinMs" -> 600, "skillCutStepPct" -> 5, "skillCutMaxPct" -> 40, "power13FixedDiv" -> 3, "blastRadius" -> 1, "thunderStormRadius" -> 2,
    "hellFireLength" -> 5, "lightningLength" -> 8, "groupRadius" -> 1, "defenceRadius" -> 3,
    "fireWallBase" -> 10, "fireWallTickMs" -> 3000, "defenceUpBase" -> 60, "defenceUpScLoMul" -> 10,
    "defenceUpLevelDiv" -> 7, "invisibleBase" -> 30, "invisibleScMul" -> 3, "holyCurtainBase" -> 40, "holyCurtainScMul" -> 3,
    "showHpSecsBase" -> 30, "showHpSecsScMul" -> 2,
    "healScMul" -> 2, "healDelayMs" -> 800, "healPoolCap" -> 300, "healPerTick" -> 10, "healTickBaseMs" -> 600,
    "healTickPerLevelMs" -> 10, "healTickMaxCutMs" -> 400,
    "poisonTickMs" -> 2000, "poisonSecsScMul" -> 1, "poisonRollDiv" -> 2, "greenPoisonSecsBase" -> 10, "redPoisonSecsBase" -> 10,
    "redPoisonBasePct" -> 10, "redPoisonPerLevelPct" -> 5,
    "holyCurtainRoll" -> 4, "spaceMoveRoll" -> 11, "spaceMoveBase" -> 4, "spaceMovePerLevel" -> 2, "showHpRoll" -> 6,
    "showHpOddsBase" -> 3, "turnUndeadLevelRoll" -> 2, "turnUndeadLevelLimit" -> 50, "turnUndeadBasePct" -> 15,
    "turnUndeadPerLevelPct" -> 7, "repelRoll" -> 20, "repelBase" -> 6, "repelPerLevel" -> 3, "repelExtraRoll" -> 2,
    "rushCooldownMs" -> 3000, "rushMinSteps" -> 2, "rushRoll" -> 20, "rushBase" -> 6, "rushPerLevel" -> 4,
    "rushImpactUnit" -> 10, "rushCrashRollUnit" -> 10, "rushCrashPerStep" -> 3, "rushPushTwoLevel" -> 3,
    "tameHitRollBase" -> 4, "tameSeizeOdds" -> 2, "tameSeizeBase" -> 10, "tameSeizePerLevel" -> 5, "tameCrazyOdds" -> 3,
    "tameCrazyBase" -> 10, "tameCrazyRoll" -> 20, "tameHpUnit" -> 100, "tameRollMin" -> 2, "tameRollMul" -> 2, "tameKillOdds" -> 14,
    "shinsuCalmMs" -> 60_000, "skeletonWalkBaseMs" -> 1200, "skeletonWalkPerLevelMs" -> 250, "skeletonHitBaseMs" -> 3000,
    "skeletonHitPerLevelMs" -> 600, "petWalkCapBaseMs" -> 1500, "petWalkCapPerLevelMs" -> 200, "petHitCapBaseMs" -> 2000,
    "petHitCapPerLevelMs" -> 200, "shinsuWalkBaseMs" -> 500, "shinsuWalkPerLevelMs" -> 50, "shinsuHitBaseMs" -> 1500,
    "shinsuHitPerLevelMs" -> 100,
    "oneSwordHitPerLevel" -> 3, "spiritSwordHitNum" -> 8, "spiritSwordHitDen" -> 3, "powerHitEveryBase" -> 7, "powerHitBonus" -> 5,
    "longHitLevelOffset" -> 2, "wideHitMp" -> 3, "smartWideHitMin" -> 2, "fireBasePct" -> 40, "firePerLevelPct" -> 40,
    "fireCooldownMs" -> 10_000, "trainRoll" -> 3,
    // #1582 搬进来的：法术伤害落地时刻（每格 80、瞬发 100、爆开 200）、火墙时长里魔法随机值除以几（原写法 >> 1）
    "flyMsPerCell" -> 80, "strikeDelayMs" -> 100, "burstDelayMs" -> 200, "fireWallMcDiv" -> 2,
    // #1584 从 rates.tsv 搬来（数没变）
    "skillTrain" -> 100,
    // #1764 新加：逐日剑法、狮子吼（GxxM2 默认值、官服资料，来历见表的备注）
    "sunSwordReach" -> 4, "sunSwordBasePct" -> 40, "sunSwordPerLevelPct" -> 40, "sunSwordFalloffDiv" -> 8, "sunSwordCooldownMs" -> 8_000,
    "lionRoarLevelGap" -> 0, "lionRoarPlayers" -> 1, "lionRoarPets" -> 0,
    // #1765 新加：寒冰掌、灭天火、流星火雨（GxxM2 默认值，来历见表的备注）
    "frostPalmDelayMs" -> 500, "frostPalmPushRoll" -> 20, "frostPalmPushBase" -> 6, "frostPalmPushPerLevel" -> 3,
    "heavenFireDelayMs" -> 300, "heavenFireDrainPct" -> 100, "meteorRadius" -> 2,
    // #1773 新加：寒冰掌减速（官服公告 2 秒；速度降到七成是用户 12-08 15:02 定的）
    "frostPalmSlowMs" -> 2000, "frostPalmSlowStepPct" -> 143,
    // #1766 新加：噬血术（GxxM2 默认值，来历见表的备注）
    "bloodBiteScMul" -> 2, "bloodBiteDelayMs" -> 300, "bloodBiteSuckMs" -> 600, "bloodBiteHealMs" -> 1000, "bloodBiteHealPct" -> 50,
    // #2090 新加：技巧项链熟练度倍数（原版 TrainSkill × 3）
    "fastTrainMul" -> 3
  )
  /** 不是单个整数的键：半月弯刀打的方向（#1582，搬表前 Combat 里的 List(1, 2, 6, 7, 3, 5, 4)）；狮子吼各级范围、时长（#1764）；流星火雨砸几下的时刻（#1765）；无极真气各级加成、时长（#1766） */
  private val oldSkillLists =
    Map("wideHitTurns" -> "1 2 6 7 3 5 4", "lionRoarRadius" -> "2 2 3 5", "lionRoarMs" -> "3000 4000 5000 6000", "meteorHitsMs" -> "800 1200",
      "ultEnhancerPct" -> "40 60 80 100", "ultEnhancerMs" -> "3000 3000 6000 9000", "frostPalmSlowPct" -> "0 10 20 30")
  private val oldCombat = Map(
    "baseHit" -> 5, "warriorAgility" -> 15, "wizardAgility" -> 15, "taoistAgility" -> 18, "hitIntervalBaseMs" -> 900,
    "hitIntervalStepMs" -> 60, "hitIntervalMinMs" -> 300, "hitSpeedMaxLevel" -> 15, "hitSpeedDiv" -> 2, "luckOddsBase" -> 10,
    "playerRegenMs" -> 2000, "monsterRegenMs" -> 6000, "regenDiv" -> 75, "potionPerTickBase" -> 5, "potionPerTickLevelDiv" -> 10,
    // #1760 新加（用户 12-08 定：脱离战斗喝药加速）
    "potionCalmMs" -> 5000, "potionCalmPerTickPct" -> 2,
    "wearRollSize" -> 5, "wearRollBase" -> 2,
    // #1584 从 rates.tsv 搬来（数没变）
    "struckRegenMs" -> 5000, "struckRegenPct" -> 20, "petCalmMs" -> 5000, "petCalmRegenMs" -> 2000, "petCalmRegenPct" -> 10,
    "weaponWearOdds" -> 3, "weaponWearPerHitMilli" -> 1,
    "paralyzeRingOdds" -> 5, "paralyzeRingMs" -> 5000,
    // #1608 新加（用户 12-03 定 0.9^点数）
    "magicAvoidKeepPct" -> 95,
    // #1688 新加（用户 12-06 定同魔法躲避）
    "poisonAvoidKeepPct" -> 90,
    // #1731 新加（原版护身戒指 1.5 倍）
    "manaGuardMpPct" -> 150,
    // #2091 新加（原版魔血套每件 25、齐套 50，虹魔套每件 5%、不足 2 点不回、齐套准确 +2）
    "manaToHealthPiece" -> 25, "manaToHealthSet" -> 50,
    "suckHealthPiecePct" -> 5, "suckHealthMin" -> 2, "suckHealthSetHit" -> 2,
    // #1735 新加（原版复活戒指 60 秒一次、每次 1 点持久）
    "revivalRingCooldownMs" -> 60000,
    "revivalRingDuraMilli" -> 1000,
    "positionMoveCooldownMs" -> 10000, // #1975 新加
    "positionMoveSnapCells" -> 3,
    "probeCooldownMs" -> 10000 // #2092 新加
  )

  /** 表里某键现在的值（按原文读，和解码结果互相印证） */
  private def tsvValues(file: String): Map[String, Int] =
    good(file).split("\n").toList.filterNot(l => l.startsWith("#") || l.startsWith("键\t") || l.trim.isEmpty)
      .map(_.split("\t", -1)).filterNot(c => oldSkillLists.contains(c(0))).map(c => c(0) -> c(1).toInt).toMap

  private def round(x: Double): Int = math.floor(x + 0.5).toInt
  private val seeds = 0L until 300L
  /** 新旧两种写法用同一个种子各掷一遍，结果都一样 */
  private def sameDraws[A](newer: Rng => A, older: Rng => A): Boolean =
    seeds.forall(s => newer(Rng.seeded(s)) == older(Rng.seeded(s)))

  def spec = suite("技能参数表、战斗参数表（#1574）")(
    test("内置表的键和值和搬表前代码里写死的一样") {
      assertTrue(
        SkillParams.keyNames.toSet == oldSkills.keySet ++ oldSkillLists.keySet,
        oldSkillLists.forall((k, v) => good(SkillParams.File).split("\n").exists(_.startsWith(s"$k\t$v\t"))),
        mir.rules.SwordRules.WideHitTurns == Vector(1, 2, 6, 7, 3, 5, 4),
        CombatParams.keyNames.toSet == oldCombat.keySet,
        tsvValues(SkillParams.File) == oldSkills,
        tsvValues(CombatParams.File) == oldCombat
      )
    },
    test("改了写法的公式（不含随机）和搬表前逐点一样") {
      val levels = 0 to 3
      // 道士没有白送的攻速档（jobs.tsv），只看装备攻速
      def oldSpeed(x: Int)              = math.min(15, if x > 0 then x / 2 else (x - 1) / 2)
      def oldInterval(x: Int)           = math.max(300, 900 - oldSpeed(x) * 60)
      def oldFire(p: Int, l: Int)       = p + round(p / 100.0 * (4 + l * 4) * 10)
      def oldLong(p: Int, l: Int)       = round(p / (3 + 2.0) * (l + 2))
      def oldWide(p: Int, l: Int)       = round(p * ((l + 1) / 4.0)) + 1
      def oldRed(d: Int, pct: Int)      = round(d * (100 + pct) / 100.0)
      def oldLuck(luck: Int)            = Option.when(luck != 0)(10 - math.min(9, math.abs(luck)))
      def oldWear(s: Int)               = (0 until 5).map(r => math.max(0, r + 2 - s)).sum / 5.0 / (3 * 4)
      def oldTame(l: Int, hp: Int)      =
        val n0 = hp / 100
        math.min(1.0, 1.0 / (4 - l) * 0.5 * (1.0 / 3) / (if n0 <= 2 then 2 else n0 * 2) * Rates.tame)
      def oldMana(d: SkillDef, l: Int)  =
        val v = math.floor(d.spell / 4.0 * (l + 1) + d.defSpell / 4.0 * (l + 1) + 0.5).toInt
        if v == 0 then d.spell else v
      def oldRegenMon(hp: Int)          = Recovery.Tick(6000, hp / 75 + 1, 0)
      assertTrue(
        (-200 to 200).forall(x => Rules.hitInterval(x, Job.Taoist) == oldInterval(x) && Rules.hitSpeedLevel(x) == oldSpeed(x)),
        (0 to 20_000).forall(p => levels.forall(l => SwordRules.firePower(p, l) == oldFire(p, l))),
        (0 to 20_000).forall(p => levels.forall(l => SwordRules.longPower(p, l) == oldLong(p, l) && SwordRules.widePower(p, l) == oldWide(p, l))),
        levels.forall(l => SwordRules.oneSwordHit(l) == round(3.0 * l) && SwordRules.spiritSwordHit(l) == round(8.0 / 3 * l)),
        levels.forall(l => SwordRules.powerHitEvery(l) == 7 - l && SwordRules.powerHitPower(100, l) == 105 + l),
        (0 to 3_000).forall(d => (0 to 120).forall(p => SpellRules.redPoisonDamage(d, p) == oldRed(d, p))),
        (-30 to 30).forall(l => Rules.luckOdds(l) == oldLuck(l)),
        (0 to 12).forall(s => Durability.weaponWearChance(s) == oldWear(s)),
        (0 to 120).forall(l => mir.rules.Refill.tickMs(l) == 600 - math.min(400, l * 10)),
        (0 to 100).forall(l => SpellRules.defenceUpAmount(l) == l / 7 + 1),
        (0 to 6_000 by 7).forall(hp => levels.forall(l => SpellRules.tameChance(l, SpellRules.TameTarget(hp, SpellRules.TameKind.Ordinary)) == oldTame(l, hp))),
        skillDefs.forall(d => levels.forall(l => SkillCost.mana(d, l) == oldMana(d, l))),
        (1 to 50_000 by 13).forall(hp => Recovery.monster(hp, None) == oldRegenMon(hp)),
        levels.forall(l =>
          SpellRules.skeletonWalkMs(l) == 1200 - l * 250 && SpellRules.skeletonHitMs(l) == 3000 - l * 600 &&
            SpellRules.petWalkCap(l) == 1500 - l * 200 && SpellRules.petAttackCap(l) == 2000 - l * 200 &&
            SpellRules.shinsuWalkMs(l) == 500 - l * 50 && SpellRules.shinsuHitMs(l) == 1500 - l * 100 && SpellRules.rushSteps(l) == math.max(2, l + 1)),
        SkillCost.cooldownMs(Skill.FireSword, skillDefs.head, 0) == Some(10_000),
        SkillCost.cooldownMs(Skill.Rush, skillDefs.head, 0) == Some(3000),
        (0 to 120).forall(l => Refill.drugPerTick(l) == l / 10 + 5), // 原版 等级 div 10 + 5（#1728）
        Recovery.IntervalMs == 2000
      )
    },
    test("改了写法的随机公式和搬表前用同一串随机数掷出来一样") {
      val levels = 0 to 3
      val sc     = Span(3, 17)
      def gp(base: Int, l: Int, dp: Span)(using rng: Rng)   = round(base / 4.0 * (l + 1)) + dp.lo + rng.random(dp.hi - dp.lo)
      def gp13(n: Int, l: Int, dp: Span)(using rng: Rng) =
        val d10 = n / 3.0
        round((n - d10) / 4 * (l + 1) + d10 + (dp.lo + rng.random(dp.hi - dp.lo)))
      def rpow(r: Span)(using rng: Rng) = if r.hi > r.lo then rng.random(r.hi - r.lo + 1) + r.lo else r.lo
      def oldPoison(d: SkillDef, l: Int, k: PoisonKind)(using rng: Rng) =
        val roll = rpow(sc)
        k match
          case PoisonKind.Green => PoisonDose(gp13(10, l, d.defPower) + roll, roll / 2 + l + 1)
          case PoisonKind.Red   => PoisonDose(gp13(10, l, d.defPower) + roll, 10 + l * 5 + roll / 2)
      def oldTame(l: Int, hp: Int)(using rng: Rng): SpellRules.TameOutcome =
        import SpellRules.TameOutcome.*
        val n0 = hp / 100
        if rng.random(4 - l) != 0 then NoEffect
        else if rng.random(2) != 0 then Seized(l * 5 + 10)
        else if rng.random(3) != 0 then Crazy(rng.random(20) + 10)
        else if rng.random(if n0 <= 2 then 2 else n0 * 2) == 0 then Tamed
        else if rng.random(14) == 0 then Killed
        else NoEffect
      def oldWears(s: Int)(using rng: Rng) = rng.random(3 * 4) < math.max(0, rng.random(5) + 2 - s)
      val checks = skillDefs.flatMap(d => levels.map(l => (d, l))).forall { (d, l) =>
        sameDraws(r => SpellRules.fireWallSecs(d, l, sc)(using r), r => { given Rng = r; gp(10, l, d.defPower) + (rpow(sc) >> 1) }) &&
        sameDraws(r => SpellRules.invisibleSecs(d, l, sc)(using r), r => { given Rng = r; gp13(30, l, d.defPower) + rpow(sc) * 3 }) &&
        sameDraws(r => SpellRules.holyCurtainSecs(d, l, sc)(using r), r => { given Rng = r; gp13(40, l, d.defPower) + rpow(sc) * 3 }) &&
        sameDraws(r => SpellRules.showHpSecs(d, l, sc)(using r), r => { given Rng = r; gp13(rpow(sc) * 2 + 30, l, d.defPower) }) &&
        sameDraws(r => SpellRules.defenceUpSecs(d, l, sc, 0)(using r), r => { given Rng = r; Rules.luckyPower(gp13(60, l, d.defPower) + sc.lo * 10, sc.hi - sc.lo + 1, 0) }) &&
        sameDraws(r => SpellRules.heal(d, l, sc, 0)(using r), r => { given Rng = r; Rules.luckyPower(gp(Rules.magicBase(d.power), l, d.defPower) + sc.lo * 2, (sc.hi - sc.lo) * 2 + 1, 0) }) &&
        PoisonKind.values.forall(k => sameDraws(r => SpellRules.poisonDose(d, l, sc, k)(using r), r => oldPoison(d, l, k)(using r)))
      }
      val odds = levels.forall { l =>
        (1 to 60 by 3).forall { lv =>
          sameDraws(r => SpellRules.holyCurtainCatches(30, lv)(using r), r => r.random(4) + 29 > lv) &&
          sameDraws(r => SpellRules.turnUndeadKills(40, lv, l)(using r), r => r.random(2) + 39 > lv && lv < 50 && r.random(100) < l * 7 + 15 + (40 - lv)) &&
          sameDraws(r => SpellRules.repelPush(40, lv, l)(using r), r => Option.when(40 > lv && r.random(20) < 6 + l * 3 + (40 - lv))(1 + math.max(0, l - 1) + r.random(2))) &&
          sameDraws(r => SpellRules.rushPushes(40, lv, l)(using r), r => 40 > lv && r.random(20) < l * 4 + 6 + (40 - lv))
        } &&
        sameDraws(r => SpellRules.spaceMoveWorks(l)(using r), r => r.random(11) < l * 2 + 4) &&
        sameDraws(r => SpellRules.showHpWorks(l)(using r), r => r.random(6) <= l + 3) &&
        (0 to 5).forall(p => sameDraws(r => SpellRules.rushImpact(l, p)(using r), r => { val n = math.max(0, l + 1 - p); r.random((n + 1) * 10) + (n + 1) * 10 })) &&
        sameDraws(r => SpellRules.rushCrash(l)(using r), r => r.random((l + 1) * 10) + (l + 2) * 3) &&
        List(50, 250, 999, 2000).forall(hp => sameDraws(r => SpellRules.tameOriginal(l, SpellRules.TameTarget(hp, SpellRules.TameKind.Ordinary))(using r), r => oldTame(l, hp)(using r)))
      }
      val wear  = (0 to 8).forall(s => sameDraws(r => Durability.weaponWears(s)(using r), r => oldWears(s)(using r)))
      val train = sameDraws(r => Rates.trainGain(using r), r => r.random(3) + 1)
      assertTrue(checks, odds, wear, train)
    },
    test("人物属性：准确、敏捷底数和攻击间隔和搬表前一样（道士敏捷 18，其余 15）") {
      def st(j: Job) = Rules.computeStats(j, 30, Nil, PassiveSkills())
      assertTrue(
        Job.values.forall(j => st(j).hit == 5),
        st(Job.Taoist).agility == 18, st(Job.Warrior).agility == 15, st(Job.Wizard).agility == 15
      )
    },
    test("换表后规则立刻读新值，换回来复原") {
      val edited = Tables.decode(
        setKeys(SkillParams.File, "castRange" -> "9", "fireCooldownMs" -> "7000", "tameSeizeBase" -> "20", "trainRoll" -> "1") ++
          Map(CombatParams.File -> setKeys(CombatParams.File, "baseHit" -> "8", "taoistAgility" -> "20", "potionPerTickBase" -> "4", "wearRollBase" -> "1", "wearRollSize" -> "3")(CombatParams.File))
      ).toOption.get
      def snapshot = (
        SpellRules.CastRange,
        SkillCost.cooldownMs(Skill.FireSword, skillDefs.head, 0),
        SpellRules.tameOriginal(0, SpellRules.TameTarget(100, SpellRules.TameKind.Ordinary))(using Rng.sequence(0, 1)),
        Rates.trainGain(using Rng.highest),
        Rules.computeStats(Job.Taoist, 30, Nil, PassiveSkills()).hit,
        Rules.computeStats(Job.Taoist, 30, Nil, PassiveSkills()).agility,
        Refill.drugPerTick(30),
        Durability.weaponWearChance(0)
      )
      val before = snapshot
      val during = Tuning.withTables(edited)(snapshot)
      assertTrue(
        before == (8, Some(10_000), SpellRules.TameOutcome.Seized(10), 3, 5, 18, 8, 1.0 / 3),
        // 原版磨损换成 随机 3 + 1：平均 2 点，强度 0 时每刀都磨 1～3 点，机会仍是 1/weaponWearOdds
        during == (9, Some(7000), SpellRules.TameOutcome.Seized(20), 1, 8, 20, 7, 1.0 / 3),
        snapshot == before
      )
    },
    test("坏表整份不要：缺键、不认识的键、超范围、原版磨损平均不是整数") {
      def drop(k: String)(t: String) = t.split("\n", -1).filterNot(_.startsWith(k + "\t")).mkString("\n")
      val missing = errs(good.updated(SkillParams.File, drop("castRange")(good(SkillParams.File))))
      val unknown = errs(good.updated(SkillParams.File, good(SkillParams.File) + "castRang\t8\t\t\n"))
      val range   = errs(setKeys(SkillParams.File, "tameHitRollBase" -> "3"))
      val wear    = errs(setKeys(CombatParams.File, "wearRollSize" -> "4"))
      val combat  = errs(good.updated(CombatParams.File, drop("regenDiv")(good(CombatParams.File))))
      assertTrue(
        missing.exists(_.contains("skills.tsv：缺键 castRange")),
        unknown.exists(_.contains("不认识的键「castRang」")),
        range.exists(e => e.contains("tameHitRollBase") || e.contains("超出允许范围")),
        wear.exists(_.contains("原版平均磨损点数")),
        combat.exists(_.contains("combat.tsv：缺键 regenDiv"))
      )
    }
  )
