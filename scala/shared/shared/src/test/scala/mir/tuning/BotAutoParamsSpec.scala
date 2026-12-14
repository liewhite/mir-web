package mir.tuning

import mir.core.Dir
import mir.model.Sex
import mir.rules.{AutoRules, BotTactics, SpellRules}
import zio.test.*

/**
 * 人机打法参数表 bot-tactics.tsv（#1743 起走位刷法的几个在 bot-rules.tsv）、自动功能参数表 auto.tsv（#1575）：内置的数和搬表前代码里写死的一样；
 * 规则读到的就是这些数；换表后立刻读新值；坏表整份不要。
 * 打法本身没改（BotSpec、AutoPilotSpec 照旧通过）；改了写法的几处（挑目标的先后、刷出时掷性别和朝向）在这里核对等价。
 */
object BotAutoParamsSpec extends ZIOSpecDefault:
  private val good = Builtin.files
  private def errs(files: Map[String, String]): List[String] = Tables.decode(files).left.getOrElse(Nil)

  /** 把 file 这张键值表里这些键的值改掉 */
  private def setKeys(file: String, kv: (String, String)*): Map[String, String] =
    good.updated(file, good(file).split("\n", -1).map { line =>
      val cells = line.split("\t", -1)
      kv.find((k, _) => cells.head == k).fold(line)((k, v) => (Array(k, v) ++ cells.drop(2)).mkString("\t"))
    }.mkString("\n"))

  /**
   * 搬表前 BotSquads、BotTactics、BotAi、Bots 里写死的数（键 → 值）；aggroRange、helpRange #1593 删了（警戒、叫帮手的范围改在各玩法的表）；
   * #1743 起走位和刷法的几个挪到 bot-rules.tsv（oldRules），botHelpRange 挪到站点表「叫帮手」（ManorSpec 核对）
   */
  private val oldBot = Map(
    "botThinkMs" -> 300, "botThinkJitterMs" -> 100, "switchCooldownMs" -> 3000,
    "switchLowHpPct" -> 30, "potionHpPct" -> 50, "urgentHpPct" -> 20, "manaPct" -> 30, "botPotionGapMs" -> 1500,
    "skillLevel" -> 3, "wideHitFoes" -> 2, "rushMinDist" -> 2, "rushMaxDist" -> 3
  )
  private val oldRules = Map(
    "regroup" -> 6, "homeLeash" -> 8, "botWanderPct" -> 5,
    "marchKeepUp" -> 2, "waypointReach" -> 2, "stuckWaitMs" -> 200, "botPathNodes" -> 2000, "spawnSpread" -> 6
  )
  /** 搬表前 AutoRules 里写死的数 */
  private val oldAuto = Map(
    "castRetryMs" -> 3000, "healBelowPct" -> 70, "healRetryExtraMs" -> 400, "reHideAfterMs" -> 5000, "huntRadius" -> 12, "castHuntRadius" -> 12, "huntDetourSteps" -> 6,
    "randomQuietMs" -> 3000, "fleeGapMs" -> 3000, "randomRetryMs" -> 60_000, "barrageRetryMs" -> 10_000, "poisonRetryMs" -> 1000,
    "autoPotionGapMs" -> 1500, "rescueGapMs" -> 1000,
    // #1582 从 Pilot 搬进来的
    "manualQuietMs" -> 1000, "echoMs" -> 1500, "flightEchoMs" -> 3000, "lookEveryMs" -> 200, "castEchoLagMs" -> 200,
    "huntTries" -> 3, "autoPathNodes" -> 3000, "lootRadius" -> 6, "fightBackRange" -> 8
    // #1628 加的 smallSpecialMinPoints 12-04 #1662 删了：门槛改成玩家设置里的拖动条（CharSettings.smallSpecialAt）
  )

  /** #1580 加进 bot-tactics.tsv 的非数字键（挑目标先后、带的物品），在 NamesParamsSpec 比对 */
  /** 以及 #1707 加的键（发呆看门狗、太阳水、出招先后），在 BotStyleSpec 测 */
  private val Since1580 = Set(
    "botStallMs", "sunHpPct", "sunMpPct", "warriorMoves", "wizardMoves", "taoistMoves",
    // #1710 加的护主的键，在 BotEscortSpec 测（挑目标策略 targeting #1743 删了，由来路定）
    "escortLeash", "followNear",
    // #1716 遛人的键（躲近战、魔法盾一破就补），在 BotKiteSpec 测
    // （#1853 走位打分起 coverJobs、coverLeash 删了，dodge* 照旧用；加 wizardSafetyPct、taoistSafetyPct，在 BotStepSpec、BotKiteSpec 测）
    "dodgeFrom", "dodgeNear", "dodgeLine", "dodgeHitMs", "dodgeGapMs", "shieldReflex", "wizardSafetyPct", "taoistSafetyPct",
    // #1722 强盗的键（游荡、整图随机落点），在 BanditSpec 测（补齐浮动 #1743 挪到站点表）
    "roamMinDist", "roamMaxDist", "roamGiveUpMs", "landingAway", "castLog",
    // #1851 出招重做（攻击招池、对象价值、打分），在 CastScoreSpec、BotUtilitySpec 测（switchNear、targetOrder、escortOrder、huntOrder 和 #1834 的挂机门槛删了）
    "wizardSpells", "taoistSpells", "worthWarrior", "worthWizard", "worthTaoist", "worthPetTaoist", "worthPet", "worthMonster", "worthLowHp",
    "worthHitMaster", "worthMasterTarget", "worthMark", "threatPct", "threatMs", "stickPct", "switchNowPct",
    "killBonusPct", "slowWorthPct", "poisonWorthPct", "healWorthPct", "manaWorth", "fireWallTicks", "castSharpness", "castShortlistPct",
    // #1852 道士辅助进出招池打分，在 CastScoreSpec、BotUtilitySpec 测
    "worthAlly", "armorHits", "enhanceHits", "summonWorthPct",
    // #1860 出招打分时正锁定的目标另加，在 BotUtilitySpec、CastScoreSpec 测（#1772 的 fireWallNear 删了）
    "focusEdgePct",
    // #1962 雇佣兵单独一档价值，在 BotUtilitySpec 测
    "worthHireling", "escortBots",
    // #1965 雇佣兵道士加血加防分主人、自己、队友，在 CastScoreSpec、BotEscortSpec 测
    "worthAllyMaster", "worthAllyMate",
    // #1715 auto.tsv 的「特殊」捡物名单，在下面「特殊名单」那条测
    "specialPickups")
  private def tsvValues(file: String): Map[String, Int] =
    good(file).split("\n").toList.filterNot(l => l.startsWith("#") || l.startsWith("键\t") || l.trim.isEmpty)
      .map(_.split("\t", -1)).filterNot(c => Since1580(c(0))).map(c => c(0) -> c(1).toInt).toMap

  def spec = suite("人机打法参数表、自动功能参数表（#1575）")(
    test("内置表的键和值和搬表前代码里写死的一样") {
      assertTrue(
        BotParams.keyNames.toSet -- Since1580 == oldBot.keySet,
        BotRuleParams.keyNames.toSet -- Since1580 == oldRules.keySet,
        AutoParams.keyNames.toSet -- Since1580 == oldAuto.keySet,
        tsvValues(BotParams.File) == oldBot,
        tsvValues(BotRuleParams.File) == oldRules,
        tsvValues(AutoParams.File) == oldAuto
      )
    },
    test("规则读到的数和搬表前一样") {
      val t = BotTactics.standard
      val r = Tuning.current.botRules
      assertTrue(
        (t(BotParams.botThinkMs), t(BotParams.botThinkJitterMs), t(BotParams.switchCooldownMs), t(BotParams.switchLowHpPct)) == (300, 100, 3000L, 30),
        (t(BotParams.potionHpPct), t(BotParams.urgentHpPct), t(BotParams.manaPct), t(BotParams.botPotionGapMs), r(BotRuleParams.regroup), r(BotRuleParams.botWanderPct)) == (50, 20, 30, 1500L, 6, 5),
        (t(BotParams.wideHitFoes), t(BotParams.rushMinDist), t(BotParams.rushMaxDist), r(BotRuleParams.marchKeepUp), r(BotRuleParams.waypointReach), r(BotRuleParams.stuckWaitMs), r(BotRuleParams.botPathNodes), r(BotRuleParams.spawnSpread)) ==
          (2, 2, 3, 2, 2, 200, 2000, 6),
        r(BotRuleParams.homeLeash) == 8, t(BotParams.skillLevel) == 3,
        (AutoRules.CastRetryMs, AutoRules.HealBelowPercent, AutoRules.ReHideAfterMs, AutoRules.HuntRadius, AutoRules.RandomQuietMs) ==
          (3000, 70, 5000, 12, 3000),
        (AutoRules.FleeGapMs, AutoRules.RandomRetryMs, AutoRules.BarrageRetryMs, AutoRules.PoisonRetryMs, AutoRules.PotionGapMs, AutoRules.RescueGapMs) ==
          (3000, 60_000, 10_000, 1000, 1500, 1000),
        AutoRules.HealRetryMs == SpellRules.HealingDelayMs + 400,
        (AutoRules.ManualQuietMs, AutoRules.EchoMs, AutoRules.FlightEchoMs, AutoRules.LookEveryMs, AutoRules.CastEchoLagMs) == (1000, 1500, 3000, 200, 200),
        (AutoRules.HuntTries, AutoRules.PathNodes, AutoRules.LootRadius, AutoRules.FightBackRange) == (3, 3000, 6, 8)
      )
    },
    test("改了写法的地方和原写法等价：性别 0 是男、共 2 种，方向共 8 个（掷骰的个数和顺序不变）") {
      assertTrue(Sex.values.length == 2, Sex.fromOrdinal(0) == Sex.Male, Sex.fromOrdinal(1) == Sex.Female, Dir.values.length == 8)
    },
    test("换表后规则立刻读新值，换回来复原") {
      val edited = Tables.decode(
        setKeys(BotParams.File, "stickPct" -> "40", "skillLevel" -> "2", "switchCooldownMs" -> "5000", "rushMaxDist" -> "4") ++
          Map(AutoParams.File -> setKeys(AutoParams.File, "huntRadius" -> "10", "healRetryExtraMs" -> "100", "randomRetryMs" -> "30000")(AutoParams.File))
      ).toOption.get
      def snapshot = (BotTactics.standard(BotParams.stickPct), BotTactics.standard(BotParams.skillLevel), BotTactics.standard(BotParams.switchCooldownMs), BotTactics.standard(BotParams.rushMaxDist),
        AutoRules.HuntRadius, AutoRules.HealRetryMs - SpellRules.HealingDelayMs, AutoRules.RandomRetryMs)
      val before = snapshot
      val during = Tuning.withTables(edited)(snapshot)
      assertTrue(
        before == (30, 3, 3000L, 3, 12, 400, 60_000),
        during == (40, 2, 5000L, 4, 10, 100, 30_000),
        snapshot == before
      )
    },
    test("坏表整份不要：缺键、超范围、冲撞最近大于最远") {
      def drop(k: String)(t: String) = t.split("\n", -1).filterNot(_.startsWith(k + "\t")).mkString("\n")
      val missing = errs(good.updated(BotParams.File, drop("stickPct")(good(BotParams.File))))
      val auto    = errs(good.updated(AutoParams.File, drop("huntRadius")(good(AutoParams.File))))
      val range   = errs(setKeys(BotParams.File, "skillLevel" -> "4"))
      val rush    = errs(setKeys(BotParams.File, "rushMinDist" -> "5"))
      assertTrue(
        missing.exists(_.contains("bot-tactics.tsv：缺键 stickPct")),
        auto.exists(_.contains("auto.tsv：缺键 huntRadius")),
        range.exists(_.contains("bot-tactics.tsv")),
        rush.exists(_.contains("rushMinDist"))
      )
    },
    test("特殊名单（#1715、#1750）：内置是用户定的五样、七样特戒项链（#1916）加 20 种荣誉勋章，名单里的归「特殊」、别的按原来的类别；换表立刻按新名单；名单里写了物品表没有的就报错") {
      import mir.core.ItemName
      import mir.model.PickupKind
      import mir.rules.PickupClass
      def cls(n: String) = AutoRules.pickupClass(Tuning.current.items.item(ItemName(n)).get)
      val medals  = for a <- 1 to 4; b <- 1 to 5 yield s"荣誉勋章${a}${b}号"
      val five    = List("麻痹戒指", "传送戒指", "隐身戒指", "火焰戒指", "超负载戒指", "复活戒指", "护身戒指", "探测项链", "超级祝福油", "火龙珠", "沃玛号角", "祖玛头像") ++ medals
      val edited  = Tables.decode(setKeys(AutoParams.File, "specialPickups" -> "铁剑")).toOption.get
      val during  = Tuning.withTables(edited)((cls("铁剑"), cls("麻痹戒指")))
      val bad     = Tables.decode(setKeys(AutoParams.File, "specialPickups" -> "铁剑 不存在的东西")).toOption.get
      assertTrue(
        Tables.builtin.auto(AutoParams.specialPickups).toList == five,
        five.forall(cls(_) == PickupClass.Special),
        cls("铁剑") == PickupClass.Ordinary(PickupKind.Equip), cls("祝福油") == PickupClass.Ordinary(PickupKind.Scroll),
        during == (PickupClass.Special, PickupClass.Ordinary(PickupKind.Equip)),
        AutoParams.check(Tables.builtin.auto, Tables.builtin.items) == Nil,
        AutoParams.check(bad.auto, bad.items) == List("auto.tsv：specialPickups 里的「不存在的东西」物品表 items.tsv 里没有")
      )
    }
  )
