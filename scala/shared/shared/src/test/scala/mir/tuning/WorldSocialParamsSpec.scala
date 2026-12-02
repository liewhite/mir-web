package mir.tuning

import mir.core.{Cell, Exp, ItemName, MonsterName}
import mir.data.Catalog
import mir.model.{AttackMode, EquipSlot, Job, Sex}
import mir.rules.{Claim, GroupRules, Pk, PkStanding, SafeZone, SiegeRules, SpellRules, TrialRules}
import mir.testkit.TestFiles
import mir.world.{CharacterData, Engaged, Grudge, MonsterAi, Roster, StarterKit, UidSource, World}
import zio.test.*

/**
 * 第 5 批（#1577）：PK pk.tsv、社交 social.tsv、攻沙巴克 siege.tsv、试炼房 trial-room.tsv、怪物行为 monster-ai.tsv、世界 world.tsv、
 * 新角色带的东西 starter-kit.tsv（和 growth.tsv 的 starterGold）、地图表的「脚步声」列、skills.tsv 的 rushPushTwoLevel。
 * 内置的数和名字和搬表前代码里写死的一样；改了写法的规则和搬表前的原写法逐点一样；换表后规则立刻读新值；坏表整份不要。
 */
object WorldSocialParamsSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  private val good = Builtin.files
  private def errs(files: Map[String, String]): List[String] = Tables.decode(files).left.getOrElse(Nil)
  private def checkErrs(files: Map[String, String]): List[String] =
    Tables.decode(files).fold(e => throw new AssertionError(e.mkString("；")), t => Tables.check(t, catalog))

  /** 在 files 上把 file 这张键值表里这些键的值改掉 */
  private def setKeysOn(files: Map[String, String], file: String, kv: (String, String)*): Map[String, String] =
    files.updated(file, files(file).split("\n", -1).map { line =>
      val cells = line.split("\t", -1)
      kv.find((k, _) => cells.head == k).fold(line)((k, v) => (Array(k, v) ++ cells.drop(2)).mkString("\t"))
    }.mkString("\n"))
  private def setKeys(file: String, kv: (String, String)*): Map[String, String] = setKeysOn(good, file, kv*)
  private def append(file: String, line: String): Map[String, String] = good.updated(file, good(file) + line + "\n")

  private def tsvValues(file: String): Map[String, String] =
    good(file).split("\n").toList.filterNot(l => l.startsWith("#") || l.startsWith("键\t") || l.trim.isEmpty)
      .map(_.split("\t", -1)).map(c => c(0) -> c(1)).toMap

  // ---------- 搬表前代码里写死的数 ----------
  private val oldPk = Map(
    "killPoints" -> "100", "pointsPerLevel" -> "100", "redLevel" -> "2", "decayMs" -> "120000", "flagMs" -> "60000",
    "arrivalGraceMs" -> "3000", "safeRadius" -> "10", "defaultAttackMode" -> "和平"
  )
  private val oldSocial = Map(
    "groupMaxMembers" -> "11", "groupShareRange" -> "12", "groupExpBonus" -> "1.3 1.4 1.5 1.6 1.7 1.8 1.9 2 2.1 2.2",
    "friendsMax" -> "50", "whisperMaxChars" -> "100", "sayMaxChars" -> "100"
  )
  private val oldSiege = Map(
    "graceMs" -> "3000", "cityUFrom" -> "860", "cityUTo" -> "1000", "cityVFrom" -> "270", "cityVTo" -> "418",
    "attackStart" -> "675,333", "defendStart" -> "12,13", "palaceHeart" -> "12,14",
    "approach" -> "669,327 662,320 647,299 636,280", "posts" -> "662,320 647,299 636,280",
    "postLeash" -> "12", "marchReach" -> "6", "palaceLeash" -> "40"
  )
  private val Since1580 = Set("tamedPets", "randomMove", "drugs")
  private val oldRoom = Map("entry" -> "11,22", "foeAt" -> "19,14", "leaveMs" -> "30000", "warnMs" -> "60000", "holdExtraMs" -> "30000")
  private val oldAi = Map(
    "thinkBaseMs" -> "100", "thinkJitterMs" -> "100", "thinkSeizedMs" -> "200", "keepTargetRange" -> "14", "monsterSearch" -> "7",
    "guardSearch" -> "6", "petSearch" -> "8", "petLeash" -> "20", "petFollowGap" -> "2", "struckSwitchOdds" -> "6", "wanderPercent" -> "4",
    "wanderPauseJitterMs" -> "1000", "pathMaxSteps" -> "200", "stepFailPauseMs" -> "500",
    "statueWakeRange" -> "2", "statueWakeAllRange" -> "7", "buriedOutRange" -> "3", "centipedeOutRange" -> "4", "centipedeRestMs" -> "10000",
    "centipedeUpMinMs" -> "3000", "centipedeHideRange" -> "5", "centipedeHideAfterMs" -> "10000",
    "explodeAfterMs" -> "60000", "spitReach" -> "2", "spitPoisonOdds" -> "20", "spitPoisonMs" -> "30000", "spitPoisonPower" -> "1",
    "missileDelayBaseMs" -> "300", "missileDelayPerCellMs" -> "50", "missilePoisonOdds" -> "4", "missilePoisonMs" -> "20000",
    "missilePoisonPower" -> "3", "lightningFleeRange" -> "2", "lightningFleeOdds" -> "3", "lightningReach" -> "6", "lightningLength" -> "8",
    "areaDelayMs" -> "200", "areaPoisonDelayMs" -> "600", "areaPoisonOdds" -> "4", "areaParalyzeOdds" -> "3", "areaPoisonMs" -> "60000",
    "areaPoisonPower" -> "3", "areaParalyzeMs" -> "5000", "gasParalyzeOdds" -> "20", "gasParalyzeMs" -> "5000",
    "spawnSearch" -> "9", "spawnMaxMinions" -> "15", "spawnDelayMs" -> "500",
    "reviveOdds" -> "3", "reviveMaxTimes" -> "3", "reviveDelayMinS" -> "4", "reviveDelayRandS" -> "20", "reviveCorpseExtraMs" -> "1000",
    "reviveRetryMs" -> "1000", "reviveExpFactor" -> "0.5",
    "zumaCheckMs" -> "1000", "zumaHpSteps" -> "5", "zumaBatchMin" -> "6", "zumaBatchRand" -> "6", "zumaMaxMinions" -> "30",
    "zumaSpawnRadius" -> "2", "zumaMinions" -> "祖玛卫士 祖玛雕像 祖玛弓箭手 楔蛾",
    "cowCheckMs" -> "30000", "cowBlockedMin" -> "5", "cowJumpRadius" -> "3", "cowRageSteps" -> "7", "cowRageFromLevel" -> "2",
    "rageReadyMs" -> "8000", "rageReadyHitMs" -> "10000", "rageCrazyMs" -> "8000", "rageCrazyHitMs" -> "500", "rageCrazyWalkMs" -> "400",
    // #1582 搬进来的：动作时长的兜底和最短、自爆范围、僵尸复活血上限减半（原写法 >> 1）
    "actionFallbackMs" -> "600", "struckMinMs" -> "200", "walkMinMs" -> "300", "digMinMs" -> "300", "explodeRange" -> "1", "reviveHpDiv" -> "2"
  )
  private val oldWorld = Map(
    "viewRange" -> "14", "corpseMs" -> "10000", "itemKeepMs" -> "600000", "dropSearchRadius" -> "3", "claimHoldMs" -> "6000",
    "engagedHoldMs" -> "3000", "engageMeleeReach" -> "3", "grudgeMs" -> "30000", "spawnBatch" -> "40", "spawnTries" -> "20",
    "spawnMinRadius" -> "3", "spawnThinkJitterMs" -> "2000", "randomSpotTries" -> "300", "freeCellRadius" -> "6",
    "petSearchRadius" -> "12", "reviveHpDiv" -> "3", "reviveMpDiv" -> "3", "goldDropBaseDiv" -> "2"
  )

  // ---------- 搬表前的原写法 ----------
  private val oldBonus: Vector[Double] = Vector(1, 1.2, 1.3, 1.4, 1.5, 1.6, 1.7, 1.8, 1.9, 2, 2.1, 2.2)
  private def oldShare(exp: Exp, levels: Vector[Int]): Option[Vector[Exp]] =
    val n   = levels.size
    val sum = levels.sum
    Option.when(n > 1 && sum > 0) {
      val total = math.round(exp.value * oldBonus.lift(n).getOrElse(oldBonus.last)).toDouble
      levels.map(lv => Exp(math.round(total / sum * lv)))
    }
  private def oldInCity(c: Cell): Boolean =
    val u = c.x + c.y
    val v = c.x - c.y
    u >= 860 && u <= 1000 && v >= 270 && v <= 418
  private def oldStanding(points: Int, brawler: Boolean): PkStanding =
    val level = points / 100
    if level >= 2 then PkStanding.Red else if brawler then PkStanding.Brawler else if level == 1 then PkStanding.Yellow else PkStanding.Clean
  private def oldOutfit(job: Job, sex: Sex): Map[EquipSlot, ItemName] =
    val (weapon, bracelet, ring) = job match
      case Job.Warrior => ("铁剑", "大手镯", "牛角戒指")
      case Job.Wizard  => ("乌木剑", "钢手镯", "六角戒指")
      case Job.Taoist  => ("乌木剑", "钢手镯", "玻璃戒指")
    val dress = if sex == Sex.Male then "布衣(男)" else "布衣(女)"
    Map(
      EquipSlot.Weapon -> weapon, EquipSlot.Dress -> dress, EquipSlot.Helmet -> "青铜头盔", EquipSlot.Necklace -> "金项链",
      EquipSlot.BraceletL -> bracelet, EquipSlot.BraceletR -> bracelet, EquipSlot.RingL -> ring, EquipSlot.RingR -> ring
    ).view.mapValues(ItemName(_)).toMap

  private def newbie(job: Job, sex: Sex): CharacterData = CharacterData.newbie(catalog, "新人", job, sex, UidSource.counter(1))

  def spec = suite("第 5 批：PK、社交、攻沙巴克、试炼房、怪物行为、世界、新角色带的东西进表（#1577）")(
    test("内置键值表的键和值和搬表前代码里写死的一样") {
      assertTrue(
        tsvValues(PkParams.File) == oldPk, PkParams.keyNames.toSet == oldPk.keySet,
        tsvValues(SocialParams.File) == oldSocial, SocialParams.keyNames.toSet == oldSocial.keySet,
        // #1580 加的诱惑宝宝、随机传送、许喝药几个键在 NamesParamsSpec 比对
        tsvValues(SiegeParams.File) -- Since1580 == oldSiege, SiegeParams.keyNames.toSet -- Since1580 == oldSiege.keySet,
        tsvValues(TrialRoomParams.File) -- Since1580 == oldRoom, TrialRoomParams.keyNames.toSet -- Since1580 == oldRoom.keySet,
        tsvValues(MonsterAiParams.File) == oldAi, MonsterAiParams.keyNames.toSet == oldAi.keySet,
        tsvValues(WorldParams.File) == oldWorld, WorldParams.keyNames.toSet == oldWorld.keySet,
        tsvValues(GrowthParams.File)("starterGold") == "300",
        tsvValues(SkillParams.File)("rushPushTwoLevel") == "3",
        Tables.check(Tables.builtin, catalog) == Nil
      )
    },
    test("规则读到的和搬表前一样：PK 身份、安全区、分经验、沙巴克城区和坐标、试炼房、各种时长") {
      val standings = for p <- 0 to 1200; b <- List(false, true) yield Pk.standing(p, b) == oldStanding(p, b)
      val shares = for
        n   <- 1 to 15
        exp <- List(0L, 1L, 77L, 1234L, 999_999L)
      yield GroupRules.share(Exp(exp), Vector.tabulate(n)(i => 10 + i * 3)) == oldShare(Exp(exp), Vector.tabulate(n)(i => 10 + i * 3))
      val city = for x <- 550 to 720; y <- 200 to 420 yield SiegeRules.inCity(Cell(x, y)) == oldInCity(Cell(x, y))
      assertTrue(
        standings.forall(identity), shares.forall(identity), city.forall(identity), city.size > 30_000,
        Pk.KillPoints == 100, Pk.DecayMs == 120_000L, Pk.FlagMs == 60_000L, Pk.ArrivalGraceMs == 3_000L, Pk.pointsFor(2) == 200,
        Pk.isRed(199) == false, Pk.isRed(200), SafeZone.Radius == 10, Pk.DefaultAttackMode == AttackMode.Peace,
        GroupRules.MaxMembers == 11, GroupRules.ShareRange == 12, (2 to 30).map(GroupRules.bonus) == (2 to 30).map(n => oldBonus.lift(n).getOrElse(oldBonus.last)),
        Claim.HoldMs == 6000L, Engaged.HoldMs == 3000L, Grudge.Ms == 30_000L,
        SiegeRules.GraceMs == 3000L, SiegeRules.AttackStart == Cell(675, 333), SiegeRules.DefendStart == Cell(12, 13),
        SiegeRules.PalaceHeart == Cell(12, 14), SiegeRules.Approach == List(Cell(669, 327), Cell(662, 320), Cell(647, 299), Cell(636, 280)),
        SiegeRules.Posts == List(Cell(662, 320), Cell(647, 299), Cell(636, 280)), SiegeRules.PostLeash == 12, SiegeRules.MarchReach == 6,
        SiegeRules.PalaceLeash == 40, SiegeRules.fallBack(Cell(662, 320)) == List(Cell(647, 299), Cell(636, 280)),
        TrialRules.Entry == Cell(11, 22), TrialRules.FoeAt == Cell(19, 14), TrialRules.LeaveMs == 30_000L, TrialRules.WarnMs == 60_000L,
        TrialRules.HoldGraceMs == 60_000L,
        World.ViewRange == 14, World.CorpseMs == 10_000L, World.ItemKeepMs == 600_000L, World.DropSearchRadius == 3,
        Roster.PetSearchRadius == 12, MonsterAi.PetLeash == 20, SpellRules.rushPushTwoLevel == 3,
        mir.social.Friends.Max == 50, mir.social.Whispers.MaxLength == 100
      )
    },
    test("新角色带的和搬表前一样：每个职业性别穿的、快捷栏的小红小蓝、300 金币、和平攻击") {
      val kits = for j <- Job.values.toList; s <- Sex.values.toList yield
        val d = newbie(j, s)
        (StarterKit.outfit(j, s) == oldOutfit(j, s)) && d.worn.view.mapValues(_.name).toMap == oldOutfit(j, s) &&
          d.belt.take(2).map(_.map(it => (it.name.value, it.count))) == Vector(Some(("金创药(小量)", 4)), Some(("魔法药(小量)", 2))) &&
          d.belt.drop(2).forall(_.isEmpty) && d.gold.value == 300 && d.attackMode == AttackMode.Peace
      assertTrue(kits.size == 6, kits.forall(identity))
    },
    test("祖玛教主召的小怪、地图的脚步声和搬表前一样") {
      val zuma = Tuning.current.monsterAi
      val feet = catalog.data.maps.map(m => (Tables.builtin.maps.footing(m.id) == Footing.Cave) == m.id.value.startsWith("D"))
      assertTrue(
        MonsterAiParams.zumaMinionNames(zuma) == Vector("祖玛卫士", "祖玛雕像", "祖玛弓箭手", "楔蛾").map(MonsterName(_)),
        feet.nonEmpty, feet.forall(identity), catalog.data.maps.exists(_.id.value.startsWith("D"))
      )
    },
    test("换表后规则立刻读新值，换回来复原") {
      val files = Seq[Map[String, String] => Map[String, String]](
        setKeysOn(_, PkParams.File, "killPoints" -> "50", "redLevel" -> "3", "safeRadius" -> "5", "defaultAttackMode" -> "全体"),
        setKeysOn(_, SocialParams.File, "groupMaxMembers" -> "5", "groupExpBonus" -> "1.1", "friendsMax" -> "20"),
        setKeysOn(_, SiegeParams.File, "attackStart" -> "670,330", "posts" -> "647,299"),
        setKeysOn(_, TrialRoomParams.File, "entry" -> "12,22", "holdExtraMs" -> "10000"),
        setKeysOn(_, MonsterAiParams.File, "petLeash" -> "15", "zumaMinions" -> "楔蛾"),
        setKeysOn(_, WorldParams.File, "viewRange" -> "12", "claimHoldMs" -> "5000"),
        setKeysOn(_, GrowthParams.File, "starterGold" -> "1000"),
        f => f.updated(StarterKitTable.File, f(StarterKitTable.File).replace("战士\t*\t武器\t铁剑", "战士\t*\t武器\t短剑")),
        f => f.updated(MapTable.File, f(MapTable.File).split("\n", -1).map(l => if l.startsWith("0\t") then l.split("\t", -1).updated(8, "洞穴").mkString("\t") else l).mkString("\n"))
      ).foldLeft(good)((f, e) => e(f))
      val edited = Tables.decode(files).fold(e => throw new AssertionError(e.mkString("；")), identity)
      def snapshot = (
        (Pk.KillPoints, Pk.isRed(250), SafeZone.Radius, Pk.DefaultAttackMode, GroupRules.MaxMembers, GroupRules.bonus(5)),
        (mir.social.Friends.Max, SiegeRules.AttackStart, SiegeRules.Posts, TrialRules.Entry, TrialRules.HoldGraceMs),
        (MonsterAi.PetLeash, MonsterAiParams.zumaMinionNames(Tuning.current.monsterAi), World.ViewRange, Claim.HoldMs),
        (StarterKit.gold, StarterKit.outfit(Job.Warrior, Sex.Male)(EquipSlot.Weapon), Tuning.current.maps.footing(mir.core.MapId("0")))
      )
      val before = snapshot
      val during = Tuning.withTables(edited)(snapshot)
      val made   = Tuning.withTables(edited)(newbie(Job.Warrior, Sex.Female))
      assertTrue(
        Tables.check(edited, catalog) == Nil,
        before._1 == (100, true, 10, AttackMode.Peace, 11, 1.6),
        during._1 == (50, false, 5, AttackMode.All, 5, 1.1),
        during._2 == (20, Cell(670, 330), List(Cell(647, 299)), Cell(12, 22), 40_000L),
        during._3 == (15, Vector(MonsterName("楔蛾")), 12, 5000L),
        during._4 == (1000, ItemName("短剑"), Footing.Cave), before._4._3 == Footing.Ground,
        made.gold.value == 1000, made.attackMode == AttackMode.All, made.worn.get(EquipSlot.Weapon).map(_.name) == Some(ItemName("短剑")),
        snapshot == before
      )
    },
    test("坏表整份不要；表里写的名字对不上游戏数据也不要") {
      val postOff  = errs(setKeys(SiegeParams.File, "posts" -> "1,1"))
      val uBackward = errs(setKeys(SiegeParams.File, "cityUFrom" -> "1001"))
      val badCell  = errs(setKeys(TrialRoomParams.File, "entry" -> "11, 22"))
      val badMode  = errs(setKeys(PkParams.File, "defaultAttackMode" -> "红名"))
      val noBonus  = errs(setKeys(SocialParams.File, "groupExpBonus" -> ""))
      val dupZuma  = errs(setKeys(MonsterAiParams.File, "zumaMinions" -> "楔蛾 楔蛾"))
      val twoSword = errs(append(StarterKitTable.File, "*\t*\t武器\t短剑\t"))
      val bigBelt  = errs(append(StarterKitTable.File, (1 to 5).map(_ => "*\t*\t快捷栏\t金创药(小量)\t1").mkString("\n")))
      val wornCnt  = errs(good.updated(StarterKitTable.File, good(StarterKitTable.File).replace("*\t*\t头盔\t青铜头盔\t", "*\t*\t头盔\t青铜头盔\t2")))
      val badFoot  = errs(good.updated(MapTable.File, good(MapTable.File).split("\n", -1).map(l => if l.startsWith("0\t") then l.split("\t", -1).updated(8, "沙地").mkString("\t") else l).mkString("\n")))
      val noMon    = checkErrs(setKeys(MonsterAiParams.File, "zumaMinions" -> "祖玛卫士 不存在的怪"))
      val noItem   = checkErrs(append(StarterKitTable.File, "道士\t*\t腰带\t不存在的腰带\t"))
      val wrongPos = checkErrs(good.updated(StarterKitTable.File, good(StarterKitTable.File).replace("*\t*\t项链\t金项链", "*\t*\t项链\t青铜头盔").replace("*\t*\t头盔\t青铜头盔", "*\t*\t头盔\t金项链")))
      val dressSex = checkErrs(good.updated(StarterKitTable.File, good(StarterKitTable.File).replace("*\t女\t衣服\t布衣(女)", "*\t女\t衣服\t布衣(男)")))
      val beltSword = checkErrs(append(StarterKitTable.File, "*\t*\t快捷栏\t铁剑\t1"))
      val outside  = checkErrs(setKeys(SiegeParams.File, "defendStart" -> "9999,13"))
      val roomOut  = checkErrs(setKeys(TrialRoomParams.File, "foeAt" -> "999,14"))
      assertTrue(
        postOff.exists(_.contains("岗位 1,1 不在路点")), uBackward.exists(_.contains("cityUFrom")), badCell.exists(_.contains("不是坐标")),
        badMode.exists(_.contains("「红名」要是 全体、和平、编组、善恶 之一")), noBonus.exists(_.contains("至少要写 1 个")),
        dupZuma.exists(_.contains("楔蛾 写了不止一次")), twoSword.exists(_.contains("「武器」写了 2 件")), bigBelt.exists(_.contains("快捷栏写了 7 格")),
        wornCnt.exists(_.contains("数量空着")), badFoot.exists(_.contains("「沙地」")),
        noMon.exists(_.contains("「不存在的怪」")), noItem.exists(_.contains("没有物品「不存在的腰带」")),
        wrongPos.exists(_.contains("穿不到「项链」上")), wrongPos.exists(_.contains("穿不到「头盔」上")),
        dressSex.exists(_.contains("「布衣(男)」 女的穿不了")), beltSword.exists(_.contains("不能放快捷栏")),
        outside.exists(_.contains("defendStart 9999,13 超出地图")), roomOut.exists(_.contains("foeAt 999,14 超出试炼房"))
      )
    }
  )
