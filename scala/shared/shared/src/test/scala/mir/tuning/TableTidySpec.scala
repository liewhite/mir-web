package mir.tuning

import mir.data.Catalog
import mir.model.{Skill, SkillUse}
import mir.rules.{Pace, SkillCost}
import mir.testkit.TestFiles
import zio.test.*

/**
 * 配表收尾④：表结构整理（#1584）。不改数值，只改表的组织：
 *  - 表登记在 Tables.Registry（加一张表不用改好几处）；键值表的跨键约束用 constraint / ascending 声明；
 *  - 各键值表之间没有重名的键；同一玩法的数在同一张表（原 rates.tsv 里的按玩法搬走）；单位写在键名上；
 *  - 冲撞一格、被推后退一格写成跑、走时长的几分之一（跟着跑走快慢变）；极品表的部位名带原版类型号；删了攻沙城区没用上的 4 个键。
 * 数值逐点一样的对照在各表原有的「内置表的键和值和搬表前一样」用例里（搬走、改名的键按新名字比原来的数），这里查结构。
 */
object TableTidySpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  private val good = Builtin.files
  private def errs(files: Map[String, String]): List[String] = Tables.decode(files).left.getOrElse(Nil)

  private def setKeys(file: String, kv: (String, String)*): Map[String, String] =
    good.updated(file, good(file).split("\n", -1).map { line =>
      val cells = line.split("\t", -1)
      kv.find((k, _) => cells.head == k).fold(line)((k, v) => (Array(k, v) ++ cells.drop(2)).mkString("\t"))
    }.mkString("\n"))

  private def keyValueTables: List[KeyValueSchema] = Tables.Registry.collect { case k: KeyValueSchema => k }

  def spec = suite("配表收尾④：表结构整理（#1584）")(
    test("登记表正好是 tables/ 下的文件，文件名不重；内置表解得开、对得上游戏数据") {
      assertTrue(
        Tables.FileNames == good.keySet,
        Tables.Registry.map(_.File).distinct.size == Tables.Registry.size,
        Tables.check(Tables.builtin, catalog) == Nil
      )
    },
    test("键值表之间没有重名的键（诱惑宝宝许不许带 tamedPets 两处各管各的地方，意思一样，不算）") {
      val owners = keyValueTables.flatMap(t => t.keyNames.map(_ -> t.File)).groupMap(_._1)(_._2)
      val dup    = owners.filter((k, fs) => fs.size > 1 && k != "tamedPets")
      assertTrue(dup.isEmpty, owners("tamedPets").toSet == Set(SiegeParams.File, TrialRoomParams.File))
    },
    test("原在 rates.tsv、按玩法搬走的键：写回 rates.tsv 不认，删掉新表里那一行报缺键") {
      val stale = errs(good.updated(GlobalRates.File, good(GlobalRates.File) + "siegeDurationMs\t1800000\t\t\n"))
      val gone  = errs(good.updated(EconomyParams.File, good(EconomyParams.File).split("\n").filterNot(_.startsWith("mineOdds\t")).mkString("\n")))
      assertTrue(stale == List("rates.tsv：不认识的键「siegeDurationMs」"), gone == List("economy.tsv：缺键 mineOdds"))
    },
    test("单位写在键名上：economy.tsv 千分之一点的键以 Milli 结尾，点数以 Points 结尾") {
      val names = EconomyParams.keyNames
      assertTrue(
        names.filter(_.endsWith("Milli")).toSet == Set("mineWearRollMilli", "mineWearBaseMilli", "minePurityRollMilli", "minePurityBaseMilli", "minePurityBonusRollMilli"),
        names.filter(_.endsWith("Points")).toSet ==
          Set("repairOilMaxPoints", "refineMaxPoints", "refineCutPoints", "refineRiskCutPoints", "refineGain1Points",
            "refineGain2Points", "refineGain3Points", "upgradeDuraCapPoints"),
        CombatParams.keyNames.contains("weaponWearPerHitMilli")
      )
    },
    test("冲撞一格、被推后退一格跟着跑、走的时长变（内置仍是 300 毫秒）") {
      val slower = Tables.decode(setKeys(PaceParams.File, "runMs" -> "800", "walkMs" -> "900")).toOption.get
      val during = Tuning.withTables(slower)((Pace.RushStepMs, Pace.BackstepMs))
      assertTrue((Pace.RushStepMs, Pace.BackstepMs) == (300, 300), during == (400, 450))
    },
    test("跨键约束声明式：多条不对时一次列全，报出实际的数") {
      val both = errs(setKeys(BotParams.File, "rushMinDist" -> "5") ++
        Map(EconomyParams.File -> setKeys(EconomyParams.File, "refineGain2At" -> "9")(EconomyParams.File)))
      assertTrue(
        both.contains("bot-tactics.tsv：要 rushMinDist ≤ rushMaxDist（现在是 5、3）"),
        both.contains("economy.tsv：要 refineGain1At ≤ refineGain2At ≤ refineGain3At（现在是 1、9、8）")
      )
    },
    test("传送菜单要先解好地图表：地图表坏了只报地图表的错") {
      val broken = errs(good.updated(MapTable.File, "键\t值\n"))
      assertTrue(broken.nonEmpty, broken.forall(_.startsWith(MapTable.File)))
    },
    test("极品表的部位名带原版类型号，每种类型只归一个部位，和原来代码里的分法一样") {
      import RandomUpgradeTable.Part
      val old: Map[Int, Part] = Map(5 -> Part.Weapon, 6 -> Part.Weapon, 10 -> Part.Dress, 11 -> Part.Dress, 19 -> Part.Necklace19,
        20 -> Part.Necklace, 21 -> Part.Necklace, 24 -> Part.Necklace, 26 -> Part.Bracelet, 22 -> Part.Ring, 23 -> Part.Ring23, 15 -> Part.Helmet)
      assertTrue(
        (0 to 255).forall(m => Part.ofMode(m) == old.get(m)),
        Part.values.map(_.label).toList == List("武器(5,6)", "衣服(10,11)", "项链(19)", "项链(20,21,24)", "手镯(26)", "戒指(22)", "戒指(23)", "头盔(15)")
      )
    },
    test("技能冷却按技能查表：烈火、冲撞照 skills.tsv，被动和开关没有，魔法按数据表间隔（至少一个施法间隔）") {
      val defs = Skill.values.toList.flatMap(s => catalog.skill(s.id).map(s -> _))
      val edited = Tables.decode(setKeys(SkillParams.File, "fireCooldownMs" -> "7000", "rushCooldownMs" -> "2000")).toOption.get
      def cd(s: Skill) = defs.find(_._1 == s).flatMap((k, d) => SkillCost.cooldownMs(k, d))
      assertTrue(
        cd(Skill.FireSword) == Some(10_000), cd(Skill.Rush) == Some(3000),
        Tuning.withTables(edited)((cd(Skill.FireSword), cd(Skill.Rush))) == (Some(7000), Some(2000)),
        defs.filter((s, _) => s.use == SkillUse.Passive || s.use == SkillUse.Toggle).forall((s, d) => SkillCost.cooldownMs(s, d).isEmpty),
        defs.filter(_._1.use == SkillUse.Spell).forall((s, d) => SkillCost.cooldownMs(s, d) == Option.when(d.delay > 0)(math.max(Pace.SpellIntervalMs, d.delay)))
      )
    }
  )
