package mir.tuning

import mir.data.{Catalog, ItemKind, MerchantService}
import mir.model.Capacity
import mir.rules.{AutoRules, Durability, SpellRules, SwordRules, TradeRules, WeaponRefine}
import mir.testkit.TestFiles
import mir.world.MonsterAi
import zio.test.*

/**
 * 配表收尾②（#1582）：写死检查扩大到 auto、data、model、social、siege、terrain 后搬进表的数。
 * 内置表的值和搬表前代码里写的一样；改了写法的地方（移位改除法、铁匠铺名单、捆装个数）和原写法逐点一样；换表后马上读新值；坏表整份不要。
 * auto.tsv 新键在 BotAutoParamsSpec、monster-ai.tsv 新键在 WorldSocialParamsSpec、skills.tsv 新键在 SkillCombatParamsSpec、
 * economy.tsv 的数在 PaceEconomyParamsSpec 的「内置键值表」里一起比对。
 */
object LeftoverParamsSpec extends ZIOSpecDefault:
  private val good = Builtin.files
  private def errs(files: Map[String, String]): List[String] = Tables.decode(files).left.getOrElse(Nil)
  private lazy val catalog: Catalog = Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  private def setKeys(file: String, kv: (String, String)*): Map[String, String] =
    good.updated(file, good(file).split("\n", -1).map { line =>
      val cells = line.split("\t", -1)
      kv.find((k, _) => cells.head == k).fold(line)((k, v) => (Array(k, v) ++ cells.drop(2)).mkString("\t"))
    }.mkString("\n"))

  /** 搬表前 MerchantDef.refinesWeapons 的写法（收购种类全在 5、6、43 里的商店） */
  private def oldSmith(m: mir.data.MerchantDef): Boolean = m.service match
    case MerchantService.WeaponUpgrade => true
    case MerchantService.Shop          => m.itemModes.nonEmpty && m.itemModes.forall(Set(5, 6, 43).contains)
    case _                             => false

  def spec = suite("配表收尾②：扩大检查范围后搬进表的数（#1582）")(
    test("规则读到的数和搬表前代码里写的一样") {
      val ai = Tuning.current.monsterAi
      val ec = Tuning.current.economy
      assertTrue(
        (MonsterAi.ActionFallbackMs, MonsterAi.StruckMinMs, MonsterAi.WalkMinMs, ai(MonsterAiParams.digMinMs)) == (600, 200, 300, 300),
        ai(MonsterAiParams.explodeRange) == 1, ai(MonsterAiParams.reviveHpDiv) == 2,
        (SpellRules.FlyMsPerCell, SpellRules.StrikeDelayMs, SpellRules.BurstDelayMs) == (80, 100, 200),
        (0 to 20).forall(d => SpellRules.flyMs(d) == 80 * d),
        Tuning.current.skills(SkillParams.fireWallMcDiv) == 2,
        SwordRules.WideHitTurns == Vector(1, 2, 6, 7, 3, 5, 4),
        TradeRules.OpenRange == 1, Durability.WeaponWearPerHit == 1,
        ec(EconomyParams.refineShopModes) == Set(5, 6, 43), ec(EconomyParams.refineCutFloorDiv) == 2,
        (AutoRules.LootRadius, AutoRules.FightBackRange, AutoRules.ManualQuietMs) == (6, 3, 1000),
        Capacity.characters == 2
      )
    },
    test("移位改成除法：非负数逐点一样（火墙时长、僵尸复活血上限、武器升级失败持久）") {
      val divs = List(
        Tuning.current.skills(SkillParams.fireWallMcDiv),
        Tuning.current.monsterAi(MonsterAiParams.reviveHpDiv),
        Tuning.current.economy(EconomyParams.refineCutFloorDiv)
      )
      assertTrue(divs.forall(d => (0 to 200_000).forall(x => (x >> 1) == x / d)))
    },
    test("会升级武器的 NPC 和搬表前一样（全部商人逐个比）") {
      val ms = catalog.data.merchants
      assertTrue(ms.nonEmpty, ms.forall(m => WeaponRefine.offeredBy(m) == oldSmith(m)), ms.exists(WeaponRefine.offeredBy))
    },
    test("捆装拆几个写在物品表类别里，每种都和搬表前一样是 6 个") {
      val bundles = Tuning.current.items.all.collect { case d if d.kind.isInstanceOf[ItemKind.Bundle] => d.kind.asInstanceOf[ItemKind.Bundle] }
      assertTrue(bundles.size == 14, bundles.forall(_.count == 6))
    },
    test("换表后规则立刻读新值，换回来复原") {
      val edited = Tables.decode(
        setKeys(SkillParams.File, "wideHitTurns" -> "7 1 2", "flyMsPerCell" -> "50") ++
          Map(EconomyParams.File -> setKeys(EconomyParams.File, "tradeOpenRange" -> "2", "refineShopModes" -> "5 6")(EconomyParams.File)) ++
          Map(AutoParams.File -> setKeys(AutoParams.File, "lootRadius" -> "4")(AutoParams.File)) ++
          Map(MonsterAiParams.File -> setKeys(MonsterAiParams.File, "struckMinMs" -> "150")(MonsterAiParams.File)) ++
          Map(CombatParams.File -> setKeys(CombatParams.File, "weaponWearPerHitMilli" -> "2")(CombatParams.File))
      ).fold(e => throw new AssertionError(e.mkString("\n")), identity)
      def snapshot = (SwordRules.WideHitTurns, SpellRules.flyMs(3), TradeRules.OpenRange, Tuning.current.economy(EconomyParams.refineShopModes),
        AutoRules.LootRadius, MonsterAi.StruckMinMs, Durability.WeaponWearPerHit)
      val before = snapshot
      val during = Tuning.withTables(edited)(snapshot)
      assertTrue(
        before == (Vector(1, 2, 6, 7, 3, 5, 4), 240, 1, Set(5, 6, 43), 6, 200, 1),
        during == (Vector(7, 1, 2), 150, 2, Set(5, 6), 4, 150, 2),
        snapshot == before
      )
    },
    test("坏表整份不要：方向重复或超范围、除数为 0、铁匠铺名单空、捆装没写个数、怪物表换目标空着") {
      val dupTurn  = errs(setKeys(SkillParams.File, "wideHitTurns" -> "1 1"))
      val zeroTurn = errs(setKeys(SkillParams.File, "wideHitTurns" -> "0 1"))
      val zeroDiv  = errs(setKeys(MonsterAiParams.File, "reviveHpDiv" -> "0"))
      val noShop   = errs(setKeys(EconomyParams.File, "refineShopModes" -> ""))
      val noCount  = errs(good.updated(ItemTable.File, good(ItemTable.File).replace("捆装 金创药(小量) 6个", "捆装 金创药(小量)")))
      val cols     = good(MonsterTable.File).split("\n").find(_.startsWith("怪名\t")).get.split("\t", -1)
      val rt       = cols.indexOf("换目标")
      val noRetarget = errs(good.updated(MonsterTable.File, good(MonsterTable.File).split("\n", -1).map { l =>
        if l.startsWith("鸡\t") then l.split("\t", -1).updated(rt, "").mkString("\t") else l
      }.mkString("\n")))
      assertTrue(
        dupTurn.exists(_.contains("写了不止一次")),
        zeroTurn.exists(_.contains("skills.tsv")),
        zeroDiv.exists(_.contains("monster-ai.tsv")),
        noShop.exists(_.contains("至少要写 1 个")),
        noCount.exists(_.contains("items.tsv")),
        rt > 0, noRetarget.exists(e => e.contains("monsters.tsv") && e.contains("换目标"))
      )
    }
  )
