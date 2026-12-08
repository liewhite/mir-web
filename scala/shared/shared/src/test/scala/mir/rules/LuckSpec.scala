package mir.rules

import mir.core.*
import mir.data.*
import mir.model.*
import mir.testkit.TestFiles
import zio.test.*

/** 幸运（#1320）：魔法道术吃幸运、祝福油（照原版 GetAttackPower、WeaptonMakeLuck，概率按用户 11-26 定稍微放宽）。 */
object LuckSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  private def item(n: String) = catalog.item(ItemName(n)).get
  private def sword(bonus: Option[ItemBonus] = None) = ItemInstance.fresh(ItemUid(1L), item("铁剑")).copy(bonus = bonus)

  def spec = suite("幸运（#1320）")(
    test("luckyPower：幸运触发打出最大值、诅咒触发打出最小值，幸运 0 不多抽随机数") {
      // Rng.sequence：第一个数定区间里的值，第二个数是幸运判定（0 = 触发）
      assertTrue(
        Rules.luckyPower(10, 5, 0)(using Rng.sequence(2)) == 12,
        Rules.luckyPower(10, 5, 3)(using Rng.sequence(2, 0)) == 15,
        Rules.luckyPower(10, 5, 3)(using Rng.sequence(2, 1)) == 12,
        Rules.luckyPower(10, 5, -3)(using Rng.sequence(2, 0)) == 10,
        Rules.meleePower(Span(4, 9), 9)(using Rng.sequence(1, 0)) == 9
      )
    },
    test("无极真气吃幸运（#1797，GxxM2 AbilityUp）：幸运触发取道术上限、诅咒触发取下限，区间多一格封顶在上限") {
      val sc = Span(10, 20)
      // 3 级 100%：GetAttackPower(10, 10 + 1) = 10 + Random(12)，再封顶 20
      def amt(luck: Int, draws: Int*) = SpellRules.ultEnhancerAmount(3, sc, luck)(using Rng.sequence(draws*))
      assertTrue(
        amt(0, 4) == 14, amt(0, 11) == 20,
        amt(3, 4, 0) == 20, amt(3, 4, 1) == 14,
        amt(-3, 9, 0) == 10, amt(-3, 9, 1) == 19,
        SpellRules.ultEnhancerAmount(3, sc, 9)(using Rng.lowest) == 20,
        SpellRules.ultEnhancerAmount(0, sc, 9)(using Rng.lowest) == 20 * SpellRules.ultEnhancerPct(0) / 100,
        SpellRules.ultEnhancerAmount(3, Span(7, 7), 0)(using Rng.highest) == 7
      )
    },
    test("攻击魔法、灵魂火符、治愈术吃幸运：幸运 9 时次次是上限") {
      val fire = catalog.skill(SkillId(1)).get
      val soul = catalog.skill(SkillId(13)).get
      val heal = catalog.skill(SkillId(2)).get
      val mc   = Span(3, 9)
      val sc   = Span(5, 12)
      // 幸运 9：1/1 触发；把每个随机数都取 0 也得到上限
      def maxOf(f: Rng => Int) = f(Rng.highest)
      assertTrue(
        SpellRules.mcDamage(fire, 3, mc, 9)(using Rng.lowest) == SpellRules.mcDamage(fire, 3, mc, 0)(using Rng.sequence(0, 0, mc.hi - mc.lo + 1)),
        SpellRules.scDamage(soul, 3, sc, 9)(using Rng.lowest) == SpellRules.scDamage(soul, 3, sc, 0)(using Rng.sequence(0, 0, sc.hi - sc.lo + 1)),
        SpellRules.heal(heal, 3, sc, 9)(using Rng.lowest) == SpellRules.heal(heal, 3, sc, 0)(using Rng.sequence(0, 0, (sc.hi - sc.lo) * 2 + 1)),
        SpellRules.mcDamage(fire, 3, mc, 9)(using Rng.lowest) > SpellRules.mcDamage(fire, 3, mc, 0)(using Rng.lowest),
        maxOf(r => SpellRules.mcDamage(fire, 3, mc, 0)(using r)) >= SpellRules.mcDamage(fire, 3, mc, 9)(using Rng.lowest)
      )
    },
    test("祝福油机会：0→1 必成，1→3 是 1/2，3→4 是 1/(5×max(1,k))、往上每级再多 2.5×k，9 封顶（#1472）") {
      val k = BlessOil.steps(item("裁决之杖"))
      def oneIn(luck: Int, k: Int) = BlessOil.odds(luck, k).map(_.oneIn)
      assertTrue(
        oneIn(0, 6).contains(1.0),
        oneIn(1, 0).contains(2.0),
        oneIn(2, 6).contains(2.0),
        oneIn(3, 0).contains(5.0),
        oneIn(4, 1).contains(7.5),
        oneIn(6, 6).contains(75.0),
        oneIn(8, 0).contains(17.5),
        oneIn(8, 2).contains(35.0),
        BlessOil.odds(9, 0).isEmpty,
        k == math.abs(item("裁决之杖").effects.dc.hi - item("裁决之杖").effects.dc.lo) / 5
      )
    },
    test("祝福油结果：加幸运、先抵诅咒、被诅咒先扣幸运，诅咒最多 10") {
      val d = item("铁剑")
      def use(b: Option[ItemBonus], rolls: Int*) = BlessOil(sword(b), d)(using Rng.sequence(rolls*))
      def blessed(b: ItemBonus) = BlessOil.Outcome.Blessed(sword(Some(b)))
      def cursed(b: ItemBonus)  = BlessOil.Outcome.Cursed(sword(Some(b)))
      assertTrue(
        use(None, 1) == blessed(ItemBonus(luck = 1)),                              // 没被诅咒，0→1 必成
        use(Some(ItemBonus(dc = 2, luck = 1)), 1, 0) == blessed(ItemBonus(dc = 2, luck = 2)),
        use(Some(ItemBonus(luck = 1)), 1, 1) == BlessOil.Outcome.NoEffect,
        use(Some(ItemBonus(curse = 2)), 1) == blessed(ItemBonus(curse = 1)), // 先去诅咒
        use(Some(ItemBonus(luck = 3)), 0) == cursed(ItemBonus(luck = 2)),     // 被诅咒先扣幸运
        use(None, 0) == cursed(ItemBonus(curse = 1)),
        use(Some(ItemBonus(curse = 10)), 0) == cursed(ItemBonus(curse = 10)),
        use(Some(ItemBonus(luck = 8)), 1, 1) == blessed(ItemBonus(luck = 9)), // 8→9 是 17.5×k 次里中 1 次（掷 2 次的数，0、1 算中）
        use(Some(ItemBonus(luck = 8)), 1, 2) == BlessOil.Outcome.NoEffect,
        use(Some(ItemBonus(luck = 9)), 1) == BlessOil.Outcome.NoEffect,
        use(Some(ItemBonus(luck = 1)), 0) == BlessOil.Outcome.Cursed(sword(None))  // 扣光了不留空附加
      )
    },
    test("武器上祝福来的幸运、诅咒计入人物幸运") {
      val d = item("铁剑")
      val e = ItemEffects.of(d, Some(ItemBonus(luck = 3, curse = 1)))
      val s = Rules.computeStats(Job.Warrior, 10, List(e), PassiveSkills(None, None, None))
      assertTrue(e.luck == ItemEffects.of(d).luck + 3, e.curse == ItemEffects.of(d).curse + 1, s.luck == e.luck - e.curse)
    },
    test("祝福油归为可用的卷轴；旧存档里的武器附加没有幸运字段也能读") {
      val old = """{"Weapon":{"dc":2,"mc":0,"sc":0,"hit":0,"attackSpeed":0,"strength":1}}"""
      assertTrue(
        item("祝福油").kind == ItemKind.Scroll(ScrollEffect.Bless),
        zio.json.DecoderOps(old).fromJson[ItemBonus] == Right(ItemBonus(dc = 2, strength = 1))
      )
    }
  )
