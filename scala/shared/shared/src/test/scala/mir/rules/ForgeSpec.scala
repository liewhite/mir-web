package mir.rules

import mir.core.*
import mir.data.*
import mir.model.*
import mir.testkit.TestFiles
import mir.tuning.{Builtin, ForgeTable, Tables, Tuning, UpgradeStat}
import zio.test.*

/** 挖矿（#1286，照原版 ObjPlay.pas MakeMine）和铁匠强化装备（#1661）的规则。 */
object ForgeSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  private def item(n: String) = catalog.item(ItemName(n)).get
  private var uid             = 0L
  private def inst(n: String, dura: Option[Int] = None): ItemInstance =
    uid += 1
    val it = ItemInstance.fresh(ItemUid(uid), item(n))
    dura.fold(it)(d => it.copy(dura = d))
  private def ore(purity: Int) = inst("黑铁矿石", Some(purity))

  private def near(a: Double, b: Double) = math.abs(a - b) < 1e-9

  /** 带这些附加的一件 */
  private def plus(n: String, b: ItemBonus): ItemInstance = inst(n).copy(bonus = Some(b))

  private def quote(target: ItemInstance, s: UpgradeStat, bag: Vector[ItemInstance] = Vector.empty) = Forge.quote(target, s, bag, catalog.item)

  def spec = suite("挖矿、铁匠强化（#1286、#1661）")(
    test("会强化的 NPC：沙巴克铁匠和各城只收武器矿石的铁匠铺、武器店，杂货店、仓库不算") {
      val smiths = catalog.data.merchants.filter(Forge.offeredBy).map(_.name).toSet
      assertTrue(
        Set("沙巴克铁匠", "封魔铁匠", "铁匠铺老板", "武器店老板", "卫家店").subsetOf(smiths),
        !smiths.exists(n => n.contains("杂货") || n.contains("仓库") || n.contains("保管"))
      )
    },
    test("满额成功率、金币按 forge.tsv 指数变，需要的首饰点数线性变：只看要强化的这一项已有的附加，别的项、物品表本身的属性不算") {
      val sword = inst("炼狱")
      val dc3   = plus("炼狱", ItemBonus(dc = 3, mc = 7, luck = 2))
      val dc5   = plus("炼狱", ItemBonus(dc = 5))
      assertTrue(
        // 没有首饰：成功率 0
        quote(sword, UpgradeStat.Dc) == Forge.Quote(UpgradeStat.Dc, 0, Vector.empty, 100000, 9000, 8, 0),
        // 90% × 0.75^3 = 37.97%，需要 8 + 3 × 3 点，金币 10 万 × 2^3
        quote(dc3, UpgradeStat.Dc).full == 3796, quote(dc3, UpgradeStat.Dc).need == 17, quote(dc3, UpgradeStat.Dc).gold == 800000,
        quote(dc3, UpgradeStat.Dc).over == 3,
        // 90% × 0.75^5 = 21.357% → 向下取整到万分之 2135
        quote(dc5, UpgradeStat.Dc).full == 2135, quote(dc5, UpgradeStat.Dc).need == 23, quote(dc5, UpgradeStat.Dc).gold == 3200000,
        // 幸运：50% × 0.5^2，需要 1 + 1 × 2，10 万 × 2^2
        quote(dc3, UpgradeStat.Luck).full == 1250, quote(dc3, UpgradeStat.Luck).need == 3, quote(dc3, UpgradeStat.Luck).gold == 400000,
        quote(dc3, UpgradeStat.Ac).full == 8500, quote(dc3, UpgradeStat.Ac).need == 5,
        Forge.shownPct(1728) == "17.28%", Forge.shownPct(8000) == "80%", Forge.shownPct(622) == "6.22%", Forge.shownPct(1250) == "12.5%"
      )
    },
    test("金币（用户 12-04 17:17 定）：10 万，每多 1 点翻倍，已 +10 再强化 10240 万；超过 21 亿按 21 亿算（等于强化不起），不会溢出成负数") {
      def gold(n: Int) = quote(plus("炼狱", ItemBonus(dc = n)), UpgradeStat.Dc).gold
      assertTrue(
        gold(0) == 100_000, gold(9) == 51_200_000, gold(10) == 102_400_000,
        gold(14) == 1_638_400_000, gold(15) == Int.MaxValue, gold(30) == Int.MaxValue,
        Forge.refusal(item("炼狱"), quote(plus("炼狱", ItemBonus(dc = 15)), UpgradeStat.Dc, Vector(inst("力量戒指"))).copy(chance = 1), Int.MaxValue - 1).exists(_.contains("金币不够"))
      )
    },
    test("首饰：只从包裹拿项链、手镯、戒指里这项最高的 3 件（取上限、含极品，0 的不拿，不拿要强化的那件）；成功率 = 满额 × min(1, 首饰点数 ÷ 需要点数)") {
      val sword = plus("炼狱", ItemBonus(dc = 3))
      val ring  = inst("力量戒指")   // 攻击 0-6
      val neck  = inst("绿色项链")   // 攻击 2-5
      val knight = inst("骑士手镯")  // 攻击 2-2
      val death  = inst("死神手套")  // 攻击 1-2
      val mind   = inst("心灵手镯")  // 只有道术
      val bag   = Vector(inst("骷髅头盔"), inst("炼狱"), mind, knight, ring, death, neck)
      val q     = quote(sword, UpgradeStat.Dc, bag)
      val big   = quote(sword, UpgradeStat.Dc, Vector(plus("力量戒指", ItemBonus(dc = 20)), neck))
      val fresh = quote(inst("炼狱"), UpgradeStat.Dc, bag)
      val self  = quote(ring, UpgradeStat.Dc, Vector(ring, neck))
      assertTrue(
        q.jewels.map(_.item) == Vector(ring, neck, knight), q.jewels.map(_.points) == Vector(6, 5, 2), q.jewelPoints == 13,
        // 37.96% × 13 / 17 = 29.03% → 2902
        q.chance == 2902,
        // 点数超过需要的按满额
        big.jewelPoints == 31, big.chance == 3796,
        fresh.chance == 9000,
        self.jewels.map(_.item) == Vector(neck),
        quote(sword, UpgradeStat.Sc, bag).jewels.map(_.item) == Vector(mind)
      )
    },
    test("不能强化的原因：不是武器（用户 12-04 20:37 定只强化武器）、没有这项的首饰、钱不够、成功率已经是 0") {
      val sword = inst("炼狱")
      val q     = quote(sword, UpgradeStat.Dc, Vector(inst("力量戒指")))
      assertTrue(
        Forge.refusal(item("炼狱"), q, 100000).isEmpty,
        Forge.refusal(item("炼狱"), q, 99999).exists(_.contains("金币不够")),
        Forge.refusal(item("炼狱"), quote(sword, UpgradeStat.Dc), 100000).exists(_.contains("包裹里没有带攻击")),
        Forge.refusal(item("黑铁矿石"), q, 100000).exists(_.contains("不能强化")),
        Forge.refusal(item("骷髅头盔"), q, 100000).exists(_.contains("不能强化")),
        Forge.refusal(item("力量戒指"), q, 100000).exists(_.contains("不能强化")),
        Forge.refusal(item("荣誉勋章11号"), q, 100000).exists(_.contains("不能强化")),
        Forge.refusal(item("炼狱"), q.copy(chance = 0), 100000).exists(_.contains("到头"))
      )
    },
    test("掷成败：掷出小于成功率（万分之）就这项 +1，其余附加不变；否则装备原样") {
      val sword = plus("炼狱", ItemBonus(dc = 3, luck = 1))
      val q     = quote(sword, UpgradeStat.Dc, Vector(inst("力量戒指")))
      val helm  = inst("骷髅头盔")
      val hit   = Forge.attempt(sword, q)(using Rng.sequence(q.chance - 1))
      val miss  = Forge.attempt(sword, q)(using Rng.sequence(q.chance))
      val fresh = Forge.attempt(helm, quote(helm, UpgradeStat.Ac, Vector(inst("阎罗手套"))))(using Rng.sequence(0))
      val odds  = Odds.chance()(rng => Forge.attempt(sword, q)(using rng).isDefined).get
      assertTrue(
        q.chance > 0,
        hit.flatMap(_.bonus) == Some(ItemBonus(dc = 4, luck = 1)), hit.map(_.uid) == Some(sword.uid),
        miss.isEmpty,
        fresh.flatMap(_.bonus) == Some(ItemBonus(ac = 1)),
        near(odds, q.chance / 10000.0),
        RandomUpgrade.shownName(hit.get) == "炼狱(极品+6)"
      )
    },
    test("forge.tsv：每种属性一行，衰减不超过 1、需要点数至少 1；改表后报价跟着变；满额超过 95% 的封顶") {
      val good = Builtin.files
      def edit(f: String => String) = Tables.decode(good.updated(ForgeTable.File, f(good(ForgeTable.File)))).left.getOrElse(Nil)
      val noLuck = edit(_.linesIterator.filterNot(_.startsWith("幸运\t")).mkString("\n"))
      val decay  = edit(_.replace("攻击\t90\t0.75", "攻击\t90\t1.2"))
      val zero   = edit(_.replace("攻击\t90\t0.75\t8", "攻击\t90\t0.75\t0"))
      def swap(line: String) = Tables.decode(good.updated(ForgeTable.File, good(ForgeTable.File).replace("攻击\t90\t0.75\t8\t3\t100000\t2", line))).toOption.get
      val ring   = Vector(inst("力量戒指"))
      val during = Tuning.withTables(swap("攻击\t50\t0.5\t4\t2\t100\t2"))(quote(plus("炼狱", ItemBonus(dc = 2)), UpgradeStat.Dc, ring))
      val capped = Tuning.withTables(swap("攻击\t100\t0.6\t1\t5\t100000\t2"))(quote(inst("炼狱"), UpgradeStat.Dc, ring))
      assertTrue(
        noLuck.exists(_.contains("幸运")),
        decay.exists(_.contains("超出允许范围")), zero.exists(_.contains("超出允许范围")),
        // 50% × 0.5^2 = 12.5%，需要 4 + 2 × 2 = 8 点，戒指 6 点 → 12.5% × 6/8 = 9.375% → 937
        during.full == 1250, during.need == 8, during.chance == 937, during.gold == 400,
        capped.chance == 9500
      )
    },
    test("挖矿：出哪种矿照原版 Random(120) 分段；本服每下 1/2 出矿；只留黑铁，别的换金币（#1559）") {
      val kinds = Odds.of()(rng => Mining.ore()(using rng).item.value).get
      val v     = Mining.Vein(left = 5, refill = 7, refilledAt = 0)
      val hit   = Odds.chance()(rng => Mining.strike(v, 1000)(using rng)._2 == Mining.Strike.Chip).get
      val ores  = mir.tuning.Tuning.current.mineOres.rows
      assertTrue(
        near(kinds("黑铁矿石"), 11.0 / 120),
        near(kinds("金矿"), 2.0 / 120),
        near(kinds("铜矿"), 64.0 / 120),
        near(hit, 1.0 / 2),
        Mining.kept.map(_.item.value) == List("黑铁矿石"),
        ores.forall(o => (o.haul == mir.tuning.MineHaul.Keep) == (o.item.value == "黑铁矿石"))
      )
    },
    test("矿脉挖空后不出东西，离上次补满过 10 分钟再挖就补上（这一下不出）") {
      given Rng   = Rng.sequence(0)
      val empty   = Mining.Vein(left = 0, refill = 7, refilledAt = 0)
      val (a, ra) = Mining.strike(empty, Mining.RefillMs)
      val (b, rb) = Mining.strike(empty, Mining.RefillMs + 1)
      val (c, rc) = Mining.strike(b, Mining.RefillMs + 2)
      assertTrue(
        a == empty, ra == Mining.Strike.Exhausted,
        b.left == 7, rb == Mining.Strike.Nothing,
        c.left == 6, rc == Mining.Strike.Chip
      )
    }
  )
