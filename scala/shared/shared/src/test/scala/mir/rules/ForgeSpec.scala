package mir.rules

import mir.core.*
import mir.data.*
import mir.model.*
import mir.testkit.TestFiles
import mir.tuning.{Builtin, ForgeGoldTable, ForgeTable, Tables, Tuning, UpgradeStat}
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
    test("门槛制（用户 12-04 20:59 定）：查这项升到第几点那一行，首饰到门槛才有成功率，门槛到满额之间按点数线性，满额以上取满额；只看这一项已有的附加") {
      val ring   = inst("力量戒指")   // 攻击 0-6
      val neck   = inst("绿色项链")   // 攻击 2-5
      val knight = inst("骑士手镯")  // 攻击 2-2
      val zuma   = Vector(ring, neck, knight)
      val rings  = Vector(ring, inst("力量戒指"), inst("力量戒指")) // 同名 3 件攻击 18（12-04 审查按此定数）
      val sword  = inst("炼狱")
      val dc3    = plus("炼狱", ItemBonus(dc = 3, mc = 7, luck = 2))
      val q1     = quote(sword, UpgradeStat.Dc, rings)
      val q4     = quote(dc3, UpgradeStat.Dc, rings)
      val step1  = mir.tuning.ForgeStep(12, 20, 3000, 9000, 0, 0)
      assertTrue(
        // 攻击第 1 点：门槛 12 点 30%，满额 20 点 90%；3 个力量戒指 18 点 → 30% + 60% × 6/8 = 75%
        q1.level == 1, q1.step == Some(step1), q1.jewelPoints == 18, q1.chance == 7500, q1.gold == 1_000_000,
        // 攻击第 4 点：门槛 17 点 8%、满额 27 点 60%；18 点 → 8% + 52% × 1/10 = 13.2%
        q4.level == 4, q4.chance == 1320, q4.gold == 4_000_000,
        // 一套各一件的祖玛首饰 13 点，第 4 点不到门槛
        quote(dc3, UpgradeStat.Dc, zuma).chance == 0,
        // 不到门槛为 0，满额以上取满额
        quote(dc3, UpgradeStat.Dc, Vector(ring)).chance == 0,
        quote(dc3, UpgradeStat.Dc, Vector(plus("力量戒指", ItemBonus(dc = 20)), neck)).chance == 6000,
        Forge.chanceAt(step1, 11) == 0, Forge.chanceAt(step1, 12) == 3000, Forge.chanceAt(step1, 13) == 3750, Forge.chanceAt(step1, 20) == 9000, Forge.chanceAt(step1, 99) == 9000,
        // 别的项按自己的附加查：幸运已有 2，查第 3 点
        quote(dc3, UpgradeStat.Luck).level == 3,
        // 防御第 1 点：门槛 7 点、满额 13 点；两个阎罗手套 8 点
        quote(dc3, UpgradeStat.Ac, Vector(inst("阎罗手套"), inst("阎罗手套"))).chance == 3000 + 6000 * 1 / 6,
        // 写到哪点就最多到哪点
        quote(plus("炼狱", ItemBonus(dc = 10)), UpgradeStat.Dc, zuma).step.isEmpty,
        Forge.shownPct(6750) == "67.5%", Forge.shownPct(800) == "8%", Forge.shownPct(1250) == "12.5%"
      )
    },
    test("金币逐点查 forge-gold.tsv（用户 12-04 20:59 定）：100 万起，前五点每点加 100 万，之后每点加 200 万，1000 万封顶") {
      def gold(n: Int) = quote(plus("炼狱", ItemBonus(dc = n)), UpgradeStat.Dc).gold
      assertTrue(
        (0 to 9).map(gold) == Vector(100, 200, 300, 400, 500, 700, 900, 1000, 1000, 1000).map(_ * 10_000),
        quote(plus("炼狱", ItemBonus(luck = 2)), UpgradeStat.Luck).gold == 3_000_000
      )
    },
    test("首饰：只从包裹拿项链、手镯、戒指里这项最高的 3 件（取上限、含极品，0 的不拿，不拿要强化的那件）") {
      val sword = inst("炼狱")
      val ring  = inst("力量戒指")
      val neck  = inst("绿色项链")
      val knight = inst("骑士手镯")
      val death  = inst("死神手套")  // 攻击 1-2
      val mind   = inst("心灵手镯")  // 只有道术
      val bag   = Vector(inst("骷髅头盔"), inst("炼狱"), mind, knight, ring, death, neck)
      val self  = quote(ring, UpgradeStat.Dc, Vector(ring, neck))
      assertTrue(
        quote(sword, UpgradeStat.Dc, bag).jewels.map(_.item) == Vector(ring, neck, knight),
        quote(sword, UpgradeStat.Dc, bag).jewels.map(_.points) == Vector(6, 5, 2),
        quote(plus("炼狱", ItemBonus()), UpgradeStat.Dc, Vector(plus("力量戒指", ItemBonus(dc = 2)))).jewelPoints == 8,
        self.jewels.map(_.item) == Vector(neck),
        quote(sword, UpgradeStat.Sc, bag).jewels.map(_.item) == Vector(mind)
      )
    },
    test("不能强化的原因：首饰不到门槛（含一件都没有）、到头了、钱不够") {
      val zuma = Vector(inst("力量戒指"), inst("绿色项链"), inst("骑士手镯"))
      val q    = quote(inst("炼狱"), UpgradeStat.Dc, zuma)
      assertTrue(
        Forge.refusal(q, 1_000_000).isEmpty,
        Forge.refusal(q, 999_999).exists(_.contains("金币不够")),
        Forge.refusal(quote(inst("炼狱"), UpgradeStat.Dc), 1_000_000).exists(_.contains("至少要 12 点")),
        Forge.refusal(quote(plus("炼狱", ItemBonus(dc = 4)), UpgradeStat.Dc, zuma), 99_000_000).exists(_.contains("至少要 18 点")),
        Forge.refusal(quote(plus("炼狱", ItemBonus(dc = 10)), UpgradeStat.Dc, zuma), 99_000_000).exists(_.contains("最多强化到 +10"))
      )
    },
    test("掷成败：掷出小于成功率就这项 +1，再小于成功率 + 倒退率就这项 −1（用户 12-04 21:19 定），其余不进不退；其余附加不变") {
      val zuma  = Vector(inst("力量戒指"), inst("力量戒指"), inst("力量戒指"))
      val sword = plus("炼狱", ItemBonus(luck = 1))
      val q     = quote(sword, UpgradeStat.Dc, zuma)
      val two   = plus("炼狱", ItemBonus(dc = 2, luck = 1))
      val q3    = quote(two, UpgradeStat.Dc, zuma)
      def roll(it: ItemInstance, qq: Forge.Quote, n: Int) = Forge.attempt(it, qq)(using Rng.sequence(n))
      val odds  = Odds.of()(rng => Forge.attempt(two, q3)(using rng) match
        case Forge.Outcome.Up(_)   => 1
        case Forge.Outcome.Down(_) => -1
        case Forge.Outcome.Same    => 0).get
      assertTrue(
        // 第 1 点：不倒退（本来没附加）
        q.chance == 7500, q.back == 0,
        roll(sword, q, q.chance - 1) == Forge.Outcome.Up(sword.copy(bonus = Some(ItemBonus(dc = 1, luck = 1)))),
        roll(sword, q, q.chance) == Forge.Outcome.Same,
        RandomUpgrade.shownName(two) == "炼狱(极品+4)",
        // 攻击第 3 点：门槛 16 点 12%、满额 25 点 70%、倒退 6%；3 个力量戒指 18 点 → 成功 12% + 58% × 2/9 = 24.88%，倒退 6%
        q3.chance == 2488, q3.back == 600,
        roll(two, q3, q3.chance - 1) == Forge.Outcome.Up(plus("炼狱", ItemBonus(dc = 3, luck = 1)).copy(uid = two.uid)),
        roll(two, q3, q3.chance + q3.back - 1) == Forge.Outcome.Down(plus("炼狱", ItemBonus(dc = 1, luck = 1)).copy(uid = two.uid)),
        roll(two, q3, q3.chance + q3.back) == Forge.Outcome.Same,
        near(odds(1), 0.2488), near(odds(-1), 0.06), near(odds(0), 1 - 0.2488 - 0.06)
      )
    },
    test("forge.tsv、forge-gold.tsv：每种属性从第 1 点连续写、满额不小于门槛；forge 写到的点金币表都要有；改表后报价跟着变") {
      val good = Builtin.files
      def errsOf(f: String, e: String => String) = Tables.decode(good.updated(f, e(good(f)))).left.getOrElse(Nil)
      def lines(t: String) = t.split("\n").toList
      val noLuck = errsOf(ForgeTable.File, t => lines(t).filterNot(_.startsWith("幸运\t")).mkString("\n"))
      val gap    = errsOf(ForgeTable.File, t => lines(t).filterNot(_.startsWith("攻击\t3\t")).mkString("\n"))
      val upside = errsOf(ForgeTable.File, _.replace("攻击\t1\t12\t20\t", "攻击\t1\t12\t6\t"))
      val backHi = errsOf(ForgeTable.File, _.replace("攻击\t2\t14\t23\t20\t80\t10\t10", "攻击\t2\t14\t23\t20\t80\t25\t10"))
      val short  = Tables.decode(good.updated(ForgeGoldTable.File, lines(good(ForgeGoldTable.File)).filterNot(l => l.startsWith("9\t") || l.startsWith("10\t")).mkString("\n")))
        .map(t => Tables.check(t, catalog)).fold(identity, identity)
      val easy   = Tables.decode(good.updated(ForgeTable.File, good(ForgeTable.File).replace("攻击\t1\t12\t20\t30\t90\t0\t0", "攻击\t1\t1\t2\t50\t100\t0\t0"))).toOption.get
      val during = Tuning.withTables(easy)(quote(inst("炼狱"), UpgradeStat.Dc, Vector(inst("力量戒指"))))
      assertTrue(
        noLuck.exists(_.contains("幸运")),
        gap.exists(_.contains("缺 3")),
        upside.exists(_.contains("小于")),
        backHi.exists(_.contains("倒退率不能大于")),
        short.exists(_.contains("攻击写到第 10 点")),
        during.chance == 10000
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
