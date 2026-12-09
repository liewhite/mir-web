package mir.rules

import mir.core.*
import mir.data.*
import mir.model.*
import mir.testkit.TestFiles
import zio.test.*

object RulesSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  def spec = suite("规则")(
    suite("装备档位（#1301）")(
      test("名单里的名字都是数据表里的装备；档位门槛、提示门槛") {
        val unknown = GearTiers.all.keys.filterNot(n => catalog.item(n).exists(d => ItemKind.pickupKind(d) == PickupKind.Equip))
        def d(n: String) = catalog.item(ItemName(n)).get
        val all     = PickupTiers.uniform(PickupFloor.All)
        assertTrue(
          unknown.isEmpty,
          GearTiers.of(ItemName("血饮")).contains(GearTier.Zuma), GearTiers.of(ItemName("逍遥扇")).contains(GearTier.Redmoon),
          GearTiers.passes(ItemName("铁剑"), PickupFloor.All), !GearTiers.passes(ItemName("铁剑"), PickupFloor.Woma),
          GearTiers.passes(ItemName("屠龙"), PickupFloor.Zuma), !GearTiers.passes(ItemName("炼狱"), PickupFloor.Zuma),
          !GearTiers.passes(ItemName("屠龙"), PickupFloor.Off), GearTiers.passes(ItemName("开天"), PickupFloor.Ultimate),
          GearTiers.worthAnnouncing(d("炼狱"), all, Job.Taoist).contains(GearTier.Woma), GearTiers.worthAnnouncing(d("铁剑"), all, Job.Warrior).isEmpty,
          GearTiers.worthAnnouncing(d("裁决之杖"), PickupTiers(), Job.Warrior).isEmpty,
          GearTiers.worthAnnouncing(d("屠龙"), PickupTiers(warrior = PickupFloor.Off), Job.Taoist).isEmpty,
          // 星王档（#1705）：星王套和麻痹戒指单独一档、排在终极之上；默认（赤月）、终极、星王挡都捡，地上提示报「星王」
          GearTiers.of(ItemName("星王圣剑")).contains(GearTier.Star), GearTiers.of(ItemName("麻痹戒指")).contains(GearTier.Star),
          GearTiers.passes(ItemName("麻痹戒指"), PickupFloor.Ultimate), GearTiers.passes(ItemName("星王战靴"), PickupFloor.Star),
          !GearTiers.passes(ItemName("开天"), PickupFloor.Star),
          GearTiers.worthAnnouncing(d("星王战甲(男)"), PickupTiers(), Job.Warrior).contains(GearTier.Star)
        )
      },
      test("装备归哪个职业（#1355）：先看穿戴要求，只要求等级的看加的属性，魔法道术都加或都不加的谁都算") {
        def job(n: String): Option[Job] = catalog.item(ItemName(n)).flatMap(GearTiers.jobOf)
        def known(n: String): Boolean   = catalog.item(ItemName(n)).isDefined
        val cases = List(
          "战神盔甲(男)" -> Some(Job.Warrior), "恶魔长袍(男)" -> Some(Job.Wizard), "幽灵战衣(男)" -> Some(Job.Taoist),
          "天魔神甲" -> Some(Job.Warrior), "法神披风" -> Some(Job.Wizard), "天尊道袍" -> Some(Job.Taoist),
          "魔杖" -> Some(Job.Wizard), "银蛇" -> Some(Job.Taoist), "屠龙" -> Some(Job.Warrior), "血饮" -> Some(Job.Wizard),
          "凤天魔甲" -> None, "幽灵手套" -> None, "记忆头盔" -> None
        )
        assertTrue(cases.forall((n, _) => known(n)), cases.forall((n, j) => job(n) == j))
      },
      test("按装备所属职业那一行的档位捡，谁都能穿的按自己职业那行（#1485）") {
        val armor = catalog.item(ItemName("战神盔甲(男)")).get // 战士、祖玛
        val glove = catalog.item(ItemName("幽灵手套")).get    // 通用、沃玛
        val t     = PickupTiers(warrior = PickupFloor.Zuma, wizard = PickupFloor.Woma, taoist = PickupFloor.Off)
        assertTrue(
          GearTiers.picks(armor, t, Job.Warrior), GearTiers.picks(armor, t, Job.Taoist), GearTiers.picks(armor, t, Job.Wizard),
          !GearTiers.picks(armor, t.updated(Job.Warrior, PickupFloor.Redmoon), Job.Warrior),
          !GearTiers.picks(glove, t, Job.Warrior), GearTiers.picks(glove, t, Job.Wizard), !GearTiers.picks(glove, t, Job.Taoist),
          GearTiers.floorFor(glove, t, Job.Wizard) == PickupFloor.Woma, GearTiers.floorFor(armor, t, Job.Taoist) == PickupFloor.Zuma
        )
      },
      test("存档里不认识的挡（回滚到旧版时新版加的）取默认，整份设置照样读得出（#1737）") {
        import zio.json.*
        val t = PickupTiers(warrior = PickupFloor.Star, wizard = PickupFloor.Zuma)
        assertTrue(
          """{"warrior":"Mythic","wizard":"Zuma","taoist":"Off"}""".fromJson[PickupTiers] ==
            Right(PickupTiers(warrior = PickupTiers.Default, wizard = PickupFloor.Zuma, taoist = PickupFloor.Off)),
          t.toJson.fromJson[PickupTiers] == Right(t),
          CharSettings().copy(pickupTiers = t).toJson.replace("\"Star\"", "\"Mythic\"").fromJson[CharSettings].map(_.pickupTiers.warrior) == Right(PickupTiers.Default)
        )
      }
    ),
    suite("1.80 新装备（#1312）")(
      test("部位、加成解读、档位：雷霆腰带只加攻击下限，真魂项链魔法躲避，战神项链幸运，玄天准确") {
        def d(n: String): ItemDef = catalog.item(ItemName(n)).getOrElse(throw new AssertionError(s"数据表里没有 $n"))
        def fx(n: String)         = ItemEffects.of(d(n))
        val thunder = List("雷霆战甲(男)", "雷霆项链", "雷霆护腕", "雷霆战戒", "雷霆腰带", "雷霆战靴",
                           "烈焰魔衣(女)", "烈焰魔靴", "光芒道袍(男)", "光芒腰带")
        val ultimate = List("开天", "镇天", "玄天", "凤天魔甲", "凰天魔衣", "战神项链", "圣魔手镯", "真魂戒指")
        assertTrue(
          d("雷霆腰带").kind == ItemKind.Equip(List(EquipSlot.Belt)),
          d("光芒道靴").kind == ItemKind.Equip(List(EquipSlot.Boots)),
          d("布鞋").kind == ItemKind.Equip(List(EquipSlot.Boots)),
          fx("雷霆腰带") == ItemEffects(ac = Span(2, 3), mac = Span(0, 1), dc = Span(1, 0)),
          fx("雷霆护腕") == ItemEffects(ac = Span(0, 2), mac = Span(0, 2), dc = Span(1, 4)),
          fx("真魂项链").magicAvoid == 2, fx("战神项链").luck == 1, fx("战神项链").dc == Span(3, 8),
          fx("圣魔项链").agility == 3, fx("烈焰项链").hit == 3, fx("真魂手镯").agility == 2,
          fx("玄天").hit == 2, fx("玄天").sc == Span(5, 12), fx("开天").dc == Span(6, 40),
          fx("凤天魔甲") == fx("凰天魔衣"), dressSex(d("凤天魔甲")) != dressSex(d("凰天魔衣")),
          d("战神戒指").requirement == Requirement.Dc(54), d("开天").requirement == Requirement.Level(43),
          thunder.forall(n => GearTiers.of(ItemName(n)).contains(GearTier.Thunder)),
          ultimate.forall(n => GearTiers.of(ItemName(n)).contains(GearTier.Ultimate)),
          GearTiers.of(ItemName("钢铁腰带")).isEmpty,
          GearTiers.passes(ItemName("开天"), PickupFloor.Thunder), !GearTiers.passes(ItemName("屠龙"), PickupFloor.Thunder),
          !GearTiers.passes(ItemName("雷霆项链"), PickupFloor.Ultimate)
        )
      }
    ),
    suite("方向与格子")(
      test("方向编号同原版：0 上顺时针，相反方向、取模") {
        assertTrue(
          Dir.values.map(_.code).toList == (0 to 7).toList,
          Dir.Up.opposite == Dir.Down,
          Dir.UpLeft.opposite == Dir.DownRight,
          Dir.fromCode(-1) == Dir.UpLeft,
          Dir.fromCode(9) == Dir.UpRight,
          Dir.Up.turn(2) == Dir.Right
        )
      },
      test("走一步、朝向、距离") {
        val c = Cell(10, 10)
        assertTrue(
          c.step(Dir.UpRight) == Cell(11, 9),
          c.step(Dir.Left, 2) == Cell(8, 10),
          c.dirTo(Cell(5, 15)) == Dir.DownLeft,
          c.dirTo(c) == Dir.Down,
          c.chebyshev(Cell(13, 8)) == 3,
          Dir.values.forall(d => c.dirTo(c.step(d, 3)) == d),
          c.dir16(Cell(10, 5)) == 0,
          c.dir16(Cell(15, 10)) == 4,
          Dir.fromVector(1, 0) == Dir.Right,
          Dir.fromVector(0, -1) == Dir.Up
        )
      }
    ),
    suite("随机数")(
      test("Random(n) 落在 0..n-1，n ≤ 0 为 0；同种子同序列") {
        val a  = Rng.seeded(7)
        val b  = Rng.seeded(7)
        val xs = List.fill(200)(a.random(6))
        val ys = List.fill(200)(b.random(6))
        assertTrue(xs == ys, xs.forall(x => x >= 0 && x < 6), xs.toSet.size == 6, a.random(0) == 0, a.random(-3) == 0)
      },
      test("固定序列按 n 取模") {
        val r = Rng.sequence(5, 1)
        assertTrue(r.random(3) == 2, r.random(3) == 1, r.random(10) == 5)
      }
    ),
    suite("带随机的公式")(
      test("命中：准确 < Random(敏捷) 打空") {
        assertTrue(
          Rules.hits(5, 15)(using Rng.sequence(5)),
          !Rules.hits(5, 15)(using Rng.sequence(6)),
          Rules.hitChance(5, 15) == 0.4,
          Rules.hitChance(20, 15) == 1.0,
          Rules.hitChance(3, 0) == 1.0
        )
      },
      test("防御抵消：威力 - 区间取值，不低于 0") {
        given Rng = Rng.sequence(2)
        assertTrue(Rules.roll(Span(3, 7)) == 5, Rules.afterArmor(10, Span(3, 7)) == 5, Rules.afterArmor(2, Span(3, 7)) == 0)
      },
      test("技能威力（MagicManager.GetPower / GetPower13）") {
        given Rng = Rng.sequence(1)
        // 火球术 power 8、defPower 2-2、3 级：round(8/4*4)=8，+2+Random(0)=10
        // GetPower13(30, 1, 2-4)：d10=10、d18=20，round(20/4*2 + 10 + 2 + Random(2)=1) = 23
        assertTrue(Rules.skillPower(8, 3, Span(2, 2)) == 10, Rules.skillPower13(30, 1, Span(2, 4)) == 23)
      },
      test("GetRPow、GetAttackPower") {
        given Rng = Rng.sequence(3)
        assertTrue(Rules.rpow(Span(5, 5)) == 5, Rules.rpow(Span(5, 10)) == 8, Rules.attackPower(10, 4) == 13, Rules.attackPower(10, -2) == 10)
      }
    ),
    suite("物品")(
      test("代表物品的用途与装备位") {
        def kind(n: String) = catalog.item(ItemName(n)).get.kind
        assertTrue(
          kind("金创药(小量)") == ItemKind.Potion(20, 0, false),
          kind("木剑") == ItemKind.Equip(List(EquipSlot.Weapon)),
          kind("回城卷") == ItemKind.Scroll(ScrollEffect.Town),
          kind("火球术") == ItemKind.Book(Some(Job.Wizard), 7),
          ItemKind.slots(kind("护身符")) == List(EquipSlot.BraceletL)
        )
      },
      test("战士攻击、防御、魔防（含装备）×1.8 四舍五入，别的职业不变（#1176、#1285）") {
        val e  = ItemEffects.of(catalog.item(ItemName("裁决之杖")).get)
        val w  = Rules.computeStats(Job.Warrior, 30, List(e), PassiveSkills())
        val lv = Rules.levelAbility(Job.Warrior, 30)
        def x(v: Int) = math.floor(v * 1.8 + 0.5).toInt
        val t  = Rules.computeStats(Job.Taoist, 30, List(e), PassiveSkills())
        val tl = Rules.levelAbility(Job.Taoist, 30)
        assertTrue(
          w.dc == Span(x(lv.dc.lo + e.dc.lo), x(lv.dc.hi + e.dc.hi)),
          w.ac == Span(x(lv.ac.lo + e.ac.lo), x(lv.ac.hi + e.ac.hi)),
          w.mac == Span(x(lv.mac.lo + e.mac.lo), x(lv.mac.hi + e.mac.hi)),
          w.dc.hi > lv.dc.hi + e.dc.hi,
          t.dc == Span(tl.dc.lo + e.dc.lo, tl.dc.hi + e.dc.hi)
        )
      },
      test("战士普攻基础间隔 720 毫秒（#1349 白送 3 档，#1809 改成基础间隔）：装备攻速在上面再减，攻速档只算装备、到 15 档截断；法师道士 900") {
        def stats(job: Job, speed: Int) = Rules.computeStats(job, 30, List(ItemEffects(attackSpeed = speed)), PassiveSkills())
        assertTrue(
          stats(Job.Warrior, 0).hitInterval == 720,
          stats(Job.Warrior, 4).hitInterval == 600,
          stats(Job.Warrior, -2).hitInterval == 780,
          Rules.hitSpeedLevel(26) == 13,
          Rules.hitSpeedLevel(40) == 15,
          stats(Job.Warrior, 26).hitInterval == Rules.HitIntervalMinMs,
          stats(Job.Wizard, 0).hitInterval == 900,
          stats(Job.Taoist, 4).hitInterval == 780,
          Rules.hitSpeedLevel(30) == 15
        )
      },
      test("装备攻速让技能冷却变快（#1668、#1809）：三职业每档 −5%（战士的短普攻间隔不算档），合计最多 −40%，施法间隔最快 600，攻速为负不变慢") {
        def stats(job: Job, speed: Int) = Rules.computeStats(job, 30, List(ItemEffects(attackSpeed = speed)), PassiveSkills())
        assertTrue(
          stats(Job.Wizard, 0).spellInterval == 800,
          stats(Job.Wizard, 4).spellInterval == 720,
          stats(Job.Taoist, 5).spellInterval == 720,
          stats(Job.Taoist, 10).spellInterval == 600,
          stats(Job.Wizard, 30).spellInterval == 600,
          stats(Job.Wizard, -4).spellInterval == 800,
          stats(Job.Warrior, 0).spellInterval == 800,
          stats(Job.Warrior, 0).skillCutPct == 0,
          stats(Job.Warrior, 10).skillCutPct == 25,
          stats(Job.Warrior, 20).skillCutPct == 40,
          stats(Job.Taoist, 10).skillCutPct == 25,
          stats(Job.Wizard, 30).skillCutPct == 40,
          stats(Job.Wizard, -4).skillCutPct == 0
        )
      },
      test("穿戴要求按人物当前值判断") {
        val stats = Rules.computeStats(Job.Warrior, 10, Nil, PassiveSkills())
        val dc    = Requirement.Dc(5)
        assertTrue(Wear.current(dc, 10, stats) == stats.dc.hi, Wear.current(Requirement.Level(3), 10, stats) == 10)
      }
    ),
    suite("经验与倍率")(
      test("打怪经验 ×100，复活过的减半后取整") {
        assertTrue(Rates.killExp(5, 1.0) == Exp(500L), Rates.killExp(5, 0.5) == Exp(200L))
      },
      test("经验够了连升，扣掉每级要的") {
        val need1 = Leveling.expToNext(1).value
        val need2 = Leveling.expToNext(2).value
        val p     = Leveling.gain(Progress(1, Exp(0L)), Exp(need1 + need2 + 7))
        val none  = Leveling.gain(Progress(3, Exp(9L)), Exp(0L))
        assertTrue(need1 == 100L, p == Progress(3, Exp(7L)), none == Progress(3, Exp(9L)))
      },
      test("不设等级上限：47 级起每级是上一级的 1.2 倍，写到 125 级、再往上按 125 级（#1335、#1651、#1859）") {
        val at46 = Leveling.expToNext(46)
        val p48  = Leveling.gain(Progress(48, Exp(0L)), Exp(691_200_000L + 829_440_000L + 995_328_000L + 5))
        // 以前攒下的经验，下次得经验时连升
        val stuck = Leveling.gain(Progress(48, Exp(691_200_000L + 829_440_000L)), Exp(1L))
        val ratios = (47 to 125).map(lv => Leveling.expToNext(lv).value.toDouble / Leveling.expToNext(lv - 1).value)
        assertTrue(
          at46 == Exp(480_000_000L),
          Leveling.expToNext(45) == Exp(120_000_000L),
          Leveling.expToNext(47) == Exp(576_000_000L),
          Leveling.expToNext(50) == Exp(995_328_000L),
          ratios.forall(r => math.abs(r - 1.2) < 1e-6),
          List(151, 200, 1000).forall(lv => Leveling.expToNext(lv) == Leveling.expToNext(125)),
          p48 == Progress(51, Exp(5L)),
          stuck == Progress(50, Exp(1L))
        )
      },
      test("按累计总经验换到另一张经验表（#1859）：等级经验都按总数重算，同一张表不变") {
        import mir.tuning.{ExpTable, Sheet}
        def table(body: String) = Sheet.parse("t", "等级\t升下一级经验\n" + body).flatMap(ExpTable.decode).toOption.get
        val flat  = table("1\t100\n3\t1000\n")        // 1、2 级 100，3 级起 1000
        val steep = table("1\t100\n3\t500\n4\t2000\n") // 3 级 500，4 级起 2000
        val p     = Progress(5, Exp(300L))           // 总经验 100+100+1000+1000+300 = 2500
        assertTrue(
          Leveling.total(p, flat) == Exp(2500L),
          Leveling.convert(p, flat, steep) == Progress(4, Exp(1800L)), // 100+100+500 = 700，余 1800 < 2000
          Leveling.convert(p, flat, flat) == p,
          Leveling.convert(Progress(1, Exp(0L)), flat, steep) == Progress(1, Exp(0L))
        )
      },
      test("经验表没写的等级按下面最近一个写了的算；换表即生效（#1651）") {
        import mir.tuning.{ExpTable, Tables, Tuning}
        val text   = "等级\t升下一级经验\t备注\n1\t100\t\n46\t460000000\t\n78\t1800000000\t\n"
        val sparse = Tables.decode(Tables.builtin.files.updated(ExpTable.File, text)).toOption.get
        val (at10, at46, at77, at78, at200) = Tuning.withTables(sparse)(
          (Leveling.expToNext(10), Leveling.expToNext(46), Leveling.expToNext(77), Leveling.expToNext(78), Leveling.expToNext(200))
        )
        val p77 = Tuning.withTables(sparse)(Leveling.gain(Progress(77, Exp(0L)), Exp(460_000_000L + 1_800_000_000L + 3)))
        assertTrue(
          at10 == Exp(100L), at46 == Exp(460_000_000L), at77 == Exp(460_000_000L), at78 == Exp(1_800_000_000L), at200 == Exp(1_800_000_000L),
          p77 == Progress(79, Exp(3L)),
          Leveling.expToNext(78) == Exp(164_074_508_098L) // 内置表（#1859：4.8 亿 × 1.2 的 32 次方）
        )
      },
      test("经验表：第 1 级必须写，等级不许重复，经验至少 1（#1651）") {
        import mir.tuning.{ExpTable, Tables}
        def errs(body: String) =
          Tables.decode(Tables.builtin.files.updated(ExpTable.File, "等级\t升下一级经验\n" + body)).left.getOrElse(Nil)
        assertTrue(
          errs("2\t100\n").exists(_.contains("要写第 1 级")),
          errs("1\t100\n5\t200\n5\t300\n").exists(_.contains("5 写了 2 行")),
          errs("1\t0\n").exists(_.contains("超出允许范围")),
          errs("1\t100\n").isEmpty
        )
      },
      test("爆率查表（#1520）：怪名 + 死在哪张图 + 物品，表里写多少就是多少；没单写的图用 * 行，都没有就不掉") {
        import mir.tuning.{DropLine, DropOdds, DropTable, Sheet, Tables}
        def odds(monster: String, map: String, name: String): Option[DropOdds] =
          Tables.builtin.drops.on(MonsterName(monster), MapId(map)).find(_.item == ItemName(name)).map(_.odds)
        // 首版由旧规则换算（原版 ×20 封顶 1、boss 高级装备保底 1/10、boss 和精英按刷新加快同比降）：抽几行对一下
        val real = List(
          odds("祖玛卫士3", "D501", "裁决之杖") == Some(DropOdds(1, 4500)),   // 10/900000 ×20，普通怪没有保底
          odds("祖玛卫士3", "D501", "黑铁头盔") == Some(DropOdds(1, 450)),
          odds("祖玛卫士3", "D501", "强效金创药") == Some(DropOdds(2, 3)),
          odds("祖玛教主", "D515", "力量戒指") == Some(DropOdds(1, 10)),      // 1/50 ×20 = 2/5，刷新 120 → 30 分钟 ×1/4
          odds("祖玛教主", "D515", "裁决之杖") == Some(DropOdds(1, 40)),      // 保底 1/10 ×1/4
          odds("祖玛教主", "H004", "力量戒指") == Some(DropOdds(2, 15)),      // 幻境四层刷怪表 90 分钟 → 30，×1/3
          odds("祖玛教主", "D501", "力量戒指").isEmpty                         // 教主各图都单写了，没有 * 行
        )
        val text =
          s"""怪名\t地图\t图名\t物品\t掉率\t数量\t次数
            |鸡\t*\t\t肉\t1/2\t1\t1
            |鸡\t*\t\t金币\t1\t50\t1
            |鸡\t0\t\t肉\t0\t1\t1
            |鸡\t0\t\t鸡蛋\t3/200\t2\t4
            |鹿\t2  3\t\t肉\t1/5\t1\t1
            |""".stripMargin
        val t = Sheet.parse(DropTable.File, text).flatMap(DropTable.decode).toOption.get
        def items(map: String) = t.on(MonsterName("鸡"), MapId(map)).map(l => (l.item.value, l.odds.text, l.amount, l.rolls))
        assertTrue(
          Rates.bosses.forall(catalog.monster(_).isDefined),
          Rates.rankOf(MonsterName("祖玛教主")) == MonsterRank.Boss,
          Rates.rankOf(MonsterName("祖玛卫士3")) == MonsterRank.Common,
          real.forall(identity),
          items("1") == List(("肉", "1/2", 1, 1), ("金币", "1", 50, 1)),
          items("0") == List(("肉", "0", 1, 1), ("金币", "1", 50, 1), ("鸡蛋", "3/200", 2, 4)), // 单写的那样盖掉 * 的那样，其余照 *
          t.on(MonsterName("鹿"), MapId("0")).isEmpty,
          // 一行写几张图（#1536，空格分开）：每张图各一行一样
          List("2", "3").forall(m => t.on(MonsterName("鹿"), MapId(m)).map(l => (l.item.value, l.odds.text)) == List(("肉", "1/5"))),
          DropRules.rolls(t.on(MonsterName("鸡"), MapId("0"))).count(_.item == ItemName("鸡蛋")) == 4,
          DropLine(DropLine.Gold, DropOdds.Always, 1, 1).isGold
        )
      },
      test("爆率表写错整份不要：分数、重复、范围") {
        import mir.tuning.{DropTable, Sheet}
        def errs(rows: String) =
          Sheet.parse(DropTable.File, "怪名\t地图\t图名\t物品\t掉率\t数量\t次数\n" + rows).flatMap(DropTable.decode).left.getOrElse(Nil)
        assertTrue(
          errs("鸡\t*\t\t肉\t2/1\t1\t1\n").nonEmpty,       // 大于 1
          errs("鸡\t*\t\t肉\t0.5\t1\t1\n").nonEmpty,       // 不是分数
          errs("鸡\t*\t\t肉\t1/0\t1\t1\n").nonEmpty,
          errs("鸡\t*\t\t肉\t1/2\t0\t1\n").nonEmpty,       // 数量至少 1
          errs("鸡\t*\t\t肉\t1/2\t1\t0\n").nonEmpty,       // 次数至少 1
          errs("鸡\t*\t\t肉\t1/2\t1\t1\n鸡\t*\t\t肉\t1/3\t1\t1\n").exists(_.contains("写了 2 行")),
          errs("鸡\t\t\t肉\t1/2\t1\t1\n").nonEmpty,         // 地图空
          errs("鸡\t*\t\t肉\t1/2\t1\t1\n鸡\t0\t\t肉\t1/3\t1\t1\n").isEmpty,
          // 几张图合写（#1536）：* 不能夹在里面、同一张图不能写两次、和别的行按每张图查重、图名要一一对应、* 行不填图名
          errs("鸡\t0 *\t\t肉\t1/2\t1\t1\n").exists(_.contains("* 要单独写一行")),
          errs("鸡\t0 0\t\t肉\t1/2\t1\t1\n").exists(_.contains("同一张图写了两次")),
          errs("鸡\t0 1\t\t肉\t1/2\t1\t1\n鸡\t1\t\t肉\t1/3\t1\t1\n").exists(_.contains("鸡 在 1 的 肉 写了 2 行")),
          errs("鸡\t0 1\t比奇省\t肉\t1/2\t1\t1\n").exists(_.contains("写了 1 个图名，地图有 2 张")),
          errs("鸡\t*\t比奇省\t肉\t1/2\t1\t1\n").exists(_.contains("地图写 * 的行不填图名"))
        )
      },
      test("掷一次：num/den 的机会，0 永不、1 必中") {
        import mir.tuning.DropOdds
        given Rng = Rng.seeded(7)
        val n    = 20_000
        val hits = (1 to n).count(_ => DropRules.hits(DropOdds(3, 200)))
        assertTrue(
          (1 to 1000).forall(_ => !DropRules.hits(DropOdds.Never) && DropRules.hits(DropOdds.Always)),
          math.abs(hits.toDouble / n - 0.015) < 0.004
        )
      },
      test("boss 和精英怪刷新最长 30 分钟（#1471，#1528 起直接写在刷怪表），原来更快的点照旧") {
        val rows = mir.tuning.Tables.builtin.spawns.rows
        def minutes(map: String, n: String) = rows.filter(s => s.map.value == map && s.monster == MonsterName(n)).map(_.minutes).distinct
        assertTrue(
          rows.filter(s => Rates.rankOf(s.monster) != MonsterRank.Common).map(_.minutes).max == 30,
          minutes("D10062", "赤月恶魔") == Vector(30), // 原表 360
          minutes("D515", "祖玛教主") == Vector(30),    // 原表 180
          rows.exists(s => s.monster == MonsterName("沃玛战将") && s.minutes == 3), // 本来更快的点不动
          rows.exists(s => s.monster == MonsterName("虎卫") && s.minutes == 15) // 普通怪照表（虎卫原表 60，#1451 改 15）
        )
      },
      test("一只怪最多掉 10 件：多了留表里掉率最低的；可叠的一叠算一件（#1241）") {
        given Rng = Rng.seeded(1)
        def item(n: String) = catalog.item(ItemName(n)).get
        def row(n: String, den: Int, amount: Int = 1) = mir.tuning.DropLine(ItemName(n), mir.tuning.DropOdds(1, den), amount, 1)
        val potions = (1 to 12).toList.flatMap(i => DropRules.pieces(row("金创药(中量)", 10 + i), item("金创药(中量)")))
        val charm   = DropRules.pieces(row("护身符", 10, amount = 50), item("护身符"))
        val rare    = List(row("力量戒指", 800), row("裁决之杖", 5000), row("绿色项链", 800))
          .flatMap(r => DropRules.pieces(r, item(r.item.value)))
        val kept = DropRules.cap(potions ++ charm ++ rare)
        val few  = potions.take(4) ++ charm
        assertTrue(
          charm.map(_.count) == List(50),
          DropRules.pieces(row("金创药(中量)", 10, amount = 3), item("金创药(中量)")).map(_.count) == List(3),
          DropRules.pieces(row("木剑", 10, amount = 3), item("木剑")).map(_.count) == List(1, 1, 1),
          kept.size == 10,
          kept.take(3).map(_.item.name.value) == List("裁决之杖", "力量戒指", "绿色项链"),
          // 药按爆率 1/22、1/21、…从低到高留；护身符 1/10 最常见，被截掉
          kept.drop(3).map(_.line.odds.den) == List(22, 21, 20, 19, 18, 17, 16),
          !kept.exists(_.item.name.value == "护身符"),
          DropRules.cap(few) == few
        )
      },
      test("同爆率超名额时随机取，排表后面的也能掉；更稀有的仍必留（#1282）") {
        def item(n: String) = catalog.item(ItemName(n)).get
        // 触龙神那样：12 件同为必掉，再加 1 件 1/800
        def line(n: String, den: Int) = mir.tuning.DropLine(ItemName(n), mir.tuning.DropOdds(1, den), 1, 1)
        val common = List("木剑", "青铜剑", "铁剑", "重盔甲(男)", "重盔甲(女)", "魔法长袍(男)",
          "魔法长袍(女)", "灵魂战衣(男)", "灵魂战衣(女)", "力量戒指", "绿色项链", "金创药(中量)")
          .flatMap(n => DropRules.pieces(line(n, 1), item(n)))
        val rare = DropRules.pieces(line("裁决之杖", 800), item("裁决之杖"))
        val runs = (1 to 200).map(seed => DropRules.cap(common ++ rare)(using Rng.seeded(seed)))
        val seen = runs.flatMap(_.map(_.item.name.value)).toSet
        assertTrue(
          common.size == 12,
          runs.forall(_.size == 10),
          runs.forall(_.head.item.name.value == "裁决之杖"),
          common.forall(p => seen(p.item.name.value)),
          runs.map(_.map(_.item.name.value)).toSet.size > 1
        )
      }
    ),
    suite("说明用的精确上下限与概率（#1165）")(
      test("Rng.lowest/highest 求出区间端点，和逐个取值的最小最大一致") {
        val fire = catalog.skill(SkillId(1)).get
        val mc   = Span(3, 9)
        val all  = Odds.of()(r => SpellRules.mcDamage(fire, 2, mc, 0)(using r)).get.keySet
        assertTrue(
          SpellRules.mcDamage(fire, 2, mc, 0)(using Rng.lowest) == all.min,
          SpellRules.mcDamage(fire, 2, mc, 0)(using Rng.highest) == all.max
        )
      },
      test("法师攻击魔法伤害再乘职业加成表里法师的「攻击技能」百分比，四舍五入（#1285、#1372；#1452 起在 jobs.tsv）") {
        val fire = catalog.skill(SkillId(1)).get
        val mc   = Span(3, 9)
        def orig(r: Rng) =
          given Rng = r
          Rules.attackPower(Rules.skillPower(Rules.magicBase(fire.power), 2, fire.defPower) + mc.lo, mc.hi - mc.lo + 1)
        val pct          = Rates.jobBonus(Job.Wizard).spellPct
        def x(v: Int)    = math.floor(v * pct / 100.0 + 0.5).toInt
        assertTrue(
          SpellRules.mcDamage(fire, 2, mc, 0)(using Rng.lowest) == x(orig(Rng.lowest)),
          SpellRules.mcDamage(fire, 2, mc, 0)(using Rng.highest) == x(orig(Rng.highest)),
          x(orig(Rng.highest)) > orig(Rng.highest)
        )
      },
      test("Odds：概率和为 1，简单情况与手算一致") {
        val two = Odds.of()(r => r.random(2) + r.random(3)).get
        assertTrue(
          math.abs(two.values.sum - 1.0) < 1e-9,
          math.abs(two(1) - 2.0 / 6) < 1e-9,
          // 瞬息移动 0 级：Random(11) < 4 → 4/11
          math.abs(Odds.chance()(r => SpellRules.spaceMoveWorks(0)(using r)).get - 4.0 / 11) < 1e-9,
          // 困魔咒：怪比你低 2 级必困住，同级 Random(4) ≥ 2 → 50%
          Odds.chance()(r => SpellRules.holyCurtainCatches(20, 18)(using r)).contains(1.0),
          Odds.chance()(r => SpellRules.holyCurtainCatches(20, 20)(using r)).contains(0.5),
          // 超过路数上限不给近似值
          Odds.of(limit = 10)(r => r.random(100)).isEmpty
        )
      },
      test("刺杀隔一格威力：0 级 40%，每级 +20%，3 级 100%") {
        assertTrue(
          (0 to 3).map(SwordRules.longPower(100, _)) == Vector(40, 60, 80, 100),
          SwordRules.longPower(7, 0) == 3, // 2.8 四舍五入
          SwordRules.longPower(1, 0) == 0
        )
      },
      test("诱惑之光原版流程各结果概率和为 1") {
        val m = Odds.of()(r => SpellRules.tameOriginal(1, SpellRules.TameTarget(200, SpellRules.TameKind.Ordinary))(using r)).get
        assertTrue(math.abs(m.values.sum - 1.0) < 1e-9, m.keySet.contains(SpellRules.TameOutcome.Tamed))
      }
    )
  )
