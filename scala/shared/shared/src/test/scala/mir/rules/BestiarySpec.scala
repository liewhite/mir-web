package mir.rules

import mir.core.*
import mir.data.*
import mir.model.MonsterRank
import mir.testkit.TestFiles
import zio.test.*

/** 怪物图鉴（#1384）：栏目对得上数据，数字从规则现算。 */
object BestiarySpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)
  private lazy val sections = Bestiary.build(catalog)

  private def find(section: String, monster: String): Bestiary.Entry =
    sections.find(_.label == section).flatMap(_.entries.find(_.monster.name == MonsterName(monster)))
      .getOrElse(throw new AssertionError(s"$section 里没有 $monster"))

  private def chance(e: Bestiary.Entry, item: String): Option[Double] =
    e.loot.find(_.item.name == ItemName(item)).map(_.chance)

  private def row(item: String, num: Int, den: Int, amount: Int = 1): (DropDef, ItemDef) =
    (DropDef(ItemName(item), num, den, amount), catalog.item(ItemName(item)).get)

  def spec = suite("怪物图鉴（#1384）")(
    test("每一栏的地区、地图都在数据里，都有怪；守卫不列") {
      val bad = Bestiary.Shelves.flatMap(s => Bestiary.mapsOf(catalog, s.maps).left.toOption)
      assertTrue(
        bad.isEmpty,
        sections.map(_.label) == Bestiary.Shelves.map(_.label),
        sections.forall(_.entries.nonEmpty),
        sections.flatMap(_.entries).forall(!_.monster.isGuard)
      )
    },
    test("沃玛寺庙不含沃玛森林，圣域单列不混进幻境，封魔谷只列千年树妖") {
      val woma = find("沃玛寺庙", "沃玛教主")
      assertTrue(
        sections.find(_.label == "沃玛寺庙").get.entries.flatMap(_.haunts).forall(_.map.id != MapId("1")),
        sections.find(_.label == "幻境").get.entries.flatMap(_.haunts).forall(_.map.id != MapId("SY01")),
        sections.find(_.label == "封魔谷").get.entries.map(_.monster.name.value) == List("千年树妖"),
        woma.rank == MonsterRank.Boss,
        sections.find(_.label == "沃玛寺庙").get.entries.head.rank == MonsterRank.Boss // boss 排前面
      )
    },
    test("刷新：boss 间隔按 Rates 封顶 2 小时，位置分一处附近、整图随机") {
      val zuma  = find("祖玛寺庙", "祖玛教主").haunts
      val lord  = find("幻境", "魔龙教主").haunts
      assertTrue(
        zuma.map(h => (h.map.title, h.count, h.minutes, h.spread)) ==
          List(("祖玛教主之家", 1, Span(30, 30), Bestiary.Spread.Around(Cell(19, 24)))), // 数据表 180 分钟，封顶 30（#1471）
        lord.map(h => (h.map.id, h.spread)) == List((MapId("H010"), Bestiary.Spread.Anywhere))
      )
    },
    test("身板：boss 走路加快、原地不动的不走，经验乘倍率") {
      val zuma = find("祖玛寺庙", "祖玛教主")
      val moon = find("赤月", "赤月恶魔")
      val d    = catalog.monster(MonsterName("沃玛教主")).get
      assertTrue(
        find("沃玛寺庙", "沃玛教主").stats.walkMs.contains(Rates.walkMs(d.name, d.walkSpeed)),
        find("沃玛寺庙", "沃玛教主").stats.walkMs.exists(_ <= mir.tuning.Tuning.current.tiers(MonsterRank.Boss).walkMsMax.get),
        moon.stats.walkMs.isEmpty,
        zuma.stats.exp == Exp(zuma.monster.exp.toLong * Rates.exp),
        zuma.stats.hp == zuma.monster.hp
      )
    },
    test("掉落：只有装备和书，概率照本服倍率和 boss 保底") {
      val all   = sections.flatMap(_.entries).flatMap(_.loot)
      val kinds = all.map(l => ItemKind.of(l.item)).filter {
        case ItemKind.Equip(_) | ItemKind.Book(_, _) => false
        case _                                       => true
      }
      val zuma = find("祖玛寺庙", "祖玛教主")
      // 祖玛教主掉的不超过 10 件、名额不挤：力量戒指 1/50 × 20 = 40%（DESIGN 爆率一节的例子），裁决之杖保底 10%；
      // 祖玛寺庙的教主刷新从 120 分钟改 30 分钟，都再 ×1/4（#1471）
      val zumaDef = zuma.monster
      val mixed   = Bestiary.loot(catalog, zumaDef, List(1.0, 0.25)).find(_.item.name == ItemName("力量戒指"))
      assertTrue(
        kinds.isEmpty,
        all.forall(l => l.chance > 0 && l.chance <= 1 && l.lowest > 0 && l.lowest <= l.chance),
        chance(zuma, "力量戒指").exists(p => math.abs(p - 0.1) < 0.005),
        chance(zuma, "裁决之杖").exists(p => math.abs(p - 0.025) < 0.0025),
        zuma.loot.head.tier.isDefined,
        // 一栏里刷怪点系数不同：最高、最低分开记
        mixed.exists(l => math.abs(l.chance - 0.4) < 0.02 && math.abs(l.lowest - 0.1) < 0.005 && l.oneIn == 3 && l.oneInAtMost == 10)
      )
    },
    test("件数上限：没超 10 件时就是掷中概率；超了按稀有度先留，同档平分名额") {
      val few  = List.tabulate(5)(i => (row("力量戒指", 1, 2)._1, row("力量戒指", 1, 2)._2, 0.5))
      val tied = List.fill(12)((row("力量戒指", 1, 1)._1, row("力量戒指", 1, 1)._2, 1.0))
      // 10 行更稀有的必掉，再一行普通的：名额被占满，一件也轮不上
      val rare   = List.fill(10)((row("裁决之杖", 1, 100)._1, row("裁决之杖", 1, 100)._2, 1.0))
      val common = (row("木剑", 1, 2)._1, row("木剑", 1, 2)._2, 1.0)
      val crowded = DropRules.keptOdds(rare :+ common)
      assertTrue(
        DropRules.keptOdds(few).forall(p => math.abs(p - 0.5) < 1e-9),
        DropRules.keptOdds(tied).forall(p => math.abs(p - 10.0 / 12) < 1e-9),
        crowded.init.forall(p => math.abs(p - 1) < 1e-9),
        crowded.last == 0.0
      )
    }
  )
