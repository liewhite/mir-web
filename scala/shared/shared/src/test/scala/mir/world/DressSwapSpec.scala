package mir.world

import mir.core.*
import mir.data.*
import mir.model.*
import mir.protocol.*
import mir.rules.{DressSwap, Rng}
import mir.terrain.Terrain
import mir.testkit.TestFiles
import mir.tuning.Tuning
import zio.test.*

/** 裁缝铺给衣服换性别（#1703，用户 12-07 定）：表、规则和世界里一次换成。 */
object DressSwapSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  private final class Sim(map: MapDef):
    val w = World(catalog, map, Terrain.open(map.width, map.height), Rng.seeded(1), UidSource.counter(1_000_000), Millis(0))

    def cmd(p: Player, c: GameCmd): Vector[ServerMsg] =
      w.handle(p.id, c)
      w.flush().messages.getOrElse(p.id, Vector.empty)

    def join(at: Cell): Player =
      val d = CharacterData.newbie(catalog, "甲", Job.Warrior, Sex.Male, UidSource.counter(7000))
      w.player(w.join(d.copy(place = Place(w.mapId, at)))).get

    def item(n: String): ItemInstance = w.newItem(ItemName(n)).get

  private def refusal(r: Vector[ServerMsg]): Option[String] = r.collectFirst { case ServerMsg.Refused(why, _) => why }

  /** 地图上第一个满足条件的商人 */
  private def shopOn(map: String)(ok: MerchantDef => Boolean): (Sim, Npc) =
    val s = Sim(catalog.map(MapId(map)).get)
    (s, s.w.actorsNow.collectFirst { case n: Npc if ok(n.defn) => n }.get)

  /** 白日门（布料店老板）的裁缝铺，站在旁边，包裹第 0 格放 dress，金币 gold */
  private def atTailor(dress: ItemInstance => ItemInstance, name: String, gold: Int): (Sim, Player, Npc, ItemInstance) =
    val (s, n) = shopOn("5")(DressSwap.offeredBy)
    val p      = s.join(n.cell.step(Dir.Down))
    p.bag.indices.foreach(p.bag(_) = None)
    val it = dress(s.item(name))
    p.bag(0) = Some(it)
    p.gold = Gold(gold)
    (s, p, n, it)

  private def priceOf(n: String): Gold = Tuning.current.dressSwap(ItemName(n)).get._2

  def spec = suite("裁缝铺衣服换性别（#1703）")(
    test("内置表：赤月三对 100 万、雷霆三对 200 万、终极一对 500 万、星王三对 1000 万（用户 12-07 定），男女互换同价") {
      val t = Tuning.current.dressSwap
      def gold(n: String) = t(ItemName(n)).map(_._2.value)
      def to(n: String)   = t(ItemName(n)).map(_._1.value)
      assertTrue(
        t.pairs.size == 10,
        List("天魔神甲", "圣战宝甲", "法神披风", "霓裳羽衣", "天尊道袍", "天师长袍").forall(gold(_).contains(1_000_000)),
        List("雷霆战甲(男)", "烈焰魔衣(女)", "光芒道袍(男)").forall(gold(_).contains(2_000_000)),
        List("凤天魔甲", "凰天魔衣").forall(gold(_).contains(5_000_000)),
        List("星王战甲(男)", "星王魔衣(女)", "星王道袍(男)").forall(gold(_).contains(10_000_000)),
        to("天魔神甲").contains("圣战宝甲"), to("圣战宝甲").contains("天魔神甲"),
        to("星王道袍(女)").contains("星王道袍(男)"),
        gold("战神盔甲(男)").isEmpty, gold("布衣(女)").isEmpty // 规格没提的不能换
      )
    },
    test("换表时查：物品表里没有的、不是衣服的、男款写成女装的、同一件写两次的都报错") {
      import mir.tuning.{DressSwapTable, Tables}
      val head = "男款\t女款\t金币\t备注\n"
      def errs(rows: String): List[String] =
        val file = Tables.builtin.files.updated(DressSwapTable.File, head + rows)
        Tables.decode(file).fold(identity, Tables.check(_, catalog))
      assertTrue(
        errs("天魔神甲\t圣战宝甲\t1\t\n").isEmpty,
        errs("没有这件\t圣战宝甲\t1\t\n").exists(_.contains("没有「没有这件」")),
        errs("炼狱\t圣战宝甲\t1\t\n").exists(_.contains("不是衣服")),
        errs("圣战宝甲\t天魔神甲\t1\t\n").exists(_.contains("不是男装")),
        errs("天魔神甲\t圣战宝甲\t1\t\n天魔神甲\t霓裳羽衣\t1\t\n").exists(_.contains("写了 2 次")),
        errs("天魔神甲\t圣战宝甲\t0\t\n").nonEmpty
      )
    },
    test("只有服装店、布衣店会换（收购种类全是衣服、头盔），杂货店、武器店不会") {
      val ms = catalog.merchantsByMap.values.flatten.toList
      def by(name: String) = ms.find(_.name == name).get
      assertTrue(
        DressSwap.offeredBy(by("布料店老板")),
        DressSwap.offeredBy(by("张家布衣老板")),
        !DressSwap.offeredBy(by("杂货店")),
        !DressSwap.offeredBy(by("卫家店"))
      )
    },
    test("换成异性款：编号、极品、持久和持久上限照旧，只扣表里的金币") {
      val bonus             = ItemBonus.none.copy(ac = 2, mac = 1)
      val (s, p, n, it)     = atTailor(_.copy(dura = 12_345, duraMax = 30_000, bonus = Some(bonus)), "天魔神甲", 1_500_000)
      val r                 = s.cmd(p, GameCmd.SwapDress(n.id, it.uid, priceOf("天魔神甲").value))
      assertTrue(
        refusal(r).isEmpty,
        p.bag(0).contains(it.copy(name = ItemName("圣战宝甲"))),
        p.gold == Gold(500_000)
      )
    },
    test("金币不够、不能换的衣服、价钱和玩家看到的不一样、穿在身上的、不是裁缝铺：都拒绝，什么都不动") {
      val (s1, p1, n1, it1) = atTailor(identity, "凤天魔甲", 4_999_999)
      val poor              = refusal(s1.cmd(p1, GameCmd.SwapDress(n1.id, it1.uid, 5_000_000)))
      val (s2, p2, n2, it2) = atTailor(identity, "战神盔甲(男)", 100_000_000)
      val cant              = refusal(s2.cmd(p2, GameCmd.SwapDress(n2.id, it2.uid, 1)))
      val (s3, p3, n3, it3) = atTailor(identity, "星王战甲(男)", 100_000_000)
      val stale             = refusal(s3.cmd(p3, GameCmd.SwapDress(n3.id, it3.uid, 5_000_000)))
      val (s4, p4, n4, it4) = atTailor(identity, "雷霆战甲(男)", 100_000_000)
      p4.bag(0) = None
      p4.worn(EquipSlot.Dress) = it4
      val worn              = refusal(s4.cmd(p4, GameCmd.SwapDress(n4.id, it4.uid, 2_000_000)))
      val (s5, n5)          = shopOn("3")(d => d.service == MerchantService.Shop && !DressSwap.offeredBy(d))
      val p5                = s5.join(n5.cell.step(Dir.Down))
      val it5               = s5.item("天魔神甲")
      p5.bag(0) = Some(it5)
      p5.gold = Gold(100_000_000)
      val notTailor         = refusal(s5.cmd(p5, GameCmd.SwapDress(n5.id, it5.uid, 1_000_000)))
      assertTrue(
        poor.exists(_.contains("金币不够")), p1.bag(0).contains(it1), p1.gold == Gold(4_999_999),
        cant.exists(_.contains("不能换性别")), p2.bag(0).contains(it2),
        stale.exists(_.contains("价钱变了")), p3.bag(0).contains(it3), p3.gold == Gold(100_000_000),
        worn.isDefined, p4.worn.get(EquipSlot.Dress).contains(it4), p4.gold == Gold(100_000_000),
        notTailor.exists(_.contains("不会给衣服换性别")), p5.bag(0).contains(it5)
      )
    }
  )
