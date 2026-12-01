package mir.data

import mir.core.*
import mir.rules.Leveling
import mir.testkit.TestFiles
import zio.json.*
import zio.test.*

object GameDataSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(s"game.json 解码失败：$e"), identity)

  /** 刷怪点在数值表 spawns.tsv（#1528），不在 game.json */
  private def spawns = mir.tuning.Tables.builtin.spawns.rows
  /** 怪在数值表 monsters.tsv（#1540），不在 game.json */
  private def monsters = mir.tuning.Tables.builtin.monsters.rows.values.map(_.defn).toList

  def spec = suite("游戏数据 game.json")(
    test("完整解码，条数对得上") {
      val d = catalog.data
      assertTrue(
        d.maps.size == 265 + 16 + 10 + 1 + 20, // 1.76 数据表 + 1.80 魔龙补充表（#1313）+ 幻境（#1317）+ 圣域（#1332）+ 试炼房（#1515）
        d.routes.size == 1301 + 173 + 19 + 3,
        spawns.size == 2378 + 100 + 227 + 33, // 魔龙 100（高级怪只留血域和龙源血路的，#1245）；幻境含十层两只魔龙教主（#1329）、6 种魔龙怪（#1330）、暗之赤月恶魔（#1331）；圣域 33 种怪
        d.guards.size == 49,
        d.merchants.size == 69 + 8 + 1, // + 试炼使者（#1515）
        d.minimaps.size == 117 + 14 + 9 + 1,
        d.items.size == 264 + 42 + 20 + 1, // + 1.80 新装备补充表（#1312）+ 荣誉勋章 20 种（#1332）+ 超级祝福油（#1515）
        monsters.size == 188 + 7 + 2 + 33 + 1, // 怪物表（#1540）：1.76 + 魔龙 + 暗之魔龙教主（#1329）、暗之赤月恶魔（#1331）、圣域怪（#1332）、白虎（#1336，召唤的，没有爆率表）
        monsters.count(m => m.display != m.name) == 66, // 带数字的变体显示本名
        d.skills.size == 33,
        d.exp.size == 47,
        d.monsterActions.size == 38,
        d.regions.size == 29 // 有怪的地区（含 6 座城外的野地），怪物图鉴按它分（#1384）
      )
    },
    test("名字、编号不重复，索引不丢条目") {
      assertTrue(
        catalog.itemsByName.size == catalog.data.items.size,
        catalog.itemsById.size == catalog.data.items.size,
        catalog.skillsById.size == catalog.data.skills.size,
        catalog.mapsById.size == catalog.data.maps.size
      )
    },
    test("引用都能查到：刷怪、守卫的怪物，商品，传送和通道的地图，怪物动作表") {
      val d            = catalog.data
      val badSpawns    = spawns.filter(s => catalog.monster(s.monster).isEmpty || catalog.map(s.map).isEmpty)
      val badGuards    = d.guards.filter(g => catalog.monster(g.monster).isEmpty)
      val badGoods     = d.merchants.flatMap(_.goods).filter(g => catalog.item(g.name).isEmpty)
      val badTeleports = mir.tuning.Tables.builtin.teleports.rows.filter(t => catalog.map(t.map).isEmpty)
      val badRegions   = d.regions.flatMap(_.maps).filter(catalog.map(_).isEmpty)
      val badRoutes    = d.routes.filter(r => catalog.map(r.from).isEmpty || catalog.map(r.to).isEmpty)
      val badActs      = monsters.filter(m => catalog.actions(m).isEmpty)
      assertTrue(
        badSpawns.isEmpty,
        badGuards.isEmpty,
        badGoods.isEmpty,
        badTeleports.isEmpty,
        badRegions.isEmpty,
        d.regions.flatMap(_.maps).distinct.size == d.regions.flatMap(_.maps).size,
        badRoutes.isEmpty,
        badActs.isEmpty
      )
    },
    test("具体条目的字段对上原表") {
      val chicken = catalog.monster(MonsterName("鸡")).get
      val potion  = catalog.item(ItemName("金创药(小量)")).get
      val bichi   = catalog.map(MapId("0")).get
      val fire    = catalog.skill(SkillId(1)).get
      val gate    = catalog.data.routes.head
      assertTrue(
        chicken.hp == 5,
        catalog.data.monsterActs.of(chicken.raceImg, chicken.appr).contains("MA11"),
        catalog.actions(chicken).isDefined,
        potion.ac == Span(20, 0),
        potion.price == 80,
        bichi.title == "比奇省",
        bichi.width == 700,
        bichi.has(MapFlag.Day),
        fire.name == "火球术",
        fire.job == mir.model.Job.Wizard,
        fire.needLevel == SkillTiers(7, 11, 16),
        gate == RouteDef(MapId("0"), 346, 186, MapId("0122"), 11, 41),
        // 石墓七层去桃源之门（#1352）、幻境六层去七层（#1322）的门地上补画尸王的坑，别的门不补画
        catalog.data.routes.filter(_.look.isDefined).toSet == Set(
          RouteDef(MapId("D717"), 80, 28, MapId("R001"), 162, 169, Some(GateLook.ZombiePit)),
          RouteDef(MapId("H006"), 83, 25, MapId("H007"), 161, 172, Some(GateLook.ZombiePit))
        ),
        catalog.data.guards.head.direction == Dir.UpLeft,
        catalog.expToNext(1).contains(Exp(100)),
        (1 to Leveling.LinearFrom).forall(lv => catalog.expToNext(lv).isDefined),
        catalog.displayName(MonsterName("僵尸10")) == MonsterName("僵尸1"),
        catalog.merchant(MerchantRef(0)).map(_.name).contains("卫家店"),
        catalog.merchant(MerchantRef(-1)).isEmpty
      )
    },
    test("传送菜单不到 boss 层和迷宫，祖玛、牛魔到五层，赤月到抉择之地；祖玛阁的门照原版（#1315）") {
      val d         = catalog.data
      // 原精英（#1536 改成 boss）刷的图照旧在菜单里，不算 boss 层；这里按原来的 boss 看
      val elites    = "白野猪 邪恶毒蛇 邪恶钳虫 触龙神 骷髅精灵 暗之骷髅精灵 沃玛战将 虹魔猪卫 虹魔猪卫0 尸王 楔蛾 半兽统领 魔龙巨蛾 魔龙力士 魔龙战将".split(" ").map(MonsterName(_)).toSet
      val bossMaps  = spawns.filter(s => mir.rules.Rates.bosses(s.monster) && !elites(s.monster)).map(_.map).toSet
      val wild      = mir.tuning.Tables.builtin.teleports.rows.filter(_.group != "城市")
      val listed    = wild.map(_.map.value).toSet
      // 未知暗殿、幻境一层没有路进去，只能传，留着；幻境二到五层的 boss 是本服随机加的，用户定传到五层
      val toBoss    = wild.filter(t => bossMaps(t.map)).map(_.map.value)
      val zumaMaze  = d.routes.find(r => r.from == MapId("D5061") && r.x == 66 && r.y == 16)
      assertTrue(
        toBoss == List("M001", "H001", "H002", "H003", "H004", "H005"),
        !wild.exists(t => t.name == "石墓阵" || t.name == "祖玛阁"),
        Set("D505", "D2076", "D1004", "D715").subsetOf(listed),
        Set("D5072", "D10052", "D716").intersect(listed).isEmpty,
        // 六层只列通大厅的门口一处（用户 11-29 #1440）
        wild.filter(_.map.value == "D2078").map(t => (t.name, t.x, t.y)) == List(("牛魔寺庙大厅门口", 253, 252)),
        zumaMaze.map(_.to).contains(MapId("D5062"))
      )
    },
    test("1.80 魔龙（#1313）：传送菜单「魔龙」一组到魔龙谷为止；从魔龙城走得到魔龙血域；教主是 boss；高级怪只在血域、龙源血路（#1245）和幻境十层（#1330）") {
      val d      = catalog.data
      val molong = Set("6", "B357", "GA1", "61", "62", "611", "621", "612", "613", "622", "63", "632", "631", "64", "65", "66")
      val menu   = mir.tuning.Tables.builtin.teleports.rows.filter(t => molong(t.map.value)).map(t => (t.group, t.map.value))
      val edges  = d.routes.groupMap(_.from)(_.to)
      def reach(seen: Set[MapId]): Set[MapId] =
        val next = seen ++ seen.flatMap(edges.getOrElse(_, Nil))
        if next == seen then seen else reach(next)
      val fromCity = reach(Set(MapId("6"))).map(_.value)
      val boss     = spawns.filter(_.monster == MonsterName("魔龙教主")).map(_.map.value)
      val high     = Set("魔龙巨蛾", "魔龙力士", "魔龙战将").map(MonsterName(_))
      val highMaps = spawns.filter(s => high(s.monster)).map(_.map.value).toSet
      assertTrue(
        menu.toSet == (Set("6", "61", "62", "611", "621", "612", "613", "622", "63", "632", "631", "64").map(("魔龙", _)) + (("城市", "6"))),
        fromCity == molong,
        boss.toSet == Set("66", "H010"), // 幻境十层也刷（#1329）
        highMaps == Set("66", "65", "H010"),
        mir.rules.Rates.bosses(MonsterName("魔龙教主")),
        monsters.filter(_.name.value.startsWith("魔龙")).forall(m => catalog.actions(m).isDefined)
      )
    },
    test("1.80 爆率（#1314，#1520 起在爆率表 drops.tsv）：低级魔龙怪掉祖玛档、高级掉赤月和雷霆档、教主掉雷霆和终极全套；普通腰带靴子有老怪掉") {
      import mir.model.{EquipSlot, GearTier}
      import mir.rules.GearTiers
      val drops = mir.tuning.Tables.builtin.drops.monsters
      /** 这只怪在任何图上会掉的物品（按表里的先后） */
      def items(m: String): List[ItemName] =
        drops.get(MonsterName(m)).toList.flatMap(d => d.elsewhere.keys ++ d.maps.values.flatMap(_.keys)).distinct
      def tiers(m: String): Set[GearTier] = items(m).flatMap(GearTiers.of).toSet
      def dropped(m: String): Set[String] = items(m).map(_.value).toSet
      val lord = items("魔龙教主").flatMap(i => GearTiers.of(i).map(_ -> i)).groupMap(_._1)(_._2)
      def tierSize(t: GearTier) = GearTiers.all.count(_._2 == t)
      val belts = Set("布鞋", "兽皮腰带", "鹿皮靴", "铁腰带", "紫绸靴", "青铜腰带", "钢铁腰带")
      assertTrue(
        // 低级魔龙怪掉整档祖玛、沃玛（#1314、#1413），赤月档只掉头盔和首饰、不掉武器衣服（#1440，11-30 用户改）
        List("魔龙刀兵", "魔龙破甲兵", "魔龙射手").forall { m =>
          val gear = items(m).flatMap(i => GearTiers.of(i).map(_ -> i)).groupMap(_._1)(_._2)
          val redmoonJewels = GearTiers.all.collect {
            case (n, GearTier.Redmoon) if catalog.item(n).exists(d => !mir.rules.ItemKind.slots(mir.rules.ItemKind.of(d)).exists(Set(EquipSlot.Weapon, EquipSlot.Dress))) => n
          }.toSet
          gear.keySet == Set(GearTier.Zuma, GearTier.Woma, GearTier.Redmoon) &&
          gear(GearTier.Zuma).toSet.size == tierSize(GearTier.Zuma) && gear(GearTier.Woma).toSet.size == tierSize(GearTier.Woma) &&
          redmoonJewels.size == 12 && gear(GearTier.Redmoon).toSet == redmoonJewels
        },
        List("魔龙力士", "魔龙战将", "魔龙巨蛾").forall(tiers(_) == Set(GearTier.Redmoon, GearTier.Thunder)),
        lord.keySet == Set(GearTier.Thunder, GearTier.Ultimate),
        lord(GearTier.Thunder).toSet.size == tierSize(GearTier.Thunder),
        lord(GearTier.Ultimate).toSet.size == tierSize(GearTier.Ultimate),
        items("暗之魔龙教主").toSet == items("魔龙教主").toSet, // #1329
        items("暗之赤月恶魔").toSet == items("魔龙教主").toSet, // #1331
        mir.rules.Rates.bosses(MonsterName("暗之赤月恶魔")),
        dropped("骷髅")("布鞋"), dropped("僵尸1")("铁腰带"), dropped("沃玛战士")("紫绸靴"), dropped("祖玛卫士")("钢铁腰带"),
        drops.keys.flatMap(m => dropped(m.value)).toSet.intersect(belts) == belts
      )
    },
    test("幻境（#1317）：十层用现成地图的素材，传送菜单只有一层，一层走得到十层、出口回盟重，每层有 boss") {
      val d      = catalog.data
      val layers = (1 to 10).map(i => f"H$i%03d").toList
      val edges  = d.routes.groupMap(_.from)(_.to)
      def reach(seen: Set[MapId]): Set[MapId] =
        val next = seen ++ seen.flatMap(edges.getOrElse(_, Nil))
        if next == seen then seen else reach(next)
      val fromFirst = reach(Set(MapId("H001"))).map(_.value)
      val menu      = mir.tuning.Tables.builtin.teleports.rows.filter(_.map.value.startsWith("H0")).map(t => (t.group, t.map.value))
      val bossLayer = layers.filter(h => spawns.exists(s => s.map.value == h && mir.rules.Rates.bosses(s.monster)))
      assertTrue(
        layers.forall(h => catalog.map(MapId(h)).exists(m => m.asset != h)),
        layers.toSet.subsetOf(fromFirst),
        fromFirst.contains("3"),
        menu == List("H001", "H002", "H003", "H004", "H005").map(("幻境", _)),
        bossLayer == layers
      )
    },
    test("地图标记：断线重连带去处，未知标记报错") {
      val reconnect = catalog.data.maps.flatMap(_.flags).collect { case MapFlag.NoReconnect(b) => b }
      assertTrue(
        reconnect.contains("D5071"),
        MapFlag.parse("WHAT").isLeft,
        "\"FIGHT\\tNORECALL  NORECONNECT(3)\"".fromJson[Set[MapFlag]](using MapFlag.setCodec.decoder) ==
          Right(Set(MapFlag.Fight, MapFlag.NoRecall, MapFlag.NoReconnect("3")))
      )
    },
    test("编码再解码不变") {
      val back = catalog.data.toJson.fromJson[GameData]
      assertTrue(back == Right(catalog.data))
    }
  )
