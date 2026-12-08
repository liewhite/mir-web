package mir.world

import mir.core.*
import mir.data.*
import mir.model.*
import mir.rules.{PetBody, Rates, Rng, Summoning, Ward}
import mir.terrain.Terrain
import mir.testkit.TestFiles
import mir.world.FrozenCodecs.given
import zio.json.*
import zio.test.*

/** 停服快照（#1279）：一张图拍下来、转成 JSON 再接到新开的图上，野怪、boss 血量、地上的东西、刷怪计时都在，不多刷也不复制。 */
object FrozenSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  /** 有 boss 刷怪点的一张图 */
  private lazy val bossMap: MapDef =
    mir.tuning.Tables.builtin.spawns.rows.find(s => Rates.rankOf(s.monster) == MonsterRank.Boss && catalog.monster(s.monster).isDefined)
      .flatMap(s => catalog.map(s.map)).getOrElse(throw new AssertionError("数据表里没有 boss 刷怪点"))

  private def world(start: Millis, seed: Long): World =
    World(catalog, bossMap, Terrain.open(bossMap.width, bossMap.height), Rng.seeded(seed), UidSource.counter(1_000_000), start)

  /** bossMap 上第一个刷得出怪的刷怪点 */
  private def firstSpot: (SpawnKey, mir.tuning.SpawnDef) =
    Spawner.keyed(mir.tuning.Tables.builtin.spawns.on(bossMap.id)).find((_, s) => catalog.monster(s.monster).isDefined).get

  private def run(w: World, ms: Int): Unit = (0 until ms by 50).foreach { _ => w.tick(w.now + 50); w.flush(): Unit }

  /** 各刷怪点活着的野怪数 */
  private def census(w: World): Map[SpawnKey, Int] =
    w.monsters.filter(m => !m.dead && m.master.isEmpty).flatMap(_.spawn).groupBy(identity).view.mapValues(_.size).toMap

  def spec = suite("停服快照")(
    test("一张图：活着的野怪（含半血 boss）、地上的东西和掉落保护、刷怪计时原样接上；接上后不立刻补怪") {
      val w1 = world(Millis(0), 1)
      val d  = CharacterData.newbie(catalog, "甲", Job.Warrior, Sex.Male, UidSource.counter(5_000))
      val pid = w1.join(d.copy(place = Place(w1.mapId, Cell(bossMap.width / 2, bossMap.height / 2))))
      run(w1, 3000) // 有人才推进：刷怪点补满
      val boss = w1.monsters.find(m => Rates.rankOf(m.defn.name) == MonsterRank.Boss && m.spawn.isDefined).get
      w1.vitals.setMaxHp(boss, boss.maxHp, Some(boss.maxHp / 2))
      val sword = w1.newItem(ItemName("木剑")).get
      w1.dropAt(Cell(10, 10), Loot.Item(sword), Some("甲"))
      w1.dropAt(Cell(12, 10), Loot.Coins(Gold(123)))
      w1.leave(pid): Unit
      val before  = census(w1)
      val bossAt  = (boss.cell, boss.hp, boss.spawn)
      val refill  = boss.spawn.flatMap(w1.spawner.nextRefill)
      val frozen  = w1.freeze()
      val decoded = frozen.toJson.fromJson[FrozenMap]

      val w2 = world(w1.now + 5_000, 2)
      val restored = decoded.map(w2.thaw)
      val boss2    = w2.monsters.find(m => m.spawn == boss.spawn && m.cell == boss.cell)
      val items    = w2.groundItems.toVector.map(g => (g.cell, g.loot, g.ward)).toSet
      // 有人进图推进几秒：刷怪点不会因为「开图」再补一遍
      w2.join(d.copy(place = Place(w2.mapId, Cell(bossMap.width / 2, bossMap.height / 2)))): Unit
      run(w2, 3000)
      assertTrue(
        decoded == Right(frozen),
        frozen.monsters.size == before.values.sum,
        restored == Right(Thawed(before.values.sum, 2, 0)),
        boss2.map(m => (m.cell, m.hp, m.spawn)).contains(bossAt),
        boss.spawn.flatMap(w2.spawner.nextRefill) == refill,
        items == Set(
          (Cell(10, 10), Loot.Item(sword), Some(Ward("甲", Millis(3000 + 60_000)))),
          (Cell(12, 10), Loot.Coins(Gold(123)), None)
        ),
        census(w2) == before
      )
    },
    test("#1528 之前的快照（存的是 game.json 全表下标，字段名 index）：按先后换成第几个，活着的怪、死了的 boss 的刷新时刻照样接上") {
      val w1 = world(Millis(0), 1)
      val d  = CharacterData.newbie(catalog, "甲", Job.Warrior, Sex.Male, UidSource.counter(5_000))
      val pid = w1.join(d.copy(place = Place(w1.mapId, Cell(bossMap.width / 2, bossMap.height / 2))))
      run(w1, 3000)
      val boss = w1.monsters.find(m => Rates.rankOf(m.defn.name) == MonsterRank.Boss && m.spawn.isDefined).get
      w1.vitals.damage(boss, boss.hp + 1, None)
      run(w1, 1000)
      w1.leave(pid): Unit
      val before = census(w1)
      val refill = boss.spawn.flatMap(w1.spawner.nextRefill)
      // 旧快照：同种同位置的刷怪点存的是全表下标（先后不变、数不连续），JSON 字段名是 index
      def global(k: SpawnKey) = k.copy(nth = k.nth * 3 + 500)
      val f   = w1.freeze()
      val old = f.copy(monsters = f.monsters.map(m => m.copy(spawn = global(m.spawn))), refills = f.refills.map(r => r.copy(spawn = global(r.spawn))))
      val oldJson = old.toJson.replace("\"nth\":", "\"index\":")
      val w2 = world(w1.now + 5_000, 2)
      oldJson.fromJson[FrozenMap].map(w2.thaw): Unit
      assertTrue(
        !oldJson.contains("\"nth\""),
        refill.exists(_ > w2.now),
        boss.spawn.flatMap(w2.spawner.nextRefill) == refill,
        census(w2) == before
      )
    },
    test("matchSlots：按怪和位置认，同种同位置的按先后对上；本图删掉的认不出") {
      val a  = Cell(1, 1)
      val b  = Cell(2, 2)
      val m  = MonsterName("甲怪")
      val n  = MonsterName("乙怪")
      val frozen  = List(SpawnKey(10, m, a), SpawnKey(11, m, a), SpawnKey(12, n, b), SpawnKey(13, n, a))
      val present = List(SpawnKey(20, m, a), SpawnKey(21, m, a), SpawnKey(22, n, b))
      assertTrue(Spawner.matchSlots(frozen, present) == Map(frozen(0) -> present(0), frozen(1) -> present(1), frozen(2) -> present(2)))
    },
    test("认不出的刷怪点（数据表改过）的怪丢掉、计时不改；数据表里没有的物品丢掉") {
      val w  = world(Millis(0), 1)
      val bogus = SpawnKey(0, MonsterName("没有这种怪"), Cell(1, 1))
      val f = FrozenMap(
        List(FrozenMonster(bogus, Cell(5, 5), Dir.Down, 10)),
        List(FrozenGround(Cell(3, 3), Loot.Item(ItemInstance(ItemUid(9), ItemName("没有这件"), 1, 1)), Millis(0), None)),
        List(FrozenRefill(bogus, Millis(999_999)))
      )
      assertTrue(w.thaw(f) == Thawed(0, 0, 0), w.spawner.nextRefill(bogus).isEmpty)
    },
    test("数据表把刷怪点只数改少了：只放回新的只数") {
      val w = world(Millis(0), 1)
      val (key, s) = firstSpot
      val extra = (0 until s.count + 3).toList.map(n => FrozenMonster(key, Cell(2 + n % 50, 2 + n / 50), Dir.Down, 1))
      assertTrue(w.thaw(FrozenMap(extra, Nil, Nil)) == Thawed(s.count, 0, 0))
    },
    test("数据表把刷新间隔改短了（#1437）：快照里更晚的补怪时刻提前到「现在 + 新间隔」，更早的照旧") {
      val (key, s) = firstSpot
      val interval = s.minutes * 60_000L
      /** 快照里这个刷怪点的补怪时刻是 at，接上后的补怪时刻 */
      def thawed(at: Millis): Option[Millis] =
        val w = world(Millis(1_000), 1)
        w.thaw(FrozenMap(Nil, Nil, List(FrozenRefill(key, at)))): Unit
        w.spawner.nextRefill(key)
      assertTrue(
        thawed(Millis(1_000) + interval + 3 * 3_600_000L).contains(Millis(1_000) + interval),
        thawed(Millis(6_000)).contains(Millis(6_000))
      )
    },
    test("角色带的（宝宝、状态、药、PK 计时）转成 JSON 再读回来一样") {
      val c = Carried(
        pets = List(PetData(MonsterName("神兽"), 321, PetBody(500, Span(10, 20), Span(3, 4), Span(5, 6)), 2, Some(Summoning(3, 40)))),
        statuses = List(Timed(Status.Shielded(3), Millis(77)), Timed(Status.Poisoned(PoisonKind.Green, 5, Millis(10), None), Millis(88)),
          Timed(Status.Brawler, Millis(99))),
        refill = Some(Refilling(mir.rules.Refill.Pools(50, 30, 120), Millis(55))),
        pkDecayAt = Some(Millis(66))
      )
      assertTrue(c.toJson.fromJson[Carried] == Right(c))
    },
    test("#1728 之前的快照：没回完的药是 potions 一串，读得进来、作废") {
      val old = """{"statuses":[],"potions":[{"hpPerTick":5,"mpPerTick":3,"ticksLeft":4,"next":55}],"pkDecayAt":66}"""
      assertTrue(old.fromJson[Carried].map(c => (c.refill, c.pkDecayAt)) == Right((None, Some(Millis(66)))))
    },
    test("#1373 之前的快照：魔法盾没有已挡量，读成 0") {
      assertTrue("""{"Shielded":{"level":3}}""".fromJson[Status] == Right(Status.Shielded(3, 0)))
    },
    test("#1764 之前的快照：麻痹没有字段，读成挨打不醒的；狮子吼吓住的（带被吓前忙到的时刻）转成 JSON 再读回来一样（#1775）") {
      val scared: Status = Status.Paralyzed(Some(Millis(1234)))
      assertTrue(
        """{"Paralyzed":{}}""".fromJson[Status] == Right(Status.Paralyzed(None)),
        scared.toJson.fromJson[Status] == Right(scared)
      )
    }
  )
