package mir.world

import mir.core.*
import mir.data.*
import mir.model.*
import mir.rules.{ManaGuard, Rng}
import mir.terrain.Terrain
import mir.testkit.TestFiles
import zio.test.*

/** 护身戒指（#1731）：掉血前先扣蓝，每 1 点血扣 1.5 点蓝，蓝不够的部分折回血扣（原版 DamageHealth）。 */
object ManaGuardSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  private val testMap = MapDef(MapId("T"), "T", "测试", Set.empty, 60, 60)
  private val Ring    = ItemName("护身戒指")

  private final class Sim:
    val w = World(catalog, testMap, Terrain.open(60, 60), Rng.seeded(7), UidSource.counter(1_000_000), Millis(0))

    /** 血 1000、蓝 mp 的战士，ring 为真时左手戴护身戒指（持久 dura） */
    def join(mp: Int, ring: Boolean, dura: Int = 5000): Player =
      val d = CharacterData.newbie(catalog, "甲", Job.Warrior, Sex.Male, UidSource.counter(1000))
      val p = w.player(w.join(d.copy(place = Place(w.mapId, Cell(30, 30))))).get
      if ring then p.worn(EquipSlot.RingL) = ItemInstance(ItemUid(9), Ring, dura, 5000)
      p.stats = p.stats.copy(maxHp = 1000, maxMp = 1000)
      p.hp = 1000; p.mp = mp
      p

  def spec = suite("护身戒指（#1731）")(
    test("物品表里护身戒指带「护身」本领") {
      assertTrue(catalog.item(Ring).exists(d => mir.rules.EquipPowers.of(d) == Set(EquipPower.ManaGuard)))
    },
    test("扣法照原版：蓝够只扣蓝（伤害 × 1.5，四舍五入），不够扣光蓝、余下 ÷ 1.5 扣血") {
      assertTrue(
        ManaGuard.split(10, 100) == ManaGuard.Split(15, 0),
        ManaGuard.split(7, 100) == ManaGuard.Split(11, 0), // 10.5 → 11
        ManaGuard.split(10, 15) == ManaGuard.Split(15, 0),
        ManaGuard.split(10, 6) == ManaGuard.Split(6, 6), // 15 − 6 = 9，9 ÷ 1.5 = 6
        ManaGuard.split(10, 0) == ManaGuard.Split(0, 10),
        ManaGuard.split(0, 100) == ManaGuard.Split(0, 0)
      )
    },
    test("戴着挨打：先扣蓝；蓝扣光后照常掉血") {
      val s = Sim(); val p = s.join(mp = 100, ring = true)
      s.w.vitals.strike(None, p, Blow(Defence.Pierce, 40)): Unit
      val (hp1, mp1) = (p.hp, p.mp)
      s.w.vitals.strike(None, p, Blow(Defence.Pierce, 40)): Unit
      val (hp2, mp2) = (p.hp, p.mp)
      s.w.vitals.strike(None, p, Blow(Defence.Pierce, 40)): Unit
      assertTrue(hp1 == 1000, mp1 == 40, hp2 == 1000 - 13, mp2 == 0, p.hp == 1000 - 13 - 40, p.mp == 0) // 第二下 60 − 40 = 20，20 ÷ 1.5 ≈ 13
    },
    test("毒发掉血也先扣蓝") {
      val s = Sim(); val p = s.join(mp = 100, ring = true)
      s.w.vitals.damage(p, 10, None, interrupt = false, struck = false)
      assertTrue(p.hp == 1000, p.mp == 85)
    },
    test("没戴、或戒指持久用完：照常掉血不扣蓝") {
      val s = Sim(); val a = s.join(mp = 100, ring = false)
      s.w.vitals.strike(None, a, Blow(Defence.Pierce, 40)): Unit
      val t = Sim(); val b = t.join(mp = 100, ring = true, dura = 0)
      t.w.vitals.strike(None, b, Blow(Defence.Pierce, 40)): Unit
      assertTrue(a.hp == 960, a.mp == 100, b.hp == 960, b.mp == 100)
    }
  )
