package mir.world

import mir.core.*
import mir.data.*
import mir.model.*
import mir.rules.{EquipPowers, Revival, Rng}
import mir.terrain.Terrain
import mir.testkit.TestFiles
import zio.test.*

/** 复活戒指（#1735）：血掉到 0 满血站起、每次扣 1 点持久、60 秒一次（原版 ObjBase.pas Run、ItemDamageRevivalRing）。 */
object RevivalSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  private val testMap = MapDef(MapId("T"), "T", "测试", Set.empty, 60, 60)
  private val Ring    = ItemName("复活戒指")

  private final class Sim:
    val w = World(catalog, testMap, Terrain.open(60, 60), Rng.seeded(7), UidSource.counter(1_000_000), Millis(0))

    /** 血 1000、蓝 300 的战士，ring 为真时左手戴复活戒指（持久 dura） */
    def join(ring: Boolean, dura: Int = 5000): Player =
      val d = CharacterData.newbie(catalog, "甲", Job.Warrior, Sex.Male, UidSource.counter(1000))
      val p = w.player(w.join(d.copy(place = Place(w.mapId, Cell(30, 30))))).get
      if ring then
        p.worn(EquipSlot.RingL) = ItemInstance(ItemUid(9), Ring, dura, 5000)
        w.vitals.recalc(p)
      p.stats = p.stats.copy(maxHp = 1000, maxMp = 1000)
      p.hp = 1000; p.mp = 300
      p

    def hit(p: Player): Unit = w.vitals.strike(None, p, Blow(Defence.Pierce, 5000)): Unit

  def spec = suite("复活戒指（#1735）")(
    test("物品表里复活戒指带「复活」本领，表里冷却 60 秒、每次 1 点持久") {
      assertTrue(
        catalog.item(Ring).exists(d => EquipPowers.of(d) == Set(EquipPower.Revive)),
        Revival.cooldownMs == 60_000, Revival.duraMilli == 1000
      )
    },
    test("戴着被打死：不死、血回满、蓝不变，戒指扣 1 点持久") {
      val s = Sim(); val p = s.join(ring = true)
      s.hit(p)
      assertTrue(!p.dead, p.hp == p.stats.maxHp, p.mp == 300, p.worn(EquipSlot.RingL).dura == 4000, p.revivedAt.contains(s.w.now))
    },
    test("60 秒内再被打死就真死，过了 60 秒又能复活") {
      val s = Sim(); val p = s.join(ring = true)
      s.hit(p)
      s.w.tick(s.w.now + 30_000)
      s.hit(p)
      val diedSoon = p.dead
      val t = Sim(); val q = t.join(ring = true)
      t.hit(q)
      t.w.tick(t.w.now + 61_000)
      t.hit(q)
      assertTrue(diedSoon, p.worn(EquipSlot.RingL).dura == 4000, !q.dead, q.worn(EquipSlot.RingL).dura == 3000)
    },
    test("持久扣到 0：这次照样复活，戒指留着但不再生效、不加属性") {
      val s = Sim(); val p = s.join(ring = true, dura = 1000)
      s.hit(p)
      val first = !p.dead && p.worn(EquipSlot.RingL).dura == 0
      s.w.tick(s.w.now + 61_000)
      s.hit(p)
      assertTrue(first, p.dead, p.worn.get(EquipSlot.RingL).exists(_.name == Ring))
    },
    test("没戴、或戒指持久已经是 0：照常死") {
      val s = Sim(); val a = s.join(ring = false)
      s.hit(a)
      val t = Sim(); val b = t.join(ring = true, dura = 0)
      t.hit(b)
      assertTrue(a.dead, b.dead)
    },
    test("冷却换图带着（Carried 转 JSON 读回来一样）") {
      import zio.json.*
      import mir.world.FrozenCodecs.given
      val c = Carried(revivedAt = Some(Millis(123)))
      assertTrue(c.toJson.fromJson[Carried] == Right(c))
    }
  )
