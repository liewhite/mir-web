package mir.world

import mir.auto.Pilot
import mir.core.*
import mir.data.*
import mir.model.*
import mir.protocol.*
import mir.rules.{EquipPowers, Rng}
import mir.terrain.Terrain
import mir.testkit.TestFiles
import mir.view.ViewState
import zio.test.*

/** 隐身戒指（#2089）：戴着一直隐身，怪不主动找（看穿隐身的怪除外），出手不现身，挨打的怪照原版还手，摘下就没。 */
object HideRingSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  private val testMap = MapDef(MapId("T"), "T", "测试", Set.empty, 60, 60)
  private val Ring    = ItemName("隐身戒指")
  private val Home    = Cell(30, 30)

  private final class Sim:
    val w = World(catalog, testMap, Terrain.open(60, 60), Rng.seeded(7), UidSource.counter(1_000_000), Millis(0))

    /** 血很厚的战士，ring 为真时左手戴隐身戒指（持久 dura） */
    def join(ring: Boolean, dura: Int = 4000): Player =
      val d = CharacterData.newbie(catalog, "甲", Job.Warrior, Sex.Male, UidSource.counter(1000))
      val p = w.player(w.join(d.copy(place = Place(w.mapId, Home)))).get
      if ring then p.worn(EquipSlot.RingL) = ItemInstance(ItemUid(9), Ring, dura, 4000)
      p.stats = p.stats.copy(maxHp = 100_000)
      p.hp = 100_000
      p

    /** 在 p 右边一格放一只怪（血加厚打不死、攻击加到 200 好看出挨没挨打） */
    def put(name: String): Monster =
      val m = w.spawner.spawnMonster(catalog.monster(MonsterName(name)).getOrElse(throw new AssertionError(name)), None, Home.copy(x = Home.x + 1), 0).get
      m.maxHpNow = 100_000
      m.hp = 100_000
      m.dc = Span(200, 200)
      m

    /** 推进 ms 毫秒，返回期间 p 挨打的总伤害 */
    def run(ms: Int, p: Player): Int =
      (0 until ms by 50).map { _ =>
        w.tick(w.now + 50)
        w.flush().messages.getOrElse(p.id, Vector.empty).collect { case ServerMsg.Damage(t, n, _) if t == p.id => n }.sum
      }.sum

  def spec = suite("隐身戒指（#2089）")(
    test("物品表里隐身戒指带「隐身」本领") {
      assertTrue(catalog.item(Ring).exists(d => EquipPowers.of(d) == Set(EquipPower.Hide)))
    },
    test("戴着：看不穿隐身的怪贴身也不打；摘下后就来打") {
      val s = Sim(); val p = s.join(ring = true)
      s.put("多钩猫")
      val hidden = s.run(10_000, p)
      p.worn.remove(EquipSlot.RingL): Unit
      val after = s.run(30_000, p) // 怪逛远了要走回来，多给点时间
      assertTrue(hidden == 0, after > 0)
    },
    test("没戴、或戒指持久用完：照常挨打") {
      val s = Sim(); val a = s.join(ring = false)
      s.put("多钩猫")
      val t = Sim(); val b = t.join(ring = true, dura = 0)
      t.put("多钩猫")
      assertTrue(!s.w.conditions.invisible(a), !t.w.conditions.invisible(b), s.run(10_000, a) > 0, t.run(10_000, b) > 0)
    },
    test("看穿隐身的怪照样打") {
      val s = Sim(); val p = s.join(ring = true)
      s.put("半兽勇士")
      assertTrue(s.run(10_000, p) > 0)
    },
    test("戴着打怪不现身，挨打的怪照原版还手") {
      val s = Sim(); val p = s.join(ring = true)
      val m = s.put("多钩猫")
      p.stats = p.stats.copy(hit = 1000) // 准确拉满，一刀必中
      s.w.handle(p.id, GameCmd.Attack(Dir.Right, Some(m.id)))
      val hit = m.hp < m.maxHp && m.target.contains(p.id)
      assertTrue(hit, s.run(10_000, p) > 0, s.w.conditions.invisible(p))
    },
    test("自己这边：戴着就算隐身（画半透明、不自动放隐身术）") {
      val on  = ViewState(worn = Map(EquipSlot.RingR -> ItemInstance(ItemUid(1), Ring, 4000, 4000)))
      val off = ViewState(worn = Map(EquipSlot.RingR -> ItemInstance(ItemUid(1), Ring, 0, 4000)))
      assertTrue(Pilot.selfHidden(on, catalog, Millis(0)), !Pilot.selfHidden(off, catalog, Millis(0)), !Pilot.selfHidden(ViewState(), catalog, Millis(0)))
    }
  )
