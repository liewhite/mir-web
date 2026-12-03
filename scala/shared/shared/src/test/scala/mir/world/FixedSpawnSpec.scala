package mir.world

import mir.core.*
import mir.data.*
import mir.model.*
import mir.rules.Rng
import mir.terrain.Terrain
import mir.testkit.TestFiles
import zio.test.*

/** 本服挪过的刷怪点（tools/build_data.py SPAWN_FIXES）。 */
object FixedSpawnSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  private def run(w: World, ms: Int): Unit = (0 until ms by 50).foreach { _ => w.tick(w.now + 50); w.flush(): Unit }

  private val jungle = MapId("12")
  private val center = Cell(175, 246)
  // 用户 12-03 #1614 定固定刷 5 个：正中心 + 四个象限中心附近各一个
  private val spots = Set(center, Cell(85, 128), Cell(262, 125), Cell(87, 375), Cell(262, 375))

  def spec = suite("丛林迷宫鹰卫固定位置刷（#1403 正中心，#1614 加到 5 个）")(
    test("刷怪表：5 个鹰卫刷怪点（正中心附近 (175,246) + 四个象限），各 1 只、半径 2、刷新 15 分钟（原表 60，用户 11-30 改，#1451）") {
      val eagles = mir.tuning.Tables.builtin.spawns.on(jungle).filter(_.monster == MonsterName("鹰卫"))
      val map    = catalog.map(jungle).getOrElse(throw new AssertionError("没有丛林迷宫"))
      assertTrue(
        eagles.map(_.at).toSet == spots,
        eagles.size == spots.size,
        eagles.forall(e => e.radius == 2 && e.count == 1 && e.minutes == 15),
        math.abs(center.x - map.width / 2) <= 5 && math.abs(center.y - map.height / 2) <= 5
      )
    },
    test("开图后 5 个鹰卫各刷在自己刷点两格以内") {
      val map     = catalog.map(jungle).getOrElse(throw new AssertionError("没有丛林迷宫"))
      val terrain = Terrain.fromFlags(map.width, map.height, Array.fill[Byte](map.width * map.height)(0))
      val w       = World(catalog, map, terrain, Rng.seeded(3), UidSource.counter(1_000_000), Millis(0))
      val d       = CharacterData.newbie(catalog, "甲", Job.Warrior, Sex.Male, UidSource.counter(5_000))
      w.join(d.copy(place = Place(w.mapId, Cell(100, 100)))): Unit // 图上有人才刷怪
      run(w, 200) // 刷出来马上看，免得它走开（怪开图后最多 2 秒才开始想）
      val eagles = w.monsters.filter(_.defn.name == MonsterName("鹰卫"))
      assertTrue(
        eagles.size == spots.size,
        spots.forall(s => eagles.exists(m => math.abs(m.cell.x - s.x) <= 2 && math.abs(m.cell.y - s.y) <= 2))
      )
    }
  )
