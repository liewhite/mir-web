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
  // 用户 12-03 #1614 定固定刷 5 个；#1619 改成都在正中心原位置、挨着排一排不重叠；12-14 #1978 加到 6 个（右边接一只）
  private val spots = (173 to 178).map(Cell(_, center.y)).toSet

  def spec = suite("丛林迷宫鹰卫固定位置刷（#1403 正中心，#1614 加到 5 个，#1619 5 个挨着刷在正中心，#1978 加到 6 个）")(
    test("刷怪表：6 个鹰卫刷怪点 (173..178,246) 挨着一排，各 1 只、范围 0、刷新 15 分钟（原表 60，用户 11-30 改，#1451）") {
      val eagles = mir.tuning.Tables.builtin.spawns.on(jungle).filter(_.monster == MonsterName("鹰卫"))
      val map    = catalog.map(jungle).getOrElse(throw new AssertionError("没有丛林迷宫"))
      assertTrue(
        eagles.map(_.at).toSet == spots,
        eagles.size == spots.size,
        eagles.forall(e => e.radius == 0 && e.count == 1 && e.minutes == 15),
        math.abs(center.x - map.width / 2) <= 5 && math.abs(center.y - map.height / 2) <= 5
      )
    },
    test("开图后 6 个鹰卫正好刷在这 6 格上，不重叠") {
      val map     = catalog.map(jungle).getOrElse(throw new AssertionError("没有丛林迷宫"))
      val terrain = Terrain.fromFlags(map.width, map.height, Array.fill[Byte](map.width * map.height)(0))
      val w       = World(catalog, map, terrain, Rng.seeded(3), UidSource.counter(1_000_000), Millis(0))
      val d       = CharacterData.newbie(catalog, "甲", Job.Warrior, Sex.Male, UidSource.counter(5_000))
      w.join(d.copy(place = Place(w.mapId, Cell(100, 100)))): Unit // 图上有人才刷怪
      run(w, 200) // 刷出来马上看，免得它走开（怪开图后最多 2 秒才开始想）
      val eagles = w.monsters.filter(_.defn.name == MonsterName("鹰卫"))
      assertTrue(
        eagles.size == spots.size,
        eagles.map(_.cell).toSet == spots
      )
    }
  )
