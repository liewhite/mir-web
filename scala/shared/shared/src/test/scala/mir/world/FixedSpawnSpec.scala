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
  private val spot   = Cell(320, 465)

  def spec = suite("丛林迷宫鹰卫固定位置刷（#1403）")(
    test("刷怪表：只有一个鹰卫刷怪点，在 (320,465) 半径 2，离白日门进来的落点不到 15 格；只数、刷新时间照原表") {
      val eagles  = catalog.data.spawns.filter(s => s.map == jungle && s.monster == MonsterName("鹰卫"))
      val landing = catalog.data.routes.find(r => r.from.value == "11" && r.to == jungle).map(r => Cell(r.tx, r.ty))
      assertTrue(
        eagles.size == 1,
        eagles.head.at == spot,
        eagles.head.radius == 2,
        eagles.head.count == 1,
        eagles.head.minutes == 60,
        landing.exists(l => math.max(math.abs(l.x - spot.x), math.abs(l.y - spot.y)) < 15)
      )
    },
    test("开图后鹰卫刷在 (320,465) 两格以内") {
      val map     = catalog.map(jungle).getOrElse(throw new AssertionError("没有丛林迷宫"))
      val terrain = Terrain.fromFlags(map.width, map.height, Array.fill[Byte](map.width * map.height)(0))
      val w       = World(catalog, map, terrain, Rng.seeded(3), UidSource.counter(1_000_000), Millis(0))
      val d       = CharacterData.newbie(catalog, "甲", Job.Warrior, Sex.Male, UidSource.counter(5_000))
      w.join(d.copy(place = Place(w.mapId, Cell(100, 100)))): Unit // 图上有人才刷怪
      run(w, 200) // 刷出来马上看，免得它走开（怪开图后最多 2 秒才开始想）
      val eagles = w.monsters.filter(_.defn.name == MonsterName("鹰卫"))
      assertTrue(
        eagles.size == 1,
        eagles.forall(m => math.abs(m.cell.x - spot.x) <= 2 && math.abs(m.cell.y - spot.y) <= 2)
      )
    }
  )
