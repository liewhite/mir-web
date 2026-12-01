package mir.world

import mir.core.*
import mir.data.*
import mir.model.*
import mir.rules.Rng
import mir.terrain.Terrain
import mir.testkit.TestFiles
import mir.tuning.{Builtin, SpawnTable, Tables, Tuning}
import zio.test.*

/** 刷怪表 spawns.tsv 不重启换（#1528）：新加的马上刷、删掉的不再补、改了的下一次补怪起按新的。 */
object SpawnRetuneSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  /** 祖玛教主之家 */
  private lazy val map: MapDef = catalog.map(MapId("D515")).get
  private val Bull = MonsterName("祖玛教主")
  private val Hen  = MonsterName("鸡")

  private def world(): World =
    World(catalog, map, Terrain.open(map.width, map.height), Rng.seeded(1), UidSource.counter(1_000_000), Millis(0))

  private def run(w: World, ms: Int): Unit = (0 until ms by 50).foreach { _ => w.tick(w.now + 50); w.flush(): Unit }

  private def withPlayer(w: World): Unit =
    val d = CharacterData.newbie(catalog, "甲", Job.Warrior, Sex.Male, UidSource.counter(5_000))
    w.join(d.copy(place = Place(w.mapId, Cell(map.width / 2, map.height / 2)))): Unit

  /** 内置表的刷怪表改一下（只解码，不和爆率表对：删刷怪点时爆率表单写那张图的行也得删，这里不管） */
  private def tables(edit: String => String): Tables =
    Tables.decode(Builtin.files.updated(SpawnTable.File, edit(Builtin.files(SpawnTable.File))))
      .fold(e => throw new AssertionError(e.mkString("；")), identity)

  private def bullLine: String = Builtin.files(SpawnTable.File).split("\n").find(l => l.startsWith("D515\t") && l.contains(s"\t${Bull.value}\t")).get

  private def alive(w: World, m: MonsterName): Vector[Monster] = w.monsters.filter(x => x.defn.name == m && !x.dead && x.spawn.isDefined).toVector

  def spec = suite("刷怪表热换（#1528）")(
    test("新加的刷怪点换表后马上刷满") {
      val w = world()
      withPlayer(w)
      run(w, 3000)
      val t = tables(_ + s"D515\t\t${Hen.value}\t20\t20\t3\t4\t5\t\n")
      Tuning.withTables(t) {
        w.retune()
        run(w, 100)
      }
      val hens = alive(w, Hen)
      assertTrue(hens.size == 4, hens.forall(_.spawn.contains(SpawnKey(0, Hen, Cell(20, 20)))))
    },
    test("删掉的刷怪点不再补，刷出来的怪留着；加回来接着认") {
      val w = world()
      withPlayer(w)
      run(w, 3000)
      val boss = alive(w, Bull).head
      val key  = boss.spawn.get
      val gone = tables(_.replace(bullLine + "\n", ""))
      val (stays, refill, spots, none) = Tuning.withTables(gone) {
        w.retune()
        run(w, 1000)
        val stays = alive(w, Bull) == Vector(boss)
        w.vitals.damage(boss, boss.hp + 1, None)
        run(w, 1000)
        (stays, w.spawner.nextRefill(key), w.bossSpots.exists(_.monster == Bull), alive(w, Bull).isEmpty)
      }
      w.retune() // 换回内置表：这个刷怪点又在了，马上补
      run(w, 100)
      assertTrue(stays, refill.isEmpty, !spots, none, alive(w, Bull).size == 1, w.spawner.nextRefill(key).isDefined)
    },
    test("改了只数、间隔：认得出的刷怪点不马上补，间隔改短的下次补怪时刻提前，只数下一次补怪起按新的") {
      val w = world()
      withPlayer(w)
      run(w, 3000)
      val boss = alive(w, Bull).head
      val key  = boss.spawn.get
      w.vitals.damage(boss, boss.hp + 1, None)
      run(w, 100)
      val before = w.spawner.nextRefill(key).get
      val cells  = bullLine.split("\t", -1)
      val edited = tables(_.replace(bullLine, cells.updated(6, "2").updated(7, "1").mkString("\t")))
      val (after, bulls) = Tuning.withTables(edited) {
        w.retune()
        val next = w.spawner.nextRefill(key)
        run(w, 61_000)
        (next, alive(w, Bull).size)
      }
      assertTrue(before > w.now, after.exists(at => at < before && at <= Millis(3100 + 60_000)), bulls == 2)
    }
  )
