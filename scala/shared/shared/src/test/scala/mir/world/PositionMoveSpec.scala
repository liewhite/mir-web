package mir.world

import mir.core.*
import mir.data.*
import mir.model.*
import mir.protocol.{GameCmd, ServerMsg}
import mir.rules.{EquipPowers, PositionMove, RandomMove, Rng}
import mir.terrain.Terrain
import mir.testkit.TestFiles
import zio.test.*

/** 传送戒指（#1975）：戴着在大地图点哪传到本图哪一格，10 秒一次（原版 m_boTeleport、ObjPlay.pas CmdUserMoveXY）。 */
object PositionMoveSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  private val Ring = ItemName("传送戒指")
  private val Size = 60
  /** 左上角 0..20 一整块是墙，只在 (9..11, 9..11) 挖了一个走不进去的小洞 */
  private def walled: Terrain =
    val flags = new Array[Byte](Size * Size)
    for y <- 0 to 20; x <- 0 to 20 if !(x >= 9 && x <= 11 && y >= 9 && y <= 11) do flags(y * Size + x) = 1
    Terrain.fromFlags(Size, Size, flags)

  private final class Sim(flags: Set[MapFlag] = Set.empty):
    val w = World(catalog, MapDef(MapId("T"), "T", "测试", flags, Size, Size), walled, Rng.seeded(7), UidSource.counter(1_000_000), Millis(0))

    def join(ring: Boolean = true, dura: Int = 5000, name: String = "甲", at: Cell = Cell(30, 30)): Player =
      val d = CharacterData.newbie(catalog, name, Job.Warrior, Sex.Male, UidSource.counter(1000 + name.hashCode.abs.toLong * 100))
      val p = w.player(w.join(d.copy(place = Place(w.mapId, at)))).get
      if ring then
        p.worn(EquipSlot.RingL) = ItemInstance(ItemUid(9), Ring, dura, 5000)
        w.vitals.recalc(p)
      w.flush(): Unit
      p

    /** 发一次传送，返回被拒的原因（传成了为空） */
    def go(p: Player, to: Cell): Vector[String] =
      w.handle(p.id, GameCmd.PositionMove(to))
      w.flush().messages.getOrElse(p.id, Vector.empty).collect { case ServerMsg.Refused(why, _) => why }

  private def map(id: String): MapDef = catalog.map(MapId(id)).getOrElse(throw new AssertionError(s"没有图 $id"))

  def spec = suite("传送戒指（#1975）")(
    test("物品表里传送戒指带「传送」本领，表里冷却 10 秒、点不准时周围 3 格内找") {
      assertTrue(
        catalog.item(Ring).exists(d => EquipPowers.of(d) == Set(EquipPower.Teleport)),
        PositionMove.cooldownMs == 10_000, PositionMove.snapCells == 3
      )
    },
    test("戴着：传到点的那一格，记下冷却") {
      val s = Sim(); val p = s.join()
      val why = s.go(p, Cell(45, 40))
      assertTrue(why.isEmpty, p.cell == Cell(45, 40), p.positionMovedAt.contains(s.w.now))
    },
    test("10 秒内再传：不动，提示还要几秒；过了 10 秒又能传") {
      val s = Sim(); val p = s.join()
      s.go(p, Cell(45, 40)): Unit
      s.w.tick(s.w.now + 3_500)
      val soon = s.go(p, Cell(30, 30))
      val stay = p.cell
      s.w.tick(s.w.now + 7_000)
      val later = s.go(p, Cell(30, 30))
      assertTrue(soon == Vector("7 秒后才能再传送"), stay == Cell(45, 40), later.isEmpty, p.cell == Cell(30, 30))
    },
    test("没戴、或戒指持久 0：不传") {
      val s = Sim(); val a = s.join(ring = false); val b = s.join(dura = 0, name = "乙", at = Cell(35, 35))
      val wa = s.go(a, Cell(45, 40)); val wb = s.go(b, Cell(45, 41))
      assertTrue(wa.nonEmpty, wb.nonEmpty, a.cell == Cell(30, 30), b.cell == Cell(35, 35), a.positionMovedAt.isEmpty)
    },
    test("点的格站不了（墙边、有人）：落到 3 格内最近能站的；点进墙里深处或走不进去的小洞：不传、不算冷却") {
      val s = Sim(); val p = s.join(); val q = s.join(ring = false, name = "乙", at = Cell(45, 40))
      val onPeople = s.go(p, Cell(45, 40))
      val near     = p.cell
      s.w.tick(s.w.now + 11_000)
      val wall = s.go(p, Cell(20, 10)) // 墙块最右一列，右边就是空地
      val byWall = p.cell
      s.w.tick(s.w.now + 11_000)
      val deep = s.go(p, Cell(5, 5))
      val pocket = s.go(p, Cell(10, 10))
      val at = s.w.now
      assertTrue(
        onPeople.isEmpty, near != Cell(45, 40), near.chebyshev(Cell(45, 40)) == 1, q.cell == Cell(45, 40),
        wall.isEmpty, byWall.chebyshev(Cell(20, 10)) == 1, byWall.x == 21,
        deep.nonEmpty, pocket.nonEmpty, p.cell == byWall, p.positionMovedAt.exists(_ < at)
      )
    },
    test("NOPOSITIONMOVE 的图不传（原版）；死了不传") {
      val s = Sim(Set(MapFlag.NoPositionMove)); val p = s.join()
      val t = Sim(); val q = t.join()
      t.w.vitals.strike(None, q, Blow(Defence.Pierce, 100_000)): Unit
      t.w.flush(): Unit
      assertTrue(s.go(p, Cell(45, 40)) == Vector(RandomMove.PositionRefusal), p.cell == Cell(30, 30), q.dead, t.go(q, Cell(45, 40)).nonEmpty)
    },
    test("哪些图不许：试炼房、卧龙山庄、祖玛阁、祖玛七层、祖玛教主之家不许；沃玛教主大殿（只禁随机）、兽人古墓、盟重能用") {
      val barred = List("SL01", "HERO1", "D5061", "D5069", "D5072", "D515")
      val open   = List("D024", "D003", "3", "D2079")
      assertTrue(
        barred.forall(id => RandomMove.positionMoveRefusal(map(id)).contains(RandomMove.PositionRefusal)),
        open.forall(id => RandomMove.positionMoveRefusal(map(id)).isEmpty)
      )
    },
    test("界面上看的「几点起能再传」：传后是 传的时刻 + 10 秒") {
      val s = Sim(); val p = s.join()
      s.w.tick(s.w.now + 1_000)
      s.go(p, Cell(45, 40)): Unit
      assertTrue(PositionMove.readyAt(p.positionMovedAt).contains(Millis(1_000 + 10_000)))
    },
    test("冷却换图带着（Carried 转 JSON 读回来一样；旧的没有这个字段也读得出）") {
      import zio.json.*
      import mir.world.FrozenCodecs.given
      val c = Carried(positionMovedAt = Some(Millis(123)))
      assertTrue(c.toJson.fromJson[Carried] == Right(c), Carried().toJson.replace(""","positionMovedAt":null""", "").fromJson[Carried] == Right(Carried()))
    }
  )
