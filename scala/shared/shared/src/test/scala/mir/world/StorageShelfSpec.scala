package mir.world

import mir.core.*
import mir.data.*
import mir.model.*
import mir.protocol.*
import mir.rules.{Pk, Rng, Shelves}
import mir.terrain.Terrain
import mir.testkit.TestFiles
import zio.test.*

/** 仓库分页（#1961）：建页、改名、删页、挪页，同名可叠的只在同一页并叠，存档能读回、退回旧版东西不丢。 */
object StorageShelfSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  private val open = MapDef(MapId("T"), "T", "测试", Set.empty, 60, 60)

  private def world(): World =
    World(catalog, open, Terrain.open(open.width, open.height), Rng.seeded(7), UidSource.counter(1_000_000), Millis(0))

  private def newbie(name: String): CharacterData =
    CharacterData.newbie(catalog, name, Job.Warrior, Sex.Male, UidSource.counter(name.hashCode.abs.toLong * 1000))

  private def join(w: World, d: CharacterData): Player =
    val p = w.player(w.join(d.copy(place = Place(w.mapId, Cell(30, 30))))).get
    p.arrivedAt = Millis(-Pk.ArrivalGraceMs)
    p

  /** 发一条指令，返回被拒的原因 */
  private def cmd(w: World, p: Player, c: GameCmd): Vector[String] =
    w.handle(p.id, c)
    w.flush().messages.getOrElse(p.id, Vector.empty).collect { case ServerMsg.Refused(why, _) => why }

  private def shelve(w: World, p: Player, op: ShelfOp): Vector[String] = cmd(w, p, GameCmd.Shelve(op))

  /** 各页：名字 → (物品名, 个数) */
  private def layout(p: Player): List[(String, List[(String, Int)])] =
    p.storage.shelves.map(s => s.name -> s.items.map(it => it.name.value -> it.count))

  /** 一叠能叠的药（新角色快捷栏第一格） */
  private def potions(p: Player): ItemInstance = p.belt.flatten.find(_.count > 1).get

  private def put(w: World, p: Player, uid: ItemUid, n: Int, shelf: Option[String]): Vector[String] =
    cmd(w, p, GameCmd.Deposit(StorageAccess.Pocket, uid, Some(n), shelf))

  def spec = suite("仓库分页（#1961）")(
    test("存进指定页；同名药只在同一页里并叠，别的页另起一叠") {
      val w   = world()
      val p   = join(w, newbie("甲"))
      val pot = potions(p)
      val r   = List(
        shelve(w, p, ShelfOp.Add("药品")),
        put(w, p, pot.uid, 1, None),
        put(w, p, pot.uid, 1, Some("药品")),
        put(w, p, pot.uid, 1, Some("药品"))
      ).flatten
      val n = pot.name.value
      assertTrue(r.isEmpty, layout(p) == List(Shelf.Default -> List(n -> 1), "药品" -> List(n -> 2)))
    },
    test("存进没有的页被拒，东西还在身上") {
      val w   = world()
      val p   = join(w, newbie("甲"))
      val pot = potions(p)
      val r   = put(w, p, pot.uid, 1, Some("没有"))
      assertTrue(r == Vector("仓库里没有「没有」页"), p.storage.isEmpty, p.belt.flatten.exists(_.uid == pot.uid))
    },
    test("页名：去掉首尾空白，不能空、不能重名、不能叫默认、不能超字数；页数到上限不能再建") {
      val w = world()
      val p = join(w, newbie("甲"))
      val ok   = shelve(w, p, ShelfOp.Add("  小极品 "))
      val empty = shelve(w, p, ShelfOp.Add("   "))
      val dup   = shelve(w, p, ShelfOp.Add("小极品"))
      val dflt  = shelve(w, p, ShelfOp.Add(Shelf.Default))
      val long  = shelve(w, p, ShelfOp.Add("一二三四五"))
      (p.storage.names.size until Shelves.max).foreach(i => shelve(w, p, ShelfOp.Add(s"页$i")): Unit)
      val full  = shelve(w, p, ShelfOp.Add("再来"))
      assertTrue(
        ok.isEmpty, p.storage.names.take(2) == List(Shelf.Default, "小极品"),
        empty == Vector("页名不能是空的"), dup == Vector("已经有叫「小极品」的页了"), dflt == Vector("已经有叫「默认」的页了"),
        long == Vector(s"页名最多 ${Shelves.nameMax} 个字"),
        p.storage.names.size == Shelves.max, full == Vector(s"仓库最多 ${Shelves.max} 页")
      )
    },
    test("页名不许看不见的字（#1968）：零宽空格、方向符、换行、控制字符都拒；中文、表情照常") {
      val bad = List("药\u200b", "\u200d药", "药\u202e品", "药\n品", "药\u0007品", "药\u2028品")
      val good = List("药品", "小极品😀", "A 页")
      assertTrue(
        bad.forall(n => Shelves.name(n, Nil) == Left("页名里有看不见的字符")),
        good.forall(n => Shelves.name(n, Nil) == Right(n))
      )
    },
    test("改名：自建页能改（可以改回同名），默认页不能；改名后按旧名存被拒") {
      val w = world()
      val p = join(w, newbie("甲"))
      shelve(w, p, ShelfOp.Add("药")): Unit
      val same  = shelve(w, p, ShelfOp.Rename("药", "药"))
      val ok    = shelve(w, p, ShelfOp.Rename("药", "药品"))
      val fixed = shelve(w, p, ShelfOp.Rename(Shelf.Default, "杂物"))
      val gone  = put(w, p, potions(p).uid, 1, Some("药"))
      assertTrue(same.isEmpty, ok.isEmpty, p.storage.names == List(Shelf.Default, "药品"),
        fixed == Vector("「默认」页不能改名、删除"), gone == Vector("仓库里没有「药」页"))
    },
    test("挪页：整叠挪过去，并进那页的同名一叠；挪到没有的页、挪不在仓库的东西被拒") {
      val w   = world()
      val p   = join(w, newbie("甲"))
      val pot = potions(p)
      shelve(w, p, ShelfOp.Add("药品")): Unit
      put(w, p, pot.uid, 1, Some("药品")): Unit
      put(w, p, pot.uid, 2, None): Unit
      val inDefault = p.storage.shelves.head.items.head
      val r     = shelve(w, p, ShelfOp.Move(inDefault.uid, "药品"))
      val none  = shelve(w, p, ShelfOp.Move(inDefault.uid, "没有"))
      val stray = shelve(w, p, ShelfOp.Move(ItemUid(424242L), "药品"))
      assertTrue(r.isEmpty, layout(p) == List(Shelf.Default -> Nil, "药品" -> List(pot.name.value -> 3)),
        none == Vector("仓库里没有「没有」页"), stray == Vector("仓库里没有这件物品"))
    },
    test("删页：东西退回默认页（同名药并进默认页那一叠），一件不少；默认页删不掉") {
      val w   = world()
      val p   = join(w, newbie("甲"))
      val pot = potions(p)
      val sword = p.worn.get(EquipSlot.Weapon).get
      cmd(w, p, GameCmd.Unequip(EquipSlot.Weapon)): Unit
      shelve(w, p, ShelfOp.Add("杂")): Unit
      put(w, p, pot.uid, 1, None): Unit
      put(w, p, pot.uid, 2, Some("杂")): Unit
      put(w, p, sword.uid, 1, Some("杂")): Unit
      val r     = shelve(w, p, ShelfOp.Remove("杂"))
      val fixed = shelve(w, p, ShelfOp.Remove(Shelf.Default))
      assertTrue(r.isEmpty, fixed == Vector("「默认」页不能改名、删除"),
        layout(p) == List(Shelf.Default -> List(pot.name.value -> 3, sword.name.value -> 1)))
    },
    test("取一叠里的几个：剩下的留在原页") {
      val w   = world()
      val p   = join(w, newbie("甲"))
      val pot = potions(p)
      shelve(w, p, ShelfOp.Add("药品")): Unit
      put(w, p, pot.uid, 3, Some("药品")): Unit
      val stored = p.storage.shelves(1).items.head
      val r = cmd(w, p, GameCmd.Withdraw(StorageAccess.Pocket, stored.uid, Some(1)))
      assertTrue(r.isEmpty, layout(p) == List(Shelf.Default -> Nil, "药品" -> List(pot.name.value -> 2)))
    },
    test("存档读回各页（空页也在）；存档的物品单子是全部东西，退回不认分页的旧版一件不少") {
      val w   = world()
      val p   = join(w, newbie("甲"))
      val pot = potions(p)
      List("药品", "空页").foreach(n => shelve(w, p, ShelfOp.Add(n)): Unit)
      put(w, p, pot.uid, 1, None): Unit
      put(w, p, pot.uid, 2, Some("药品")): Unit
      val saved = w.roster.snapshot(p.id).get
      val again = join(world(), saved.copy(name = "乙"))
      val old   = join(world(), saved.copy(name = "丙", shelves = Nil))
      val n     = pot.name.value
      assertTrue(
        saved.storage.map(_.count).sum == 3, saved.shelves.map(_.name) == List("药品", "空页"),
        layout(again) == List(Shelf.Default -> List(n -> 1), "药品" -> List(n -> 2), "空页" -> Nil),
        // 旧版只认一张单子：同名并成一叠
        layout(old) == List(Shelf.Default -> List(n -> 3))
      )
    },
    test("读存档：和默认页同名、重复的页名不认（东西留在默认页），同一编号写在两页里归第一页") {
      val a  = ItemInstance(ItemUid(1L), ItemName("木剑"), 1, 1)
      val b  = a.copy(uid = ItemUid(2L))
      val c  = a.copy(uid = ItemUid(3L))
      val tags = List(ShelfTag(Shelf.Default, List(a.uid)), ShelfTag("甲页", List(b.uid)), ShelfTag("乙页", List(b.uid, c.uid)), ShelfTag("甲页", List(c.uid)))
      val st = StorageBox()
      st.load(List(a, b, c), tags)
      assertTrue(st.names == List(Shelf.Default, "甲页", "乙页"), st.shelfOf(a.uid).contains(Shelf.Default),
        st.shelfOf(b.uid).contains("甲页"), st.shelfOf(c.uid).contains("乙页"))
    }
  )
