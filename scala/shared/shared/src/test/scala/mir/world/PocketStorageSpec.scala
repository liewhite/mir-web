package mir.world

import mir.core.*
import mir.data.*
import mir.model.*
import mir.protocol.*
import mir.rules.{Pk, PocketStorage, Rng}
import mir.terrain.Terrain
import mir.testkit.TestFiles
import zio.test.*

/** 随身仓库（#1487）：哪儿都能存取，打中别的玩家或挨打之后 calmMs 内不行，换图躲不掉。 */
object PocketStorageSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  private val open = MapDef(MapId("T"), "T", "测试", Set.empty, 60, 60)

  private def world(): World =
    World(catalog, open, Terrain.open(open.width, open.height), Rng.seeded(7), UidSource.counter(1_000_000), Millis(0))

  private def join(w: World, name: String, at: Cell): Player =
    val d = CharacterData.newbie(catalog, name, Job.Warrior, Sex.Male, UidSource.counter(name.hashCode.abs.toLong * 1000))
    val p = w.player(w.join(d.copy(place = Place(w.mapId, at)))).get
    p.stats = p.stats.copy(maxHp = 100_000)
    p.hp = 100_000
    p.arrivedAt = Millis(-Pk.ArrivalGraceMs)
    p.attackMode = AttackMode.All
    p

  private def run(w: World, ms: Long): Unit = (0L until ms by 50L).foreach { _ => w.tick(w.now + 50); w.flush(): Unit }

  /** 发一条指令，返回被拒的原因 */
  private def cmd(w: World, p: Player, c: GameCmd): Vector[String] =
    w.handle(p.id, c)
    w.flush().messages.getOrElse(p.id, Vector.empty).collect { case ServerMsg.Refused(why, _) => why }

  private def hit(w: World, by: Actor, t: Actor): StrikeResult = w.vitals.strike(Some(by), t, Blow(Defence.Pierce, 10))

  def spec = suite("随身仓库（#1487）")(
    test("不用找 NPC 就能存取，和 NPC 那里是同一个仓库") {
      val w  = world()
      val p  = join(w, "甲", Cell(30, 30))
      val it = p.belt.flatten.head
      val r1 = cmd(w, p, GameCmd.Deposit(StorageAccess.Pocket, it.uid))
      val stored = p.storage.toList
      val r2 = cmd(w, p, GameCmd.Withdraw(StorageAccess.Pocket, it.uid))
      assertTrue(r1.isEmpty, stored == List(it), r2.isEmpty, p.storage.isEmpty, (p.belt.iterator ++ p.bag.iterator).flatten.contains(it))
    },
    test("挨打、打中别的玩家后 calmMs 内存取都被拒，提示剩几秒；旁观的不受影响；过了就行") {
      val w  = world()
      val a  = join(w, "甲", Cell(30, 30))
      val b  = join(w, "乙", Cell(31, 30))
      val c  = join(w, "丙", Cell(40, 40))
      val hitOk = hit(w, a, b).isInstanceOf[StrikeResult.Wounded]
      val itA = a.belt.flatten.head
      val itB = b.belt.flatten.head
      val itC = c.belt.flatten.head
      val ra = cmd(w, a, GameCmd.Deposit(StorageAccess.Pocket, itA.uid))
      val rb = cmd(w, b, GameCmd.Deposit(StorageAccess.Pocket, itB.uid))
      val rc = cmd(w, c, GameCmd.Deposit(StorageAccess.Pocket, itC.uid))
      val keptAB = a.storage.isEmpty && b.storage.isEmpty
      run(w, PocketStorage.calmMs - 1000)
      val rbLate = cmd(w, b, GameCmd.Deposit(StorageAccess.Pocket, itB.uid))
      run(w, 1000)
      val rbAfter = cmd(w, b, GameCmd.Deposit(StorageAccess.Pocket, itB.uid))
      assertTrue(
        PocketStorage.calmMs == 10_000L,
        hitOk,
        ra == Vector("刚打过架，10 秒后才能用随身仓库"), rb == ra, keptAB,
        rc.isEmpty, c.storage.toList == List(itC),
        rbLate == Vector("刚打过架，1 秒后才能用随身仓库"),
        rbAfter.isEmpty, b.storage.toList == List(itB)
      )
    },
    test("被怪打也算；发给自己的界面状态、换图带走的都有打架的时刻") {
      val w  = world()
      val p  = join(w, "甲", Cell(30, 30))
      val m  = w.spawner.spawnMonster(catalog.monster(MonsterName("鸡")).get, None, Cell(31, 30), 0).get
      hit(w, m, p): Unit
      val it = p.belt.flatten.head
      val r  = cmd(w, p, GameCmd.Deposit(StorageAccess.Pocket, it.uid))
      val view = w.visibility.selfView(p).status.brawlAt
      assertTrue(
        r.nonEmpty, view.contains(w.now),
        w.roster.carriedOf(p.id).flatMap(_.brawlAt).contains(w.now),
        PocketStorage.refusal(view, w.now + PocketStorage.calmMs).isEmpty
      )
    }
  )
