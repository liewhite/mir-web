package mir.world

import mir.core.*
import mir.data.*
import mir.model.*
import mir.protocol.*
import mir.rules.{Pk, PetBody, Rng, Summoning}
import mir.terrain.Terrain
import mir.testkit.TestFiles
import zio.test.*

/** 人死了宝宝跟着死（用户 12-01 #1547）：召唤的、诱惑来的、人机的、换图带过来的都死；不给经验、不掉东西、不算 PK。 */
object PetFollowSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  private val open = MapDef(MapId("T"), "T", "测试", Set.empty, 100, 100)

  private def world(map: MapDef = open): World =
    World(catalog, map, Terrain.open(map.width, map.height), Rng.seeded(7), UidSource.counter(1_000_000), Millis(0))

  private def join(w: World, name: String, at: Cell, job: Job = Job.Taoist, carried: Carried = Carried()): Player =
    val d = CharacterData.newbie(catalog, name, job, Sex.Male, UidSource.counter(name.hashCode.abs.toLong * 1000))
    val p = w.player(w.join(d.copy(place = Place(w.mapId, at)), carried)).get
    p.arrivedAt = Millis(-Pk.ArrivalGraceMs)
    p.attackMode = AttackMode.All
    p

  private def put(w: World, name: String, at: Cell): Monster =
    w.spawner.spawnMonster(catalog.monster(MonsterName(name)).getOrElse(throw new AssertionError(name)), None, at, 0).get

  /** 诱惑来的宝宝 */
  private def tame(w: World, master: Player, name: String, at: Cell): Monster =
    val m = put(w, name, at)
    m.adopt(master)
    m.petLevel = 1
    master.followers += m.id
    m

  /** 召唤的宝宝（带召唤加成） */
  private def summon(w: World, master: Player, name: String, at: Cell): Monster =
    val m   = tame(w, master, name, at)
    val how = Summoning(3, 20)
    m.summoning = Some(how)
    w.vitals.shape(m, how.body(m.defn))
    m

  private def slay(w: World, p: Player, by: Option[Actor]): Unit =
    w.vitals.damage(p, 10_000_000, by.map(_.id))

  def spec = suite("人死了宝宝跟着死（#1547）")(
    test("被怪打死：召唤的、诱惑来的宝宝当场都死，主人收到提示，存档不再带，日志记宝宝死了") {
      val w    = world()
      val p    = join(w, "道长", Cell(30, 30))
      val skel = summon(w, p, "变异骷髅", Cell(31, 30))
      val pig  = tame(w, p, "蛤蟆", Cell(32, 30))
      val mob  = put(w, "鸡", Cell(29, 30))
      w.flush(): Unit
      slay(w, p, Some(mob))
      val out  = w.flush()
      val said = out.messages.getOrElse(p.id, Vector.empty).collect { case ServerMsg.Notice(t, _) => t }
      val logs = out.chronicle.collect { case e: Chronicle.PetSlain => e.pet }
      assertTrue(
        p.dead, skel.dead, pig.dead, skel.hp == 0, pig.hp == 0,
        p.followers.isEmpty,
        w.roster.snapshot(p.id).exists(_.pets.isEmpty),
        said.contains("你的宝宝 变异骷髅 死了"), said.contains("你的宝宝 蛤蟆 死了"),
        logs.toSet == Set(MonsterName("变异骷髅"), MonsterName("蛤蟆"))
      )
    },
    test("被别的玩家打死：宝宝跟着死不算他杀的，不给他经验、不加 PK 值（只算杀人那一次），地上不多掉东西") {
      val w   = world()
      val p   = join(w, "道长", Cell(30, 30))
      val k   = join(w, "凶手", Cell(29, 30), Job.Warrior)
      (1 to 3).foreach(i => summon(w, p, "变异骷髅", Cell(30 + i, 31)))
      tame(w, p, "蛤蟆", Cell(31, 29))
      w.flush(): Unit
      val (exp, level, items) = (k.exp, k.level, w.groundItems.size)
      slay(w, p, Some(k))
      val lostByP = w.flush().chronicle.collect { case e: Chronicle.PlayerSlain => e.lost.size }.sum
      assertTrue(
        p.dead, p.followers.isEmpty,
        w.monsters.forall(m => m.master.isEmpty || m.dead),
        k.exp == exp, k.level == level,
        k.pkPoints == Pk.KillPoints,
        w.groundItems.size == items + lostByP
      )
    },
    test("宝宝跟着死时没有凶手：宝宝的归属也作废，打过它的人不拿经验") {
      val w   = world()
      val p   = join(w, "道长", Cell(30, 30))
      val k   = join(w, "路人", Cell(40, 40), Job.Warrior)
      val pig = tame(w, p, "蛤蟆", Cell(31, 30))
      w.vitals.damage(pig, 1, Some(k.id))
      val exp = k.exp
      slay(w, p, None)
      assertTrue(pig.dead, pig.claim.isEmpty, k.exp == exp, k.pkPoints == 0)
    },
    test("换图带过来的宝宝（跟随中）主人死了一样跟着死") {
      val body = PetBody(500, Span(20, 30), Span(11, 12), Span(13, 14))
      val w    = world()
      val d    = CharacterData.newbie(catalog, "道长", Job.Taoist, Sex.Male, UidSource.counter(42))
      val pets = List(
        PetData(MonsterName("神兽"), 400, body, 3, Some(Summoning(3, 20))),
        PetData(MonsterName("蛤蟆"), 300, body, 1, None)
      )
      val p    = w.player(w.join(d.copy(place = Place(w.mapId, Cell(30, 30)), pets = pets))).get
      val got  = p.followers.flatMap(w.actor).collect { case m: Monster => m }.toList
      val mob  = put(w, "鸡", Cell(29, 30))
      slay(w, p, Some(mob))
      assertTrue(got.size == 2, got.forall(_.dead), p.followers.isEmpty, w.roster.snapshot(p.id).exists(_.pets.isEmpty))
    },
    test("别人的宝宝、主人活着的宝宝不受影响") {
      val w   = world()
      val p   = join(w, "道长", Cell(30, 30))
      val q   = join(w, "道友", Cell(50, 50))
      tame(w, p, "蛤蟆", Cell(31, 30))
      val his = summon(w, q, "变异骷髅", Cell(51, 50))
      slay(w, p, None)
      assertTrue(p.dead, !q.dead, !his.dead, q.followers.contains(his.id))
    },
    test("人机死了，它的宝宝也跟着死") {
      val w = world()
      w.bots.muster("试炼沃玛", Cell(70, 70), Watch(guard = 10, help = 15), Some(35), jobs = Some(List(Job.Taoist)))
      val tao = w.characters.collectFirst { case b: Bot if b.job == Job.Taoist => b }.get
      val pet = summon(w, tao, "神兽", tao.cell.step(Dir.Left))
      slay(w, tao, None)
      assertTrue(tao.dead, pet.dead, tao.followers.isEmpty)
    }
  )
