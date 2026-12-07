package mir.world

import mir.core.*
import mir.data.*
import mir.model.*
import mir.rules.{BotTactics, Pk, Rng}
import mir.terrain.Terrain
import mir.testkit.TestFiles
import zio.test.*

/**
 * 人机分两层（#1714）：个人打法层 BotAi 只经组层 Crew 知道同伴、警戒和没目标时去哪，不认识 Bots 的组（Squad）。
 * 这里的人机不经 Bots 刷出、不在任何组里，由测试直接拿一个 Crew 驱动 BotAi.think。
 * 搬前搬后行为一样：固定种子把 89 个场面（#1709 的 79 个，加站点组巡逻/换路线/换回守点、试炼房对手）逐 250 毫秒比对过（#1714 评论），这里不另存对照值。
 */
object BotLayersSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog = Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)
  private val field = MapDef(MapId("T"), "T", "测试", Set.empty, 100, 100)

  private def world(): World =
    val w = World(catalog, field, Terrain.open(100, 100), Rng.seeded(5), UidSource.counter(1_000_000), Millis(0))
    w.monsters.filter(_.master.isEmpty).foreach(w.remove)
    w

  private def person(w: World, name: String, at: Cell): Player =
    val d = CharacterData.newbie(catalog, name, Job.Warrior, Sex.Male, UidSource.counter(name.hashCode.abs.toLong * 1000))
    val p = w.player(w.join(d.copy(place = Place(w.mapId, at), level = 40))).get
    p.stats = p.stats.copy(maxHp = 30_000)
    p.hp = 30_000
    p.arrivedAt = Millis(-Pk.ArrivalGraceMs)
    p

  /** 不经 Bots、不进任何组的道士人机：会 skills，包裹里带一叠护身符，照「试炼赤月道士」那档的风格打 */
  private def loneTaoist(w: World, at: Cell, skills: List[Skill]): Bot =
    val d = CharacterData.newbie(catalog, "单干道士", Job.Taoist, Sex.Male, UidSource.counter(424242)).copy(place = Place(w.mapId, at), level = 45)
    val b = w.roster.place(d, Carried()) { (id, cell) =>
      val b = Bot(id, d.name, d.job, d.sex, d.hair, cell, d.dir, w.now)
      b.rank = Some("试炼赤月道士")
      b
    }
    b.skills ++= skills.map(s => LearnedSkill(s.id, 3, 0, None))
    b.bag(0) = w.newItem(ItemName("护身符(大)")).map(_.copy(count = 50))
    w.vitals.restore(b, Hp(Int.MaxValue), Mp(Int.MaxValue))
    b.arrivedAt = Millis(-Pk.ArrivalGraceMs)
    b

  /** 跑 ms 毫秒：每 50 毫秒世界走一步，人机照 crew 想一次 */
  private def drive(w: World, b: Bot, crew: Crew, ms: Long): Unit =
    val mind = BotMind(w.now)
    (0L until ms by 50L).foreach { _ =>
      BotAi.think(w, b, mind, crew)
      w.tick(w.now + 50)
      w.flush(): Unit
    }

  def spec = suite("人机分两层（#1714）")(
    test("个人打法层不要组也能单独驱动：单人组层（Solo）守着一个点，警戒圈里的人用火符打") {
      val w   = world()
      val foe = person(w, "路人", Cell(50, 50))
      val b   = loneTaoist(w, Cell(55, 50), List(Skill.SoulFireBall))
      drive(w, b, Solo(BotOrder.Hold(Cell(55, 50), Watch(10, help = 0))), 5000)
      assertTrue(w.bots.squadOf(b).isEmpty, foe.hp < 30_000, b.cell.chebyshev(Cell(55, 50)) <= 10)
    },
    test("道士护身符用完（#1737）：攻击魔法放不出，在施法距离内也走上去砍，不站桩等") {
      val w   = world()
      val foe = person(w, "路人", Cell(50, 50))
      val b   = loneTaoist(w, Cell(55, 50), List(Skill.SoulFireBall))
      // 包裹里、左手镯位的护符全拿掉
      b.bag.indices.foreach(i => if b.bag(i).exists(it => catalog.item(it.name).exists(_.kind.isInstanceOf[ItemKind.Amulet])) then b.bag(i) = None)
      b.worn.remove(EquipSlot.BraceletL): Unit
      val skillUsable = Combat.affordable(w, b, Skill.SoulFireBall)
      drive(w, b, Solo(BotOrder.Hold(Cell(55, 50), Watch(10, help = 0))), 3000)
      assertTrue(!skillUsable, b.cell.chebyshev(foe.cell) <= 1)
    },
    test("同伴只听组层的：换一个把路人算作同伴的组层，道士就给他加血；警戒中心放远了就不打他") {
      val w      = world()
      val friend = person(w, "朋友", Cell(50, 50))
      friend.hp = 10_000
      val b      = loneTaoist(w, Cell(52, 50), List(Skill.Healing, Skill.SoulFireBall))
      val crew = new Crew:
        def watch: Watch                                           = Watch(0, help = 0)
        def post: Post                                             = Post.Fixed(Cell(5, 5))
        def allies(me: Player): Vector[Player]                     = Vector(me, friend)
        def cover(me: Player): Vector[Player]                      = Vector.empty
        def comrades(w: World, me: Player): Vector[Player]         = Vector(me)
        def disengage(w: World, me: Player)(using BotTactics): Unit = ()
        def errand(w: World, me: Player)(using BotTactics): Errand = Errand.Stay
        def mark: Option[Player]                                   = None
      drive(w, b, crew, 3000)
      assertTrue(w.bots.squadOf(b).isEmpty, friend.hp > 10_000 || (friend.mendingLeft > 0), b.cell == Cell(52, 50))
    }
  )
