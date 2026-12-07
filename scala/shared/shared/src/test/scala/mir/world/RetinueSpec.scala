package mir.world

import mir.core.*
import mir.data.*
import mir.model.*
import mir.protocol.*
import mir.rules.{Pk, Rng, Side}
import mir.terrain.Terrain
import mir.testkit.TestFiles
import zio.test.*

/**
 * 随从通用化（#1709）：人机也能有主人（雇佣兵的底子，不经雇佣、测试里直接挂上），规矩和宝宝一样只问背后的主人：
 * 站主人那边、主人和队友打不到它、杀怪经验给主人、杀人 PK 记主人、被打死不给经验不掉东西、主人死了跟着死、拴绳、传送和换图跟着走。
 */
object RetinueSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  private val open = MapDef(MapId("T"), "T", "测试", Set.empty, 100, 100)
  private val far  = MapDef(MapId("U"), "U", "测试二", Set.empty, 100, 100)

  /** 只有一队的组队 */
  private def party(names: String*): Company = n => if names.contains(n) then names.toVector else Vector.empty

  private def world(map: MapDef = open, company: Company = Company.Alone): World =
    World(catalog, map, Terrain.open(map.width, map.height), Rng.seeded(7), UidSource.counter(1_000_000), Millis(0), company)

  private def join(w: World, name: String, at: Cell, mode: AttackMode = AttackMode.All): Player =
    val d = CharacterData.newbie(catalog, name, Job.Warrior, Sex.Male, UidSource.counter(name.hashCode.abs.toLong * 1000))
    val p = w.player(w.join(d.copy(place = Place(w.mapId, at)))).get
    p.stats = p.stats.copy(maxHp = 100_000)
    p.hp = 100_000
    p.arrivedAt = Millis(-Pk.ArrivalGraceMs)
    p.attackMode = mode
    p

  /** 放一个 rank 档的人机，挂到 master 名下 */
  private def retain(w: World, master: Player, rank: String, job: Job, at: Cell): Bot =
    w.bots.muster(rank, at, Watch(12, 15), Some(40), Some(List(job)))
    val b = w.characters.collect { case b: Bot if b.master.isEmpty => b }.head
    b.arrivedAt = Millis(-Pk.ArrivalGraceMs)
    w.retinue.bind(b, master)
    b

  private def put(w: World, name: String, at: Cell): Monster =
    w.spawner.spawnMonster(catalog.monster(MonsterName(name)).getOrElse(throw new AssertionError(name)), None, at, 0).get

  /** 必中、不扣防的一下 */
  private def hit(w: World, by: Actor, t: Actor, n: Int): StrikeResult = w.vitals.strike(Some(by), t, Blow(Defence.Pierce, n))

  private def run(w: World, ms: Long): Vector[Departure] =
    (0L until ms by 50L).toVector.flatMap { _ =>
      w.tick(w.now + 50)
      w.flush().departures
    }

  def spec = suite("随从通用化：有主人的人机（#1709）")(
    test("站主人那一边：主人（和平）和队友（编组）打不到它，旁人（全体）打得到；它不把主人当敌人，野怪把它当敌人") {
      val w      = world(company = party("主人", "队友"))
      val master = join(w, "主人", Cell(50, 50), AttackMode.Peace)
      val mate   = join(w, "队友", Cell(51, 51), AttackMode.Group)
      val other  = join(w, "路人", Cell(49, 51), AttackMode.All)
      val bot    = retain(w, master, "试炼祖玛", Job.Warrior, Cell(52, 50))
      val mob    = put(w, "半兽人", Cell(53, 53))
      assertTrue(
        bot.allegiance == Pilot.Person, bot.look.side(catalog.isGuard).contains(Side.Players),
        bot.look.master.contains(master.id), w.retinue.ownerOf(bot).contains(master),
        !w.canAttack(master, bot), !w.canAttack(mate, bot), w.canAttack(other, bot),
        !w.isEnemy(bot, master), !w.isEnemy(bot, mate), !w.isEnemy(bot, other),
        w.isEnemy(mob, bot), w.isEnemy(bot, mob)
      )
    },
    test("护主：主人正打着谁、或主人挨了谁的打，它就去打那人；主人的攻击模式不许打的不打") {
      val w      = world()
      val master = join(w, "主人", Cell(50, 50))
      val other  = join(w, "路人", Cell(49, 51))
      val bot    = retain(w, master, "试炼祖玛", Job.Warrior, Cell(52, 50))
      val calm   = !w.isEnemy(bot, other)
      master.engaged = Some(Engaged(other.id, w.now))
      val hunted = w.isEnemy(bot, other)
      master.attackMode = AttackMode.Peace
      val peace = !w.isEnemy(bot, other)
      assertTrue(calm, hunted, peace)
    },
    test("它杀怪：经验给主人（照归属），它自己不涨") {
      val w      = world()
      val master = join(w, "主人", Cell(50, 50))
      val bot    = retain(w, master, "试炼祖玛", Job.Warrior, Cell(52, 50))
      val mob    = put(w, "半兽人", Cell(53, 50))
      val (me, it) = (master.exp, bot.exp)
      hit(w, bot, mob, 100_000): Unit
      assertTrue(mob.isDead, master.exp.value > me.value, bot.exp == it)
    },
    test("它杀人：PK 值记在主人身上（主人在打那人时它护主杀的），凶手类别算玩家") {
      val w      = world()
      val master = join(w, "主人", Cell(50, 50))
      val victim = join(w, "路人", Cell(53, 51))
      val bot    = retain(w, master, "试炼祖玛", Job.Warrior, Cell(52, 50))
      master.engaged = Some(Engaged(victim.id, w.now))
      victim.hp = 1
      hit(w, bot, victim, 10): Unit
      assertTrue(victim.isDead, master.pkPoints == Pk.KillPoints, bot.pkPoints == 0)
    },
    test("被旁人打死：不给经验、不掉东西（同宝宝），从主人的随从名单里拿掉") {
      val w      = world()
      val master = join(w, "主人", Cell(50, 50))
      val other  = join(w, "路人", Cell(53, 51))
      val bot    = retain(w, master, "试炼祖玛", Job.Warrior, Cell(52, 50))
      val worn   = bot.worn.size
      hit(w, other, bot, 1): Unit
      hit(w, other, bot, 10_000_000): Unit
      run(w, 500): Unit
      assertTrue(bot.isDead, worn > 0, other.exp == Exp.zero, w.groundItems.isEmpty, !master.followers.contains(bot.id))
    },
    test("主人死了它跟着死，它带着的宝宝也跟着死；不给谁经验") {
      val w      = world()
      val master = join(w, "主人", Cell(50, 50))
      val bot    = retain(w, master, "试炼祖玛", Job.Taoist, Cell(52, 50))
      val pets   = w.retinue.petsOf(bot)
      val mob    = put(w, "半兽人", Cell(51, 50))
      val camps  = pets.forall(_.bond.exists(_.camp == Pilot.Person)) && pets.forall(p => w.retinue.ownerOf(p).contains(master))
      master.hp = 1
      hit(w, mob, master, 10): Unit
      assertTrue(pets.nonEmpty, camps, master.isDead, bot.isDead, pets.forall(_.isDead), master.followers.isEmpty, bot.followers.isEmpty)
    },
    test("跟着主人走：离太远瞬移回身边、同图传送跟过去、换图跟到新图（装备血量照旧、宝宝一起来、认回主人）") {
      val w      = world()
      val master = join(w, "主人", Cell(10, 10))
      val bot    = retain(w, master, "试炼祖玛", Job.Taoist, Cell(12, 10))
      w.grid.teleportActor(master, Cell(80, 80))
      // 瞬移回主人身后（之后怎么走是大脑的事，#1710）：一步步推进，看有没有一下子到了主人身边
      val leashed = (1 to 40).exists { _ =>
        run(w, 50): Unit
        bot.cell.chebyshev(master.cell) <= 2
      }
      w.roster.transfer(master, Place(w.mapId, Cell(30, 70)))
      val moved = bot.cell.chebyshev(master.cell) <= 2
      bot.hp = bot.hp - 7
      val (hp, worn, name, pets) = (bot.hp, bot.worn.toMap, bot.charName, w.retinue.petsOf(bot).size)
      w.roster.transfer(master, Place(far.id, Cell(20, 20)))
      val d  = w.flush().departures.find(_.player == master.id).get
      val gone = !w.present(bot) && w.characters.forall(_.id == master.id) && w.monsters.forall(_.master.isEmpty)
      val w2 = world(far)
      val m2 = w2.player(w2.join(d.data, d.carried)).get
      val b2 = w2.characters.collectFirst { case b: Bot => b }.get
      assertTrue(
        leashed, moved, gone, d.carried.retainers.size == 1,
        b2.charName == name, b2.hp == hp, b2.worn.toMap == worn, b2.master.contains(m2.id), m2.followers.contains(b2.id),
        b2.cell.chebyshev(m2.cell) <= 3, b2.allegiance == Pilot.Person, w2.retinue.petsOf(b2).size == pets, pets > 0,
        w2.retinue.petsOf(b2).forall(p => w2.retinue.ownerOf(p).contains(m2)), w2.bots.squadOf(b2).isDefined
      )
    }
  )
