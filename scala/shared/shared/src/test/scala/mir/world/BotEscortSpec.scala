package mir.world

import mir.core.*
import mir.data.*
import mir.model.*
import mir.rules.{BotSquads, BotTactics, Claim, Pk, Rng}
import mir.terrain.Terrain
import mir.testkit.TestFiles
import mir.tuning.{BotParams, BotRankTable, Builtin, Tables, Tuning}
import zio.test.*

/**
 * 人机挑目标拆成可换的策略（#1710）：护主（Bodyguard）+ 跟着主人的组层（Escort）。
 * 雇佣流程是 #1712 的事，这里用 Bots.enlist 直接给主人刷一个跟着他的人机，风格列 targeting 写「护主」。
 * 守点警戒（Sentry）是原 BotAi.watch 原样搬过去的：固定种子 89 个场面（#1714 那套）逐 250 毫秒比对过，逐字一样（#1710 评论）。
 */
object BotEscortSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog = Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)
  private val field = MapDef(MapId("T"), "T", "测试", Set.empty, 100, 100)
  private val Rank  = "试炼祖玛战士"
  private val Tao   = "试炼祖玛道士"

  /** 打法表加一列「护主」（targeting = 护主，其余照标准），两档试炼祖玛用它 */
  private lazy val escortTables: Tables =
    val good  = Builtin.files
    val style = good.updated(BotParams.File, good(BotParams.File).split("\n", -1).map { line =>
      val c = line.split("\t", -1)
      if line.startsWith("#") || line.trim.isEmpty then line
      else if c.head == "键" then (c.take(2) ++ Array("护主") ++ c.drop(2)).mkString("\t")
      else (c.take(2) ++ Array(if c.head == "targeting" then "护主" else "") ++ c.drop(2)).mkString("\t")
    }.mkString("\n"))
    val lines = style(BotRankTable.File).split("\n", -1)
    val head  = lines.find(l => !l.startsWith("#") && l.trim.nonEmpty).get.split("\t", -1)
    val i     = head.indexOf("风格")
    val files = style.updated(BotRankTable.File, lines.map { l =>
      val c = l.split("\t", -1)
      if c.head == Rank || c.head == Tao then c.updated(i, "护主").mkString("\t") else l
    }.mkString("\n"))
    Tables.load(files, catalog).fold(e => throw new AssertionError(e.mkString("；")), identity)

  private def world(): World =
    val w = World(catalog, field, Terrain.open(100, 100), Rng.seeded(11), UidSource.counter(1_000_000), Millis(0))
    w.monsters.filter(_.master.isEmpty).foreach(w.remove)
    w

  private def join(w: World, name: String, at: Cell, mode: AttackMode = AttackMode.All): Player =
    val d = CharacterData.newbie(catalog, name, Job.Warrior, Sex.Male, UidSource.counter(name.hashCode.abs.toLong * 1000))
    val p = w.player(w.join(d.copy(place = Place(w.mapId, at), level = 40))).get
    p.stats = p.stats.copy(maxHp = 100_000)
    p.hp = 100_000
    p.arrivedAt = Millis(-Pk.ArrivalGraceMs)
    p.attackMode = mode
    p

  private def hire(w: World, master: Player, rank: String = Rank, job: Job = Job.Warrior): Bot =
    val b = w.bots.enlist(rank, job, master, Watch(0, help = 0), Some(40)).get
    b.arrivedAt = Millis(-Pk.ArrivalGraceMs)
    b

  private def put(w: World, name: String, at: Cell): Monster =
    w.spawner.spawnMonster(catalog.monster(MonsterName(name)).getOrElse(throw new AssertionError(name)), None, at, 0).get

  /** 让 b 这一下想挑谁（不走世界，只看挑目标策略） */
  private def pick(w: World, b: Bot): Option[ActorId] =
    given BotTactics = BotSquads.tactics(Rank)
    val crew = w.bots.squadOf(b).get.crew
    Targeting.of(summon[BotTactics].Aim).pick(w, b, w.bots.minds(b.id), crew).map(_.id)

  private def run(w: World, ms: Long): Unit = (0L until ms by 50L).foreach { _ =>
    w.tick(w.now + 50)
    w.flush(): Unit
  }

  def spec = suite("人机挑目标策略：护主（#1710）")(
    test("档表选风格、风格列选策略：标准列是守点警戒，「护主」列是护主") {
      val std = BotTactics.standard.Aim
      val esc = Tuning.withTables(escortTables)(BotSquads.tactics(Rank).Aim)
      assertTrue(std == mir.tuning.BotAim.Sentry, esc == mir.tuning.BotAim.Bodyguard)
    },
    test("按顺序挑：主人附近的怪 → 主人的目标 → 打自己的 → 打主人的，前面一类出现了马上换（不等冷却）") {
      Tuning.withTables(escortTables) {
        val w      = world()
        val master = join(w, "主人", Cell(50, 50))
        val b      = hire(w, master)
        b.hp = b.maxHp
        val near   = put(w, "半兽人", Cell(51, 53))
        val first  = pick(w, b)
        val aimed  = put(w, "半兽人", Cell(46, 50))
        val biter  = put(w, "半兽人", Cell(55, 55))
        val bully  = put(w, "半兽人", Cell(57, 50))
        master.engaged = Some(Engaged(aimed.id, w.now))
        val second = pick(w, b)
        b.hitBy = Some(Grudge(biter.id, w.now))
        val third  = pick(w, b)
        master.hitBy = Some(Grudge(bully.id, w.now))
        val fourth = pick(w, b)
        assertTrue(first.contains(near.id), second.contains(aimed.id), third.contains(biter.id), fourth.contains(bully.id))
      }
    },
    test("打人看主人的攻击模式：路人打主人，主人和平模式不碰他，全体模式就打他") {
      Tuning.withTables(escortTables) {
        val w      = world()
        val master = join(w, "主人", Cell(50, 50), AttackMode.Peace)
        val other  = join(w, "路人", Cell(52, 52))
        val b      = hire(w, master)
        master.hitBy = Some(Grudge(other.id, w.now))
        val peace = pick(w, b)
        master.attackMode = AttackMode.All
        val all = pick(w, b)
        assertTrue(peace.isEmpty, all.contains(other.id))
      }
    },
    test("不打别人已归属的怪；主人自己的、队友的照打") {
      Tuning.withTables(escortTables) {
        val w      = world()
        val master = join(w, "主人", Cell(50, 50))
        val other  = join(w, "路人", Cell(70, 70))
        val b      = hire(w, master)
        val mob    = put(w, "半兽人", Cell(52, 50))
        mob.claim = Some(Claim(other.id, w.now))
        val theirs = pick(w, b)
        mob.claim = Some(Claim(master.id, w.now))
        val ours = pick(w, b)
        assertTrue(theirs.isEmpty, ours.contains(mob.id))
      }
    },
    test("离主人超过拴绳就放下目标走回主人身边（不瞬移回刷出点）") {
      Tuning.withTables(escortTables) {
        val w      = world()
        val master = join(w, "主人", Cell(50, 50))
        val b      = hire(w, master)
        val leash  = BotSquads.tactics(Rank).EscortLeash
        val mob    = put(w, "半兽人", Cell(50 + leash + 6, 50))
        w.grid.teleportActor(b, Cell(50 + leash + 5, 50))
        mob.hitBy = None
        b.hitBy = Some(Grudge(mob.id, w.now))
        val far = pick(w, b)
        run(w, 4000)
        assertTrue(far.isEmpty, b.cell.chebyshev(master.cell) <= BotSquads.tactics(Rank).FollowNear + 1)
      }
    },
    test("真打起来：跟着主人把附近的怪打死，经验归主人") {
      Tuning.withTables(escortTables) {
        val w      = world()
        val master = join(w, "主人", Cell(50, 50), AttackMode.Peace)
        val b      = hire(w, master)
        val mob    = put(w, "半兽人", Cell(53, 52))
        val exp0   = master.exp
        run(w, 15_000)
        assertTrue(mob.isDead, master.exp.value > exp0.value)
      }
    },
    test("跟着主人的组层：同伴（加血给谁）是自己和主人，替主人记仇、不替别的雇主的人机记；道士给主人加血") {
      Tuning.withTables(escortTables) {
        val w      = world()
        val master = join(w, "主人", Cell(50, 50))
        val boss2  = join(w, "另一个雇主", Cell(53, 50))
        val tao    = hire(w, master, Tao, Job.Taoist)
        val other  = hire(w, boss2)
        val crew   = w.bots.squadOf(tao).get.crew
        run(w, 100)
        master.hp = master.maxHp / 2
        // 治愈术是慢慢回的：看期间主人身上有没有挂上治愈回血
        val healed = (1 to 60).exists { _ =>
          run(w, 50)
          (master.mendingLeft > 0)
        }
        assertTrue(
          crew.allies(tao).map(_.id).toSet == Set(tao.id, master.id),
          crew.comrades(w, tao).map(_.id) == Vector(master.id),
          !crew.comrades(w, tao).exists(_.id == other.id),
          healed
        )
      }
    }
  )
