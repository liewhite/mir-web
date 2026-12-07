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
  private val Rank  = "雇佣祖玛战士"
  private val Tao   = "雇佣祖玛道士"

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
    Targeting.of(summon[BotTactics](BotParams.targeting)).pick(w, b, w.bots.minds(b.id), crew).map(_.id)

  /** 表里现成的雇佣兵档（风格「护主」） */
  private val Hired = "雇佣沃玛战士"

  /** 照 rank 那档的风格，b 这一下想挑谁 */
  private def pickAs(w: World, b: Bot, rank: String): Option[ActorId] =
    given t: BotTactics = BotSquads.tactics(rank)
    Targeting.of(t(BotParams.targeting)).pick(w, b, w.bots.minds(b.id), w.bots.squadOf(b).get.crew).map(_.id)

  /** 不经 Bots、没主人的人机（强盗、猎人这类人身子的人机） */
  private def loneBot(w: World, at: Cell): Bot =
    val d = CharacterData.newbie(catalog, "路过人机", Job.Warrior, Sex.Male, UidSource.counter(515151)).copy(place = Place(w.mapId, at), level = 40)
    val b = w.roster.place(d, Carried()) { (id, cell) =>
      val b = Bot(id, d.name, d.job, d.sex, d.hair, cell, d.dir, w.now)
      b.rank = Some(Rank)
      b
    }
    b.arrivedAt = Millis(-Pk.ArrivalGraceMs)
    b

  private def run(w: World, ms: Long): Unit = (0L until ms by 50L).foreach { _ =>
    w.tick(w.now + 50)
    w.flush(): Unit
  }

  def spec = suite("人机挑目标策略：护主（#1710）")(
    test("档表选风格、风格列选策略：标准列是守点警戒，「护主」列是护主") {
      val std = BotTactics.standard(BotParams.targeting)
      val esc = Tuning.withTables(escortTables)(BotSquads.tactics(Rank)(BotParams.targeting))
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
    test("同一类里换人要过换目标冷却（#1737）：两只怪轮流打主人不来回换，过了冷却才换；更靠前一类出现照样马上换") {
      val w      = world()
      val master = join(w, "主人", Cell(50, 50))
      val b      = hire(w, master, Hired)
      val t      = BotSquads.tactics(Hired)
      val one    = put(w, "半兽人", Cell(52, 50))
      val two    = put(w, "半兽人", Cell(48, 50))
      val mob    = put(w, "半兽人", Cell(50, 53))
      def aim()  = pickAs(w, b, Hired)
      b.hitBy = Some(Grudge(one.id, w.now))
      val first = aim()
      b.hitBy = Some(Grudge(two.id, w.now))
      val held = aim()
      w.bots.minds(b.id).focusSince = Millis(-t(BotParams.switchCooldownMs)) // 世界还在 0 时刻：锁定已过冷却
      val after = aim()
      master.hitBy = Some(Grudge(mob.id, w.now))
      val urgent = aim()
      assertTrue(first.contains(one.id), held.contains(one.id), after.contains(two.id), urgent.contains(mob.id))
    },
    test("主人附近的怪只收怪身子（用户 12-07 #1737）：路过的人机不主动打；它打了主人才打") {
      val w      = world()
      val master = join(w, "主人", Cell(50, 50))
      val b      = hire(w, master, Hired)
      val bandit = loneBot(w, Cell(53, 50))
      val idle   = pickAs(w, b, Hired)
      master.hitBy = Some(Grudge(bandit.id, w.now))
      val hit    = pickAs(w, b, Hired)
      assertTrue(idle.isEmpty, hit.contains(bandit.id))
    },
    test("追杀同一类里也要过冷却（#1737）：两个人轮流打猎人不来回换，目标一出现马上换") {
      val w      = world()
      val hunter = loneBot(w, Cell(50, 50))
      val a      = join(w, "甲", Cell(52, 50))
      val c      = join(w, "丙", Cell(48, 50))
      val target = join(w, "目标", Cell(60, 60))
      var marked = Option.empty[Player]
      val crew = new Crew:
        def watch: Watch                                           = Watch(0, help = 0)
        def post: Post                                             = Post.Roving
        def allies(me: Player): Vector[Player]                     = Vector(me)
        def cover(me: Player): Vector[Player]                      = Vector.empty
        def comrades(w: World, me: Player): Vector[Player]         = Vector(me)
        def disengage(w: World, me: Player)(using BotTactics): Unit = ()
        def errand(w: World, me: Player)(using BotTactics): Errand = Errand.Stay
        def mark: Option[Player]                                   = marked
      given BotTactics = BotTactics.standard
      val mind = BotMind(w.now)
      def aim() = Hunt.pick(w, hunter, mind, crew).map(_.id)
      hunter.hitBy = Some(Grudge(a.id, w.now))
      val first = aim()
      hunter.hitBy = Some(Grudge(c.id, w.now))
      val held = aim()
      marked = Some(target)
      val urgent = aim()
      assertTrue(first.contains(a.id), held.contains(a.id), urgent.contains(target.id))
    },
    test("守点的人机把雇佣兵当宝宝看（用户 12-07 #1737）：雇佣兵打它，就去打雇佣兵的主人（主人站多远都追）") {
      val w      = world()
      val guard  = loneBot(w, Cell(50, 50))
      val master = join(w, "主人", Cell(80, 80))
      val merc   = hire(w, master, Hired)
      w.grid.teleportActor(merc, Cell(52, 50))
      guard.hitBy = Some(Grudge(merc.id, w.now))
      given BotTactics = BotTactics.standard
      val got = Sentry.pick(w, guard, BotMind(w.now), Solo(BotOrder.Hold(Cell(50, 50), Watch(5, help = 0)))).map(_.id)
      assertTrue(got.contains(master.id))
    },
    test("站点表、试炼表引用的档挑目标要是守点警戒（#1737）") {
      def swapped(file: String, from: String, to: String): Either[List[String], Tables] =
        val files = Builtin.files
        val text  = files(file).split("\n", -1)
        val i     = text.indexWhere(l => !l.startsWith("#") && l.split("\t", -1).contains(from))
        Tables.load(files.updated(file, text.updated(i, text(i).split("\t", -1).map(c => if c == from then to else c).mkString("\t")).mkString("\n")), catalog)
      val spot  = swapped("bot-spots.tsv", "护卫", Hired)
      val trial = swapped("trial.tsv", "试炼沃玛战士", Hired)
      assertTrue(
        spot.left.exists(_.exists(e => e.contains("bot-spots.tsv") && e.contains("守点警戒"))),
        trial.left.exists(_.exists(e => e.contains("trial.tsv") && e.contains("守点警戒")))
      )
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
        val leash  = BotSquads.tactics(Rank)(BotParams.escortLeash)
        val mob    = put(w, "半兽人", Cell(50 + leash + 6, 50))
        w.grid.teleportActor(b, Cell(50 + leash + 5, 50))
        mob.hitBy = None
        b.hitBy = Some(Grudge(mob.id, w.now))
        val far = pick(w, b)
        run(w, 4000)
        assertTrue(far.isEmpty, b.cell.chebyshev(master.cell) <= BotSquads.tactics(Rank)(BotParams.followNear) + 1)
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
