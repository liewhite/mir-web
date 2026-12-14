package mir.world

import mir.core.*
import mir.data.*
import mir.model.*
import mir.rules.{BotSquads, BotTactics, Claim, Kin, Pk, Rng}
import mir.terrain.Terrain
import mir.testkit.TestFiles
import mir.tuning.{BotParams, BotRuleParams, Tuning}
import zio.test.*

/**
 * 人机挑目标拆成可换的策略（#1710）：护主（Bodyguard）+ 跟着主人的组层（Escort）。
 * 雇佣流程是 #1712 的事，这里用 Bots.enlist 直接给主人刷一个跟着他的人机；#1743 起挑目标策略由来路定（跟着主人的护主），打法表里没有 targeting 了。
 * 守点警戒（Sentry）是原 BotAi.watch 原样搬过去的：固定种子 89 个场面（#1714 那套）逐 250 毫秒比对过，逐字一样（#1710 评论）。
 */
object BotEscortSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog = Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)
  private val field = MapDef(MapId("T"), "T", "测试", Set.empty, 100, 100)
  private val Rank  = "雇佣祖玛"
  private val Tao   = "雇佣祖玛"

  private def world(company: Company = Company.Alone): World =
    val w = World(catalog, field, Terrain.open(100, 100), Rng.seeded(11), UidSource.counter(1_000_000), Millis(0), company)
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
    val b = w.bots.enlist(rank, job, master, Some(40)).get
    b.arrivedAt = Millis(-Pk.ArrivalGraceMs)
    b

  private def put(w: World, name: String, at: Cell): Monster =
    w.spawner.spawnMonster(catalog.monster(MonsterName(name)).getOrElse(throw new AssertionError(name)), None, at, 0).get

  /** 让 b 这一下想挑谁（不走世界，只看组层给的挑目标策略） */
  private def pick(w: World, b: Bot): Option[ActorId] = pickAs(w, b, Rank)

  /** 表里现成的另一档雇佣兵 */
  private val Hired = "雇佣沃玛"

  /** 照 rank 那档的风格，b 这一下想挑谁 */
  private def pickAs(w: World, b: Bot, rank: String): Option[ActorId] =
    given BotTactics = BotSquads.tactics(rank)
    w.bots.squadOf(b).get.crew.aim.pickNow(w, b, w.bots.minds(b.id)).map(_.id)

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
    test("挑目标策略由来路定（#1743）：跟着主人的护主，放下的一组守点警戒") {
      val w      = world()
      val master = join(w, "主人", Cell(50, 50))
      val b      = hire(w, master)
      w.bots.muster("护卫", Cell(20, 20), Watch(5, help = 5), Some(40))
      val guard = w.characters.collect { case g: Bot if g.id != b.id => g }.head
      assertTrue(
        w.bots.squadOf(b).get.crew.aim == Bodyguard,
        w.bots.squadOf(guard).get.crew.aim.isInstanceOf[Sentry]
      )
    },
    test("按价值挑（#1851，原 #1708 的先后写成价值）：主人附近的怪 < 主人的目标（过了冷却才换）< 打主人的（冷却里也马上换）") {
      val w      = world()
      val master = join(w, "主人", Cell(50, 50))
      val b      = hire(w, master)
      val t      = BotSquads.tactics(Rank)
      w.grid.teleportActor(b, Cell(50, 51))
      b.hp = b.maxHp
      val mind   = w.bots.minds(b.id)
      val near   = put(w, "半兽人", Cell(50, 53))
      val first  = pick(w, b)
      val aimed  = put(w, "半兽人", Cell(48, 51))
      master.engaged = Some(Engaged(aimed.id, w.now))
      val settled = pick(w, b)
      mind.focusSince = Millis(-t(BotParams.switchCooldownMs)) // 世界还在 0 时刻：锁定已过冷却
      val second = pick(w, b)
      val bully  = put(w, "半兽人", Cell(52, 51))
      w.vitals.strike(Some(bully), master, Blow(Defence.Pierce, 5)): Unit
      val third = pick(w, b)
      assertTrue(first.contains(near.id), settled.contains(near.id), second.contains(aimed.id), third.contains(bully.id))
    },
    test("同样打了主人的两只轮流打，不来回换（#1737、#1851 防被遛）；打主人的冷却里也马上换过去") {
      val w      = world()
      val master = join(w, "主人", Cell(50, 50))
      val b      = hire(w, master, Hired)
      w.grid.teleportActor(b, Cell(50, 51))
      val one    = put(w, "半兽人", Cell(52, 51))
      val two    = put(w, "半兽人", Cell(48, 51))
      val mob    = put(w, "半兽人", Cell(50, 53))
      def aim()  = pickAs(w, b, Hired)
      def hit(m: Monster, v: Player) = w.vitals.strike(Some(m), v, Blow(Defence.Pierce, 5)): Unit
      hit(one, b)
      val first = aim()
      hit(two, b)
      val held = aim()
      hit(one, b); hit(two, b)
      val still = aim()
      hit(mob, master)
      val urgent = aim()
      assertTrue(first.contains(one.id), held.contains(one.id), still.contains(one.id), urgent.contains(mob.id))
    },
    test("打主人的硬盖过打分（#1860，#1708「打主人的排第一、冷却里也马上回头」）：战士正贴身砍怪，5 格外有怪打主人马上回头，不被距离折扣压过") {
      val w      = world()
      val master = join(w, "主人", Cell(50, 50))
      val b      = hire(w, master, Hired)
      w.grid.teleportActor(b, Cell(50, 51))
      val mob    = put(w, "半兽人", Cell(50, 52))
      // 贴身的怪一直在打雇佣兵（威胁高、走过去不用时间）
      (1 to 5).foreach(_ => w.vitals.strike(Some(mob), b, Blow(Defence.Pierce, 50)): Unit)
      val first  = pickAs(w, b, Hired)
      val bully  = put(w, "半兽人", Cell(55, 50))
      w.vitals.strike(Some(bully), master, Blow(Defence.Pierce, 1)): Unit
      val turned = pickAs(w, b, Hired)
      assertTrue(first.contains(mob.id), turned.contains(bully.id))
    },
    test("主人附近的怪只收怪身子（用户 12-07 #1737）：路过的人机不主动打；它打了主人才打") {
      escortBotsAs("还手") { // 「还手」这一档（#1962 起表里可选，雇佣兵列默认主动打）
        val w      = world()
        val master = join(w, "主人", Cell(50, 50))
        val b      = hire(w, master, Hired)
        val bandit = loneBot(w, Cell(53, 50))
        val idle   = pickAs(w, b, Hired)
        w.houses.note(master, bandit, 0)
        val hit    = pickAs(w, b, Hired)
        assertTrue(idle.isEmpty, hit.contains(bandit.id))
      }
    },
    test("雇佣兵对人机三档（#1962，用户 12-14 定，打法表 escortBots）：还手 = 它打了主人才打；盯上就打 = 它锁定主人就打；主动打 = 见了就打（内置表雇佣兵列）") {
      def scene(mode: Option[String]) =
        def go =
          val w      = world()
          val master = join(w, "主人", Cell(50, 50))
          val b      = hire(w, master, Hired)
          val bandit = loneBot(w, Cell(53, 50))
          val idle   = pickAs(w, b, Hired)
          bandit.engaged = Some(Engaged(master.id, w.now))
          val eyed   = pickAs(w, b, Hired)
          (idle, eyed, bandit.id)
        mode.fold(go)(escortBotsAs(_)(go))
      val (rIdle, rEyed, _)  = scene(Some("还手"))
      val (lIdle, lEyed, l)  = scene(Some("盯上就打"))
      val (aIdle, _, a)      = scene(Some("主动打"))
      val (dIdle, _, d)      = scene(None)
      assertTrue(rIdle.isEmpty, rEyed.isEmpty, lIdle.isEmpty, lEyed.contains(l), aIdle.contains(a), dIdle.contains(d))
    },
    test("别人归属的人机（路人正打着），主动打、盯上就打两档都不去抢，范围招也避开；归主人的照打（#1968）") {
      def scene(mode: String) = escortBotsAs(mode) {
        val w      = world()
        val master = join(w, "主人", Cell(50, 50))
        val other  = join(w, "路人", Cell(70, 70))
        val b      = hire(w, master, Hired)
        val bandit = loneBot(w, Cell(53, 50))
        bandit.engaged = Some(Engaged(master.id, w.now))
        bandit.claim = Some(Claim(other.id, w.now))
        val theirs = pickAs(w, b, Hired)
        val spared = Bodyguard.spares(w, b, w.bots.minds(b.id))(bandit)
        bandit.claim = Some(Claim(master.id, w.now))
        val ours = pickAs(w, b, Hired)
        (theirs, spared, ours, bandit.id)
      }
      val results = List("主动打", "盯上就打").map(scene)
      assertTrue(results.forall((theirs, spared, ours, id) => theirs.isEmpty && spared && ours.contains(id))) ?? results.mkString("\n")
    },
    test("主动打档（内置表）的场面（#1968 补测）：没雇佣兵时玩家宝宝不打路过的人机；雇佣兵打上去后主人不变灰、不涨 PK 值，宝宝跟着一家一起上（用户 12-14 定保持）") {
      val w      = world()
      val master = join(w, "主人", Cell(50, 50))
      val pet    = put(w, "变异骷髅", Cell(51, 51))
      w.retinue.bind(pet, master)
      val bandit = loneBot(w, Cell(54, 50))
      bandit.stats = bandit.stats.copy(maxHp = 10_000_000)
      bandit.hp = 10_000_000
      run(w, 3_000)
      val calm = bandit.hp == bandit.maxHp && !pet.target.contains(bandit.id)
      val b = hire(w, master, Hired)
      run(w, 6_000)
      assertTrue(
        calm, bandit.hp < bandit.maxHp, w.bots.minds(b.id).focus.contains(bandit.id),
        !master.brawler, master.pkPoints == 0, pet.target.contains(bandit.id)
      )
    },
    test("加血先后（#1968 补测）：主人和另一个雇佣兵掉得一样多（都剩一半）时先加主人") {
      val w      = world()
      val master = join(w, "主人", Cell(50, 50), AttackMode.Peace)
      hire(w, master, Tao, Job.Taoist): Unit
      val mate   = hire(w, master)
      run(w, 100)
      w.vitals.recalc(master)
      master.hp = master.maxHp / 2
      mate.hp = mate.maxHp / 2
      val first = (1 to 120).iterator.map { _ =>
        run(w, 50)
        (master.mendingLeft > 0, mate.mendingLeft > 0)
      }.find((a, b) => a || b)
      assertTrue(first == Some((true, false)))
    },
    test("日志写谁打的（#1968）：没主人的人机背后没有真人，blame 为空（由调用方写「人机」）；boss 日志的最后一下照旧写它的名字") {
      val w      = world()
      val master = join(w, "主人", Cell(50, 50))
      val b      = hire(w, master)
      val bandit = loneBot(w, Cell(53, 50))
      assertTrue(
        w.retinue.blame(bandit).isEmpty,
        w.retinue.lastHit(bandit).contains(bandit.charName),
        w.retinue.blame(b).contains(s"主人的${w.bots.title(b)}${b.charName}"),
        w.retinue.lastHit(b) == w.retinue.blame(b)
      )
    },
    test("追杀同一类里也要过冷却（#1737）：两个人轮流打猎人不来回换，目标一出现马上换") {
      val w      = world()
      val hunter = loneBot(w, Cell(50, 50))
      val a      = join(w, "甲", Cell(52, 50))
      val c      = join(w, "丙", Cell(48, 50))
      val target = join(w, "目标", Cell(60, 60))
      var marked = Option.empty[Player]
      val hunt = Hunt(() => marked)
      given BotTactics = BotTactics.standard
      val mind = BotMind(w.now)
      def aim() = hunt.pickNow(w, hunter, mind).map(_.id)
      w.houses.note(hunter, a, 0)
      val first = aim()
      w.houses.note(hunter, c, 0)
      val held = aim()
      marked = Some(target)
      val urgent = aim()
      assertTrue(first.contains(a.id), held.contains(a.id), urgent.contains(target.id))
    },
    test("守点的人机挨雇佣兵打就还手打雇佣兵（用户 12-09 16:08 #1851）：主人在追打范围外不追；主人走进范围、雇佣兵打掉的血算主人的威胁") {
      val w      = world()
      val guard  = loneBot(w, Cell(50, 50))
      val master = join(w, "主人", Cell(80, 80))
      val merc   = hire(w, master, Hired)
      w.grid.teleportActor(merc, Cell(52, 50))
      given BotTactics = BotTactics.standard
      val solo = Solo(BotOrder.Hold(Cell(50, 50), Watch(5, help = 0)))
      val mind = BotMind(w.now)
      w.vitals.strike(Some(merc), guard, Blow(Defence.Pierce, 5)): Unit
      val far = solo.aim.pickNow(w, guard, mind).map(_.id)
      val pool = solo.aim.pool(w, guard, mind).map(_.id)
      assertTrue(far.contains(merc.id), !pool.contains(master.id))
    },
    test("打人看主人的攻击模式：路人打主人，主人和平模式不碰他，全体模式就打他") {
      locally {
        val w      = world()
        val master = join(w, "主人", Cell(50, 50), AttackMode.Peace)
        val other  = join(w, "路人", Cell(52, 52))
        val b      = hire(w, master)
        w.houses.note(master, other, 0)
        val peace = pick(w, b)
        master.attackMode = AttackMode.All
        val all = pick(w, b)
        assertTrue(peace.isEmpty, all.contains(other.id))
      }
    },
    test("不打别人已归属的怪；主人自己的、队友的照打") {
      locally {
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
      locally {
        val w      = world()
        val master = join(w, "主人", Cell(50, 50))
        val b      = hire(w, master)
        val leash  = Tuning.current.botRules(BotRuleParams.escortLeash)
        val mob    = put(w, "半兽人", Cell(50 + leash + 6, 50))
        w.grid.teleportActor(b, Cell(50 + leash + 5, 50))
        w.houses.note(b, mob, 0)
        val far = pick(w, b)
        run(w, 4000)
        assertTrue(far.isEmpty, b.cell.chebyshev(master.cell) <= Tuning.current.botRules(BotRuleParams.followNear) + 1)
      }
    },
    test("真打起来：跟着主人把附近的怪打死，经验归主人") {
      locally {
        val w      = world()
        val master = join(w, "主人", Cell(50, 50), AttackMode.Peace)
        val b      = hire(w, master)
        val mob    = put(w, "半兽人", Cell(53, 52))
        val exp0   = master.exp
        run(w, 15_000)
        assertTrue(mob.isDead, master.exp.value > exp0.value)
      }
    },
    test("跟着主人的组层：同伴（加血给谁）是自己和主人，不含别的雇主的人机；道士给主人加血") {
      locally {
        val w      = world()
        val master = join(w, "主人", Cell(50, 50))
        val boss2  = join(w, "另一个雇主", Cell(53, 50))
        val tao    = hire(w, master, Tao, Job.Taoist)
        val other  = hire(w, boss2)
        val crew   = w.bots.squadOf(tao).get.crew
        run(w, 100)
        // 主人照真属性算血（join 改大的血上限会在加防重算属性时回落、血跟着封顶成满血）
        w.vitals.recalc(master)
        master.hp = master.maxHp / 2
        // 治愈术是慢慢回的：看期间主人身上有没有挂上治愈回血（#1852 起辅助按分挑，主人不残血时先加防再加血）
        val healed = (1 to 120).exists { _ =>
          run(w, 50)
          (master.mendingLeft > 0)
        }
        assertTrue(
          crew.allies(w, tao).map(_.id).toSet == Set(tao.id, master.id),
          !crew.allies(w, tao).exists(_.id == other.id),
          healed
        )
      }
    },
    test("道士给同一主人的其他雇佣兵加血（#1848，#1965 起算队友）：主人和自己满血时加它，别的雇主的不加") {
      locally {
        val w      = world()
        val master = join(w, "主人", Cell(50, 50), AttackMode.Peace)
        val boss2  = join(w, "另一个雇主", Cell(53, 50), AttackMode.Peace)
        val tao    = hire(w, master, Tao, Job.Taoist)
        val mate   = hire(w, master)
        val other  = hire(w, boss2)
        val crew   = w.bots.squadOf(tao).get.crew
        run(w, 100)
        mate.hp = mate.maxHp / 2
        other.hp = other.maxHp / 3
        val healed = (1 to 120).exists { _ =>
          run(w, 50)
          mate.mendingLeft > 0
        }
        assertTrue(
          crew.aided(w, tao).map((p, k) => (p.id, k)) == Vector((tao.id, Kin.Ally), (master.id, Kin.Master), (mate.id, Kin.Mate)),
          healed,
          other.mendingLeft == 0
        )
      }
    },
    test("加血先后（#1965，用户 12-14 16:26）：主人只少一点血、另一个雇佣兵残血时先救雇佣兵（#1848 时先加主人）") {
      locally {
        val w      = world()
        val master = join(w, "主人", Cell(50, 50), AttackMode.Peace)
        val tao    = hire(w, master, Tao, Job.Taoist)
        val mate   = hire(w, master)
        run(w, 100)
        w.vitals.recalc(master)
        master.hp = master.maxHp * 99 / 100
        mate.hp = mate.maxHp / 10
        val first = (1 to 120).iterator.map { _ =>
          run(w, 50)
          (master.mendingLeft > 0, mate.mendingLeft > 0)
        }.find((a, b) => a || b)
        assertTrue(first == Some((false, true)))
      }
    },
    test("队友（#1965）：主人组队里的玩家和他的雇佣兵算队友、道士给他们加血；不同组的路人和路人的雇佣兵不加") {
      locally {
        val team: Company = n => if Set("主人", "队友")(n) then Vector("主人", "队友") else Vector.empty
        val w      = world(team)
        val master = join(w, "主人", Cell(50, 50), AttackMode.Peace)
        val buddy  = join(w, "队友", Cell(52, 50), AttackMode.Peace)
        val walker = join(w, "路人", Cell(48, 50), AttackMode.Peace)
        val tao    = hire(w, master, Tao, Job.Taoist)
        val merc   = hire(w, buddy)
        val stray  = hire(w, walker)
        val crew   = w.bots.squadOf(tao).get.crew
        run(w, 100)
        Vector(buddy, walker).foreach(w.vitals.recalc)
        buddy.hp = buddy.maxHp / 2
        walker.hp = walker.maxHp / 3
        stray.hp = stray.maxHp / 3
        val buddyHealed = (1 to 120).exists { _ =>
          run(w, 50)
          buddy.mendingLeft > 0
        }
        merc.hp = merc.maxHp / 2
        val mercHealed = (1 to 120).exists { _ =>
          run(w, 50)
          merc.mendingLeft > 0
        }
        val kin = crew.aided(w, tao).map((p, k) => p.id -> k).toMap
        assertTrue(
          kin == Map(tao.id -> Kin.Ally, master.id -> Kin.Master, buddy.id -> Kin.Mate, merc.id -> Kin.Mate),
          buddyHealed, mercHealed,
          walker.mendingLeft == 0, stray.mendingLeft == 0
        )
      }
    }
  )
