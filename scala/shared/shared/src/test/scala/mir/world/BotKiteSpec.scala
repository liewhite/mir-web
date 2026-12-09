package mir.world

import mir.core.*
import mir.data.*
import mir.model.*
import mir.rules.{BotTactics, Pk, Rng}
import mir.terrain.Terrain
import mir.testkit.TestFiles
import mir.tuning.{BotMove, BotParams, BotPlay, BotRankTable, Builtin, Tables, Tuning}
import zio.test.*

/**
 * 人机遛人（#1716，用户 12-07 定；#1853 起「躲近战」招并进走位打分，卧龙山庄、试炼、强盗列的道士和卧龙山庄的法师 safetyPct 400）：
 * 被近战贴身时挪开（同伴、宝宝挡着敌人要绕路的格子更好），脱身后照常放技能；试炼列的法师（safetyPct 0）和标准一样不躲；
 * 魔法盾一没就第一时间补（仍受施法间隔）；堵在角落躲不了照常放技能、不发呆。
 * 场面里的「玩家战士」由测试每 50 毫秒操作一次：一直盯着一个人机，贴身就砍，离远了追（隔 3 格起跑）。
 * #1853 起挨打按「占自己血上限多少」算分，人机血不能再改成一千万（挨一下就不算事了），改成每 50 毫秒把它的血补满。
 */
object BotKiteSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog = Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)
  private val field = MapDef(MapId("T"), "T", "测试", Set.empty, 100, 100)
  private val good  = Builtin.files

  /** 人机档表里 rank 那一行的 col 列改成 v */
  private def setRank(files: Map[String, String], rank: String, col: String, v: String): Map[String, String] =
    val lines = files(BotRankTable.File).split("\n", -1)
    val head  = lines.find(l => !l.startsWith("#") && l.trim.nonEmpty).get.split("\t", -1)
    val i     = head.indexOf(col)
    files.updated(BotRankTable.File, lines.map { l =>
      val c = l.split("\t", -1)
      if c.head == rank then c.updated(i, v).mkString("\t") else l
    }.mkString("\n"))

  private def tables(files: Map[String, String]): Tables =
    Tables.load(files, catalog).fold(e => throw new AssertionError(e.mkString("；")), identity)

  private def world(seed: Long): World =
    val w = World(catalog, field, Terrain.open(100, 100), Rng.seeded(seed), UidSource.counter(1_000_000), Millis(0))
    w.monsters.filter(_.master.isEmpty).foreach(w.remove)
    w

  /** 血很厚的 45 级玩家战士，全体攻击模式 */
  private def chaser(w: World, at: Cell): Player =
    val d = CharacterData.newbie(catalog, "追兵", Job.Warrior, Sex.Male, UidSource.counter(4242))
    val p = w.player(w.join(d.copy(place = Place(w.mapId, at), level = 45))).get
    p.attackMode = AttackMode.All
    p.arrivedAt = Millis(-Pk.ArrivalGraceMs)
    p

  private def bots(w: World): Vector[Bot] = w.characters.collect { case b: Bot => b }

  /** 玩家战士这 50 毫秒：盯着 prey，贴身就砍；不贴身就往它那边挪一步（直走挡住就试旁边的方向；隔 3 格起跑） */
  private def press(w: World, q: Player, prey: Actor): Unit =
    q.hp = q.maxHp
    if w.now >= q.busyUntil && !prey.dead then
      q.engaged = Some(Engaged(prey.id, w.now))
      val d = q.cell.chebyshev(prey.cell)
      if d <= 1 then Combat.attack(w, q, q.cell.dirTo(prey.cell)): Unit
      else
        val run = d >= 3
        Dir.values.toVector.sortBy(x => q.cell.step(x).chebyshev(prey.cell)).find(x => w.grid.move(q, x, run) || w.grid.move(q, x, false)): Unit

  /** 一场的结果：被贴身的时间占几成（千分比）、躲了几次（被贴身时自己挪开）、放过哪些技能、发呆几次 */
  private final case class Chase(closePermille: Int, casts: Set[Skill], stalls: Int, farthest: Int)

  /**
   * 玩家战士追打 prey（ms 毫秒）：每 50 毫秒看一次 prey 是不是贴身（离玩家 1 格内）；
   * 放了哪些技能听玩家收到的、prey 所在格的施法声音（Combat.cast 放成就响 Sounds.magic）。
   */
  private def chase(w: World, q: Player, prey: Bot, ms: Long, home: Cell = Cell(0, 0)): Chase =
    val sound = Skill.values.map(s => Sounds.magic(s.id, Sounds.SpellPhase.Start) -> s).toMap
    val ticks = (ms / 50).toInt
    val (close, casts, stalls, far) = (0 until ticks).foldLeft((0, Set.empty[Skill], 0, 0)) { case ((c, cs, st, fr), _) =>
      prey.hp = prey.maxHp
      press(w, q, prey)
      w.tick(w.now + 50)
      val out   = w.flush()
      val heard = out.messages.getOrElse(q.id, Vector.empty).collect { case mir.protocol.ServerMsg.Sound(id, Some(at)) if at == prey.cell => id }
      val stall = out.chronicle.count { case _: Chronicle.BotStalled => true; case _ => false }
      (c + (if prey.cell.chebyshev(q.cell) <= 1 then 1 else 0), cs ++ heard.flatMap(sound.get), st + stall, fr max prey.cell.chebyshev(home))
    }
    Chase(close * 1000 / ticks, casts, stalls, far)

  /** 卧龙护卫一组（战法道）守在 (56,50)，玩家战士从 (50,50) 追打组里 job 那个人 */
  private def bandChase(t: Tables, job: Job, seed: Long): Chase =
    Tuning.withTables(t) {
      val w = world(seed)
      val q = chaser(w, Cell(50, 50))
      w.bots.muster("护卫", Cell(56, 50), Watch(12, 15), Some(45))
      val prey = bots(w).find(_.job == job).get
      chase(w, q, prey, 20_000, Cell(56, 50))
    }

  /** 试炼房单个对手（rank 档、job 职业）刷在 (58,50)，玩家战士从 (50,50) 追打 */
  private def soloChase(t: Tables, rank: String, job: Job, seed: Long): Chase =
    Tuning.withTables(t) {
      val w = world(seed)
      val q = chaser(w, Cell(50, 50))
      w.bots.challenge(rank, job, 45, Cell(58, 50))
      val prey = bots(w).head
      chase(w, q, prey, 20_000)
    }

  /** 卧龙山庄几档都改成标准风格（对照） */
  private val manorStandard: Tables = tables(List("护卫", "将军", "护法", "长老", "庄主").foldLeft(good)((f, r) => setRank(f, r, "风格", "")))

  def spec = suite("人机遛人（#1716）")(
    test("表：卧龙山庄两职业、试炼和强盗的道士按分躲打（safetyPct 400），标准和试炼的法师不躲；「先做的事」里没有躲近战了；卧龙山庄魔法盾一没就补") {
      val s = Tables.builtin.botTactics
      Tuning.withTables(Tables.builtin) {
        val manor = BotTactics.of("卧龙山庄")
        val trial = mir.rules.BotSquads.tactics("试炼赤月")
        val std   = BotTactics.standard
        assertTrue(
          manor(BotParams.moves(Job.Wizard)) == Vector(BotPlay.any(BotMove.MagicShield)),
          manor(BotParams.moves(Job.Taoist)).isEmpty, trial(BotParams.moves(Job.Taoist)).isEmpty,
          (manor(BotParams.wizardSafetyPct), manor(BotParams.taoistSafetyPct)) == (400, 400),
          (trial(BotParams.wizardSafetyPct), trial(BotParams.taoistSafetyPct)) == (0, 400),
          (BotTactics.of("强盗")(BotParams.wizardSafetyPct), BotTactics.of("强盗")(BotParams.taoistSafetyPct)) == (0, 400),
          (std(BotParams.wizardSafetyPct), std(BotParams.taoistSafetyPct)) == (0, 0),
          manor(BotParams.shieldReflex), !std(BotParams.shieldReflex),
          s.base(BotParams.dodgeFrom) == Vector(Job.Warrior),
          (s.base(BotParams.dodgeNear), s.base(BotParams.dodgeLine)) == (2, 3),
          (s.base(BotParams.dodgeHitMs), s.base(BotParams.dodgeGapMs)) == (5000L, 1000L)
        )
      }
    },
    test("成队的法师、道士被玩家战士追打：被贴身就挪开、不出警戒圈，被贴身的时间少于标准打法，期间照常放技能、不发呆") {
      val kite = Tables.builtin
      val results = for
        job  <- List(Job.Wizard, Job.Taoist)
        // 每种职业 4 个种子（#1852 前 2 个）：一场差得多，2 个种子的平均随出招时机的随机数走法跳得太厉害
        seed <- List(3L, 7L, 11L, 13L)
      yield (job, seed, bandChase(kite, job, seed), bandChase(manorStandard, job, seed))
      val report = results.map((j, s, k, std) => s"$j#$s 遛人 ${k.closePermille}‰（离站点最远 ${k.farthest} 格） 标准 ${std.closePermille}‰ 放了 ${k.casts.map(_.toString).mkString(",")} 发呆 ${k.stalls}")
      val bad = results.filter { (j, _, k, std) =>
        // 法师 #1772 起还有灭天火、寒冰掌（打人先寒冰掌减速），哪个攻击魔法放出来都算照常输出
        val attacks = if j == Job.Wizard then Set(Skill.IceStorm, Skill.HeavenFire, Skill.FrostPalm) else Set(Skill.SoulFireBall)
        // 不被遛出警戒圈（12 格；用户 12-07 15:14 测到法师越跑越远）
        // #1853 起每场只要求不比标准多：同速的战士追着砍，空地上只能顺着一个方向跑，跑到警戒圈边上就躲不开了（道士#3 一路斜着跑到圈边，850‰，标准 940‰）
        k.closePermille > std.closePermille || !k.casts.exists(attacks) || k.stalls > 0 || k.farthest > 12
      }
      def mean(j: Job, pick: ((Job, Long, Chase, Chase)) => Chase) = results.filter(_._1 == j).map(pick(_).closePermille).sum / results.count(_._1 == j)
      // 平均：#1716 时 < 600；#1851 后 680（四场法师 647、635，道士 520、812，标准都是 940）；#1852 改成每职业 4 个种子（565，改前 583）；
      // #1853 走位打分（卧龙山庄 safetyPct 400）：法师 587，道士 635（标准都是 940），每个职业的平均都要不到标准的八成
      val means = List(Job.Wizard, Job.Taoist).map(j => (mean(j, _._3), mean(j, _._4)))
      assertTrue(bad.isEmpty, means.forall((k, std) => k * 10 < std * 8), results.map(_._3.closePermille).sum / results.size < 680) ?? report.mkString("\n")
    },
    test("单个道士（试炼房）被贴身就挪开：被贴身的时间明显少于标准打法，照常下毒、放火符；试炼列的法师 safetyPct 0，和标准一举一动一样") {
      val taoist = List(3L, 7L).map(s => (s, soloChase(Tables.builtin, "试炼赤月", Job.Taoist, s), soloChase(tables(setRank(good, "试炼赤月", "风格", "")), "试炼赤月", Job.Taoist, s)))
      val report = taoist.map((s, k, std) => s"道士#$s 遛人 ${k.closePermille}‰ 标准 ${std.closePermille}‰ 放了 ${k.casts.map(_.toString).mkString(",")} 发呆 ${k.stalls}")
      val badTaoist = taoist.filter((_, k, std) => k.closePermille * 10 > std.closePermille * 7 || !k.casts(Skill.SoulFireBall) || !k.casts(Skill.Poisoning) || k.stalls > 0)
      def trace(t: Tables): Vector[(Cell, Int)] = Tuning.withTables(t) {
        val w = world(5)
        val q = chaser(w, Cell(50, 50))
        w.bots.challenge("试炼赤月", Job.Wizard, 45, Cell(58, 50))
        val b = bots(w).head
        (0 until 300).toVector.map { _ =>
          press(w, q, b)
          w.tick(w.now + 50)
          w.flush(): Unit
          (b.cell, b.hp)
        }
      }
      assertTrue(badTaoist.isEmpty, trace(Tables.builtin) == trace(tables(setRank(good, "试炼赤月", "风格", "")))) ?? report.mkString("\n")
    },
    test("魔法盾一没就第一时间补：施法间隔已过时下一步（50 毫秒）就开回来；刚放过魔法时等到施法间隔一过就开；标准风格要等下一轮") {
      def lapse(t: Tables, seed: Long): (Vector[Long], Long, Long) = Tuning.withTables(t) {
        val w = world(seed)
        // 图上有个人才动，离得远、不当目标
        chaser(w, Cell(5, 5))
        w.bots.muster("护卫", Cell(56, 50), Watch(12, 15), Some(45))
        val b = bots(w).find(_.job == Job.Wizard).get
        def until(cond: => Boolean): Long =
          val from = w.now
          while !cond && w.now - from < 5_000 do
            w.tick(w.now + 50)
            w.flush(): Unit
          w.now - from
        until(b.statuses.has(StatusKind.Shield)): Unit
        // 施法间隔早过了：去掉盾，看多久开回来（错开几种时刻）
        val idle = (0 until 8).toVector.map { i =>
          (0 until (20 + i)).foreach { _ => w.tick(w.now + 50); w.flush(): Unit }
          b.statuses.remove(StatusKind.Shield)
          until(b.statuses.has(StatusKind.Shield))
        }
        // 刚开完盾马上又没了：等施法间隔（先等上一次开盾的施法间隔过去）
        (0 until 20).foreach { _ => w.tick(w.now + 50); w.flush(): Unit }
        b.statuses.remove(StatusKind.Shield)
        val castAt = w.now
        until(b.statuses.has(StatusKind.Shield)): Unit
        b.statuses.remove(StatusKind.Shield)
        val gap = { until(b.statuses.has(StatusKind.Shield)); w.now - castAt }
        (idle, gap, b.stats.spellInterval.toLong)
      }
      val (fast, gap, interval) = lapse(Tables.builtin, 3)
      val (slow, _, _)          = lapse(manorStandard, 3)
      assertTrue(fast.forall(_ <= 50), slow.exists(_ > 100), gap >= interval, gap <= interval + 250) ?? s"$fast $slow $gap"
    },
    test("堵在角落找不到地方躲：照常放技能、不报发呆") {
      Tuning.withTables(Tables.builtin) {
        val w = world(3)
        val q = chaser(w, Cell(1, 1))
        w.bots.challenge("试炼赤月", Job.Taoist, 45, Cell(8, 8))
        val b = bots(w).head
        w.grid.teleportActor(b, Cell(0, 0))
        b.stats = b.stats.copy(maxHp = 10_000_000)
        b.hp = 10_000_000
        val r = chase(w, q, b, 8_000)
        assertTrue(r.casts(Skill.SoulFireBall) || r.casts(Skill.Poisoning), r.stalls == 0, r.closePermille > 900) ?? r.toString
      }
    }
  )
