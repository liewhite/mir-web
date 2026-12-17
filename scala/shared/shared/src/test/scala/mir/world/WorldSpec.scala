package mir.world

import mir.core.*
import mir.data.*
import mir.model.*
import mir.protocol.*
import mir.rules.{Pace, Rates, Rng}
import mir.data.Strike
import mir.terrain.Terrain
import mir.testkit.TestFiles
import mir.view.ViewState
import zio.test.*

/**
 * 世界的模拟测试：用真实 game.json，在全可走的空地上放玩家和怪，推进时间看结果。
 * 怪物行为 7 项（移植自早期单机版的测试）+ 传送菜单；多人、视野、非法指令。
 */
object WorldSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  /** 一个不在数据表里的测试图（没有刷怪、守卫、NPC）。 */
  private val testMap = MapDef(MapId("T"), "T", "测试", Set.empty, 60, 60)
  /** 鸡改掉这些行（#1520 爆率表 drops.tsv，地图写 *）后跑 body */
  private def henDrops[A](lines: mir.tuning.DropLine*)(body: => A): A =
    import scala.collection.immutable.VectorMap
    val t = mir.tuning.Tables.builtin
    val hen = mir.tuning.MonsterDrops(VectorMap.from(lines.map(l => l.item -> l)), Map.empty)
    mir.tuning.Tuning.withTables(t.updated(mir.tuning.DropTable)(mir.tuning.DropTable(t.drops.monsters + (MonsterName("鸡") -> hen))))(body)
  private def line(n: String, num: Int, den: Int, amount: Int = 1, rolls: Int = 1) =
    mir.tuning.DropLine(ItemName(n), mir.tuning.DropOdds(num, den), amount, rolls)

  /** 内置表把怪物行为表 monster-ai.tsv 里这些键的值改掉 */
  private def aiTables(kv: (String, String)*): mir.tuning.Tables =
    import mir.tuning.{Builtin, MonsterAiParams, Tables}
    val text = Builtin.files(MonsterAiParams.File).split("\n", -1).map { l =>
      val c = l.split("\t", -1)
      kv.find(_._1 == c.head).fold(l)((_, v) => c.updated(1, v).mkString("\t"))
    }.mkString("\n")
    Tables.decode(Builtin.files.updated(MonsterAiParams.File, text)).fold(e => throw AssertionError(e.mkString("；")), identity)

  private final class Sim(val w: World):
    val views = scala.collection.mutable.Map.empty[ActorId, ViewState]
    var departures = Vector.empty[Departure]

    /** 收一次消息：套到各自的视野副本上，返回每人收到的。 */
    def flush(): Map[ActorId, Vector[ServerMsg]] =
      val out = w.flush()
      out.messages.foreach((id, ms) => views(id) = views.getOrElse(id, ViewState()).applyAll(ms))
      departures ++= out.departures
      out.messages

    /** 推进 ms 毫秒（每 50 毫秒一步），返回期间 who 挨打的总伤害（看消息，不看血：会回血）。 */
    def run(ms: Int, who: Option[Player] = None): Int =
      (0 until ms by 50).map { _ =>
        w.tick(w.now + 50)
        val got = flush()
        who.fold(0)(p => got.getOrElse(p.id, Vector.empty).collect { case ServerMsg.Damage(t, n, _) if t == p.id => n }.sum)
      }.sum

    def cmd(p: Player, c: GameCmd): Vector[ServerMsg] =
      w.handle(p.id, c)
      flush().getOrElse(p.id, Vector.empty)

    /** 视野副本和世界此刻对得上（刚 flush 过时调用）。 */
    def consistent(p: Player): Boolean =
      val (as, gs) = w.visibleTo(p)
      val v        = views.getOrElse(p.id, ViewState())
      val sv       = w.visibility.selfView(p)
      v.me.contains(p.id) &&
      v.actors == as.map(a => a.id -> w.viewOf(a)).toMap &&
      v.ground == gs.map(g => g.id -> g.view).toMap &&
      v.stats.contains(sv.stats) && v.bag == sv.bag && v.belt == sv.belt && v.worn == sv.worn &&
      v.storage == sv.storage && v.skills == sv.skills && v.sword == sv.sword && v.petMode == sv.petMode && v.settings == sv.settings

  private def world(map: MapDef = testMap, seed: Long = 1): World =
    World(catalog, map, Terrain.open(map.width, map.height), Rng.seeded(seed), UidSource.counter(1_000_000), Millis(0))

  private def join(w: World, name: String, at: Cell, job: Job = Job.Warrior, tough: Boolean = true): Player =
    val d  = CharacterData.newbie(catalog, name, job, Sex.Male, UidSource.counter(name.hashCode.abs.toLong * 1000))
    val id = w.join(d.copy(place = Place(w.mapId, at)))
    val p  = w.player(id).get
    if tough then
      p.stats = p.stats.copy(maxHp = 100_000)
      p.hp = 100_000
    p

  private def put(w: World, name: String, at: Cell): Monster =
    w.spawner.spawnMonster(catalog.monster(MonsterName(name)).getOrElse(throw new AssertionError(name)), None, at, 0).get

  private def sim(map: MapDef = testMap, seed: Long = 1): Sim = Sim(world(map, seed))

  def spec = suite("世界")(
    suite("怪物行为（7 项）")(
      test("食人花埋在地下，人走近才钻出来，打不到埋着的") {
        val s = sim()
        val p = join(s.w, "甲", Cell(30, 30))
        val m = put(s.w, "食人花", Cell(40, 30))
        val buried0 = m.cover == Cover.Buried && !s.w.isEnemy(p, m)
        s.run(3000)
        val buried1 = m.cover == Cover.Buried
        s.w.grid.teleportActor(p, Cell(38, 30))
        s.run(3000)
        assertTrue(buried0, buried1, m.cover == Cover.Open, s.w.isEnemy(p, m))
      },
      test("祖玛雕像是石像，2 格内醒来并叫醒附近的") {
        val s = sim()
        val p = join(s.w, "甲", Cell(30, 30))
        val a = put(s.w, "祖玛雕像", Cell(40, 30))
        val b = put(s.w, "祖玛雕像", Cell(45, 30))
        val stone = a.cover == Cover.Stone
        s.w.grid.teleportActor(p, Cell(38, 30))
        s.run(3000)
        assertTrue(stone, a.cover == Cover.Open, b.cover == Cover.Open)
      },
      test("洞蛆贴身喷气会打人") {
        val s = sim()
        val p = join(s.w, "甲", Cell(30, 30))
        put(s.w, "洞蛆", Cell(31, 30))
        assertTrue(s.run(20_000, Some(p)) > 0)
      },
      test("僵尸电光隔几格也能打到") {
        val s = sim()
        val p = join(s.w, "甲", Cell(30, 30))
        val m = put(s.w, "僵尸1", Cell(34, 30))
        m.dc = Span(200, 200)
        assertTrue(s.run(10_000, Some(p)) > 0)
      },
      test("角蝇巢不动，见人放蝙蝠") {
        val s  = sim()
        join(s.w, "甲", Cell(30, 30))
        val q  = put(s.w, "角蝇", Cell(34, 30))
        val at = q.cell
        s.run(15_000)
        assertTrue(q.cell == at, q.minions.nonEmpty)
      },
      test("爆裂蜘蛛贴身自爆，自己死、不给经验") {
        val s   = sim()
        val p   = join(s.w, "甲", Cell(30, 30))
        val sp  = put(s.w, "爆裂蜘蛛", Cell(31, 30))
        val exp = p.exp
        s.run(10_000)
        assertTrue(sp.dead, p.exp == exp)
      },
      test("魔龙巨蛾隔几格射毒刺：不走近也打得到，有时中绿毒（#1313）") {
        val s  = sim()
        val p  = join(s.w, "甲", Cell(30, 30))
        val m  = put(s.w, "魔龙巨蛾", Cell(35, 30))
        val at = m.cell
        var poisoned = false
        val hurt = (1 to 60).map { _ =>
          val n = s.run(500, Some(p))
          poisoned ||= p.statuses.has(StatusKind.GreenPoison)
          n
        }.sum
        assertTrue(hurt > 0, poisoned, m.cell == at)
      },
      test("魔龙教主一下打掉两三百血（#1313，用户 11-25 定攻 250~350）") {
        val s = sim()
        val p = join(s.w, "甲", Cell(30, 30))
        put(s.w, "魔龙教主", Cell(31, 30))
        s.run(2500)
        val hits = (0 until 300).flatMap { _ =>
          s.w.tick(s.w.now + 50)
          s.flush().getOrElse(p.id, Vector.empty).collect { case ServerMsg.Damage(t, n, _) if t == p.id && n > 0 => n }
        }
        assertTrue(hits.nonEmpty, hits.forall(n => n >= 150 && n <= 350), hits.sum.toDouble / hits.size > 200)
      },
      test("暗之魔龙教主攻击是魔龙教主的 1.2 倍（#1329 原定 1.5 倍，用户 11-27 在 #1377 改）") {
        val s = sim()
        val p = join(s.w, "甲", Cell(30, 30))
        put(s.w, "暗之魔龙教主", Cell(31, 30))
        s.run(2500)
        val hits = (0 until 300).flatMap { _ =>
          s.w.tick(s.w.now + 50)
          s.flush().getOrElse(p.id, Vector.empty).collect { case ServerMsg.Damage(t, n, _) if t == p.id && n > 0 => n }
        }
        assertTrue(hits.nonEmpty, hits.forall(n => n >= 180 && n <= 420), hits.sum.toDouble / hits.size > 240)
      },
      test("暗之赤月恶魔原地打周围，攻击 180~250（#1331；#1340 用户 11-26 削弱）") {
        val s  = sim()
        val p  = join(s.w, "甲", Cell(30, 30))
        val at = Cell(33, 30)
        val m  = put(s.w, "暗之赤月恶魔", at)
        s.run(2500)
        val hits = (0 until 300).flatMap { _ =>
          s.w.tick(s.w.now + 50)
          s.flush().getOrElse(p.id, Vector.empty).collect { case ServerMsg.Damage(t, n, _) if t == p.id && n > 0 => n }
        }
        assertTrue(hits.nonEmpty, hits.forall(n => n >= 100 && n <= 250), hits.sum.toDouble / hits.size > 140, m.cell == at)
      },
      test("祖玛教主掉血会召唤祖玛怪") {
        val s = sim()
        join(s.w, "甲", Cell(30, 30))
        val k = put(s.w, "祖玛教主", Cell(31, 30))
        s.run(3000)
        val woke = k.cover == Cover.Open
        k.hp = k.maxHp / 2
        s.run(3000)
        assertTrue(woke, k.minions.nonEmpty)
      },
      test("祖玛教主打到一半换表改了档数（#1581）：按当前血量重定档位，不一口气补召；之后再掉一档照常召") {
        val s = sim()
        join(s.w, "甲", Cell(30, 30))
        val k = put(s.w, "祖玛教主", Cell(31, 30))
        s.run(3000)
        k.lastRegen = Millis(Long.MaxValue / 2)
        k.hp = k.maxHp * 45 / 100 // 5 档时在第 2 档（档位已按满血记成 5）
        val ten = aiTables("zumaHpSteps" -> "10")
        val (quiet, levelAfter, later) = mir.tuning.Tuning.withTables(ten) {
          s.run(3000)
          val q  = k.minions.isEmpty
          val lv = k.extras.collectFirst { case z: ExtraState.SummonZuma => (z.level, z.steps) }
          k.hp = k.maxHp * 35 / 100 // 10 档时第 3 档：比重定的第 4 档低一档
          s.run(3000)
          (q, lv, k.minions.nonEmpty)
        }
        assertTrue(quiet, levelAfter == Some((4, 10)), later)
      },
      test("沃玛教主换表改了档数（#1581）：档位按新档数重算，这一下不算掉档、不狂暴") {
        val s = sim()
        join(s.w, "甲", Cell(30, 30))
        val k = put(s.w, "沃玛教主", Cell(40, 40))
        k.hp = k.maxHp * 3 / 10 // 7 档时第 5 档
        k.lastRegen = Millis(Long.MaxValue / 2)
        s.run(91_000) // 三次检查：准备 → 狂暴 → 平静
        val calm = k.extras.collectFirst { case c: ExtraState.CowKing => (c.level, c.steps, c.rage) }
        // 14 档时是第 10 档：不重定的话 10 ≠ 5 会当成掉了档而又准备狂暴
        val after = mir.tuning.Tuning.withTables(aiTables("cowRageSteps" -> "14")) {
          s.run(30_000)
          k.extras.collectFirst { case c: ExtraState.CowKing => (c.level, c.steps, c.rage) }
        }
        assertTrue(calm == Some((5, 7, Rage.Calm)), after == Some((10, 14, Rage.Calm)))
      },
      test("会复活的僵尸：打死后原地爬起来，血上限和经验减半；次数用完就不再起来") {
        val s   = sim()
        val p   = join(s.w, "甲", Cell(30, 30))
        val z   = put(s.w, "僵尸3", Cell(33, 30))
        val max = z.maxHp
        z.extras = Vector(ExtraState.Revive(left = 1, at = None, times = 0))
        s.w.vitals.strike(Some(p), z, Blow(Defence.Pierce, 100_000)): Unit
        val died = z.isDead
        s.run(30_000)
        val revived = !z.isDead && z.maxHp == max / 2 && z.expScale == 0.5
        s.w.vitals.strike(Some(p), z, Blow(Defence.Pierce, 100_000)): Unit
        s.run(30_000)
        assertTrue(died, revived, z.isDead)
      },
      test("沃玛教主血少了先蓄力（几乎不出手），30 秒后检查转为狂暴（攻速、移速变快）") {
        val s = sim()
        join(s.w, "甲", Cell(30, 30))
        val k = put(s.w, "沃玛教主", Cell(40, 40))
        k.hp = k.maxHp * 3 / 10 // 狂暴档位 7 - 血/(上限/7) = 5
        k.lastRegen = Millis(Long.MaxValue / 2) // 不让它自然回血（#1214）换档，只看狂暴
        s.run(30_500)
        val ready = (k.extras, k.attackInterval) match
          case (Vector(ExtraState.CowKing(_, _, Rage.Ready, _, _)), 10_000) => true
          case _                                                       => false
        s.run(30_000)
        val crazy = (k.extras, k.attackInterval, k.walkInterval) match
          case (Vector(ExtraState.CowKing(_, _, Rage.Crazy, _, _)), 500, w) => w == math.min(400, catalog.monster(MonsterName("沃玛教主")).get.walkSpeed)
          case _                                                       => false
        assertTrue(ready, crazy)
      },
      test("boss 追人每格约 350 毫秒（接近人跑步的 300 毫秒/格），普通怪照数据表；本来不走的 boss 照旧不走（#1333）") {
        /** 放一只怪追 7 格外的人，返回它每走一格之间隔了多少毫秒 */
        def gaps(name: String): Vector[Long] =
          val s = sim()
          join(s.w, "甲", Cell(27, 30))
          val m     = put(s.w, name, Cell(20, 30))
          var moves = Vector.empty[Long]
          var at    = m.cell
          (0 until 8000 by 50).foreach { _ =>
            s.w.tick(s.w.now + 50)
            s.flush(): Unit
            if m.cell != at then
              moves :+= s.w.now.value
              at = m.cell
          }
          moves.zip(moves.drop(1)).map((a, b) => b - a)
        val boss  = gaps("沃玛教主")
        val plain = gaps("沃玛战士")
        val table = catalog.monster(MonsterName("沃玛战士")).get.walkSpeed
        assertTrue(
          catalog.monster(MonsterName("沃玛教主")).get.walkSpeed == 333,
          boss.size >= 4,
          boss.forall(g => g >= 333 && g <= 350),
          plain.nonEmpty,
          plain.forall(_ >= table),
          catalog.monster(MonsterName("赤月恶魔")).get.walkSpeed == 0
        )
      },
      test("守卫平时不和玩家互打、不打鸡鹿羊，隔几格也一刀砍死野怪（#1205）") {
        val s    = sim()
        val p    = join(s.w, "甲", Cell(33, 30))
        val g    = put(s.w, "卫士", Cell(30, 30))
        val deer = put(s.w, "鹿", Cell(30, 34))
        val bug  = put(s.w, "洞蛆", Cell(26, 30))
        val hurt = s.run(10_000, Some(p))
        assertTrue(
          g.behavior.strike == Strike.Warp,
          hurt == 0,
          bug.dead,
          !deer.dead,
          !s.w.isEnemy(p, g),
          !s.w.isEnemy(g, p),
          s.w.canAttack(p, g)
        )
      },
      test("玩家选中守卫打它，守卫还手（走远几格照样砍到）；30 秒没再打就不记仇（#1205）") {
        val s  = sim()
        val p  = join(s.w, "甲", Cell(31, 30))
        val g  = put(s.w, "带刀护卫", Cell(30, 30))
        s.cmd(p, GameCmd.Attack(Dir.Left, Some(g.id)))
        val angry = s.w.isEnemy(g, p)
        s.w.grid.teleportActor(p, Cell(35, 30))
        val hit = s.run(5000, Some(p))
        s.run(Grudge.Ms.toInt)
        val after = s.run(10_000, Some(p))
        assertTrue(angry, hit > 0, after == 0, !s.w.isEnemy(g, p), g.cell == Cell(30, 30))
      },
      test("卫士照原版主动砍宝宝，主人照样不挨打（#1216）") {
        val s   = sim()
        val p   = join(s.w, "甲", Cell(33, 30))
        val g   = put(s.w, "卫士", Cell(30, 30))
        val pet = put(s.w, "蛤蟆", Cell(32, 30))
        pet.adopt(p)
        p.followers += pet.id
        val hurt = s.run(10_000, Some(p))
        assertTrue(pet.dead, hurt == 0, !s.w.isEnemy(g, p))
      },
      test("卫士不主动打 Race 80 以下的宝宝：诱惑来的鸡（#1216，原版 SuperGuard 只认 Race ≥ 80；野狼见下一项）") {
        val s     = sim()
        val p     = join(s.w, "甲", Cell(40, 40))
        put(s.w, "卫士", Cell(30, 30))
        val hen   = put(s.w, "鸡", Cell(32, 30))
        hen.adopt(p)
        p.followers += hen.id
        hen.statuses.put(Status.Seized, Millis(Long.MaxValue / 2)) // 鸡站着不走回主人身边
        s.run(10_000)
        assertTrue(hen.hp == hen.maxHp)
      },
      test("野狼和卫士相安无事：野怪不主动打守卫，挨了守卫的打也不还手；守卫仍把野怪当敌人（#1217，原版 IsAttackTarget 野怪只认玩家和宝宝）") {
        val s    = sim()
        val g    = put(s.w, "卫士", Cell(30, 30))
        val wolf = put(s.w, "狼", Cell(31, 30))
        s.run(5000) // 卫士不找 Race 80 以下的狼（#1216），狼也不找卫士：两边相安无事
        val ignored = g.hp == g.maxHp && wolf.hp == wolf.maxHp && !wolf.target.contains(g.id)
        g.target = Some(wolf.id)
        s.w.vitals.strike(Some(g), wolf, Blow(Defence.Pierce, 1)): Unit
        assertTrue(ignored, !wolf.target.contains(g.id), !s.w.isEnemy(wolf, g), s.w.isEnemy(g, wolf))
      },
      test("弓箭守卫不打宝宝（#1216，原版 ArcherGuard 只打打它的、红名）") {
        val s   = sim()
        val p   = join(s.w, "甲", Cell(33, 30))
        val g   = put(s.w, "弓箭守卫", Cell(30, 30))
        val pet = put(s.w, "蛤蟆", Cell(32, 30))
        pet.adopt(p)
        p.followers += pet.id
        s.run(10_000)
        assertTrue(!pet.dead, pet.hp == pet.maxHp, !s.w.isEnemy(g, pet))
      },
      test("守卫砍某只宝宝时，挨砍的还手、同主人的宝宝一起围上去，别人的宝宝和主人不掺和（#1216，IsAttackTarget）") {
        val s     = sim()
        val p     = join(s.w, "甲", Cell(40, 30))
        val q     = join(s.w, "乙", Cell(40, 40))
        val g     = put(s.w, "卫士", Cell(30, 30))
        val a     = put(s.w, "骷髅", Cell(32, 30))
        val b     = put(s.w, "骷髅", Cell(36, 30))
        val other = put(s.w, "骷髅", Cell(36, 33))
        Seq(a, b).foreach { m =>
          m.adopt(p)
          p.followers += m.id
        }
        other.adopt(q)
        q.followers += other.id
        g.target = Some(a.id)
        s.w.vitals.strike(Some(g), a, Blow(Defence.Pierce, 1)): Unit
        assertTrue(
          a.target.contains(g.id),
          s.w.isEnemy(a, g),
          s.w.isEnemy(b, g),
          !s.w.isEnemy(other, g),
          !s.w.isEnemy(p, g),
          s.w.isEnemy(g, other)
        )
      },
      test("怪贴身打玩家时宝宝打它一下，它就改打宝宝（#1207，AnimalObject.Struck）") {
        val s   = sim()
        val p   = join(s.w, "甲", Cell(30, 30))
        val m   = put(s.w, "洞蛆", Cell(31, 30))
        val pet = put(s.w, "蛤蟆", Cell(33, 30))
        pet.adopt(p)
        p.followers += pet.id
        m.target = Some(p.id)
        s.w.vitals.strike(Some(pet), m, Blow(Defence.Pierce, 1)): Unit
        assertTrue(!m.dead, m.target.contains(pet.id))
      },
      test("有目标的怪每 8 秒重找一次最近的敌人，换成更近的宝宝（#1207，AtMonster.Run）") {
        val s   = sim()
        val p   = join(s.w, "甲", Cell(30, 30))
        val m   = put(s.w, "掷斧骷髅", Cell(35, 30)) // 隔 5 格扔斧头，不用走动
        val pet = put(s.w, "蛤蟆", Cell(37, 30))
        pet.adopt(p)
        p.followers += pet.id
        pet.statuses.put(Status.Seized, Millis(Long.MaxValue / 2)) // 宝宝站着不还手
        s.w.vitals.setMaxHp(pet, 1_000_000)
        m.target = Some(p.id)
        m.lastSearch = s.w.now
        s.run(2000)
        val early = m.target
        s.run(7000)
        assertTrue(early.contains(p.id), m.target.contains(pet.id))
      },
      test("远程怪隔着墙不射，走动绕开找视线；没墙就站着射（用户 11-28）") {
        def shoot(wall: Boolean): (Cell, Boolean) =
          val flags = new Array[Byte](testMap.width * testMap.height)
          if wall then (25 to 35).foreach(y => flags(y * testMap.width + 33) = 1) // x = 33 一道墙，挡在中间
          val s = Sim(World(catalog, testMap, Terrain.fromFlags(testMap.width, testMap.height, flags), Rng.seeded(1), UidSource.counter(1_000_000), Millis(0)))
          val p = join(s.w, "甲", Cell(30, 30))
          val m = put(s.w, "掷斧骷髅", Cell(35, 30))
          m.target = Some(p.id)
          val before = m.lastAttack
          s.run(4000)
          (m.cell, m.lastAttack != before)
        val (blockedAt, _)     = shoot(wall = true)
        val (openAt, openShot) = shoot(wall = false)
        assertTrue(blockedAt != Cell(35, 30), openAt == Cell(35, 30), openShot)
      },
      test("僵尸（LightingZombi）有目标就一直追着，不按 8 秒换（#1207）") {
        val s   = sim()
        val p   = join(s.w, "甲", Cell(30, 30))
        val m   = put(s.w, "僵尸1", Cell(34, 30))
        val pet = put(s.w, "蛤蟆", Cell(36, 30))
        pet.adopt(p)
        p.followers += pet.id
        pet.statuses.put(Status.Seized, Millis(Long.MaxValue / 2))
        s.w.vitals.setMaxHp(pet, 1_000_000)
        m.target = Some(p.id)
        s.run(10_000)
        assertTrue(m.target.contains(p.id))
      },
      test("宝宝离主人超过 20 格就瞬移回主人身边，丢下原来的目标（#1210，ObjMon.pas SpaceMove）") {
        val s   = sim()
        val p   = join(s.w, "甲", Cell(10, 30))
        val m   = put(s.w, "洞蛆", Cell(40, 31))
        val pet = put(s.w, "蛤蟆", Cell(40, 30))
        pet.adopt(p)
        p.followers += pet.id
        pet.target = Some(m.id)
        s.run(2500) // 刚刷出的怪最多 2 秒后才开始想
        assertTrue(pet.cell.chebyshev(p.cell) <= 2, !pet.target.contains(m.id))
      },
      test("宝宝不打被定住的怪，原来盯着的也放下；没定住的照打（#1385，原版 IsAttackTarget m_boHolySeize）") {
        val s      = sim()
        val p      = join(s.w, "甲", Cell(30, 30))
        val pet    = put(s.w, "蛤蟆", Cell(31, 30))
        val seized = put(s.w, "洞蛆", Cell(32, 30))
        val free   = put(s.w, "洞蛆", Cell(31, 34))
        pet.adopt(p)
        p.followers += pet.id
        s.w.vitals.setMaxHp(seized, 1_000_000)
        seized.statuses.put(Status.Seized, Millis(Long.MaxValue / 2))
        pet.target = Some(seized.id)
        s.run(6000)
        assertTrue(
          seized.hp == seized.maxHp,
          seized.statuses.has(StatusKind.Seized),
          !s.w.isEnemy(pet, seized),
          s.w.isEnemy(p, seized),
          free.dead || free.hp < free.maxHp
        )
      },
      test("宝宝休息：不找怪、挨打不还手、不跟主人也不瞬移；切回进攻就飞回主人身边（#1386，原版 m_boSlaveRelax）") {
        val s   = sim()
        val p   = join(s.w, "甲", Cell(10, 30))
        val pet = put(s.w, "蛤蟆", Cell(40, 30))
        val foe = put(s.w, "洞蛆", Cell(41, 30))
        pet.adopt(p)
        p.followers += pet.id
        s.w.vitals.setMaxHp(pet, 1_000_000)
        s.w.vitals.setMaxHp(foe, 1_000_000)
        pet.target = Some(foe.id)
        s.flush()
        val toRest = s.cmd(p, GameCmd.SetPetMode(PetMode.Rest))
        val again  = s.cmd(p, GameCmd.SetPetMode(PetMode.Rest))
        s.run(3000)
        // 挨了打也不还手（AnimalObject.Struck 过 IsProperTarget）
        s.w.vitals.strike(Some(foe), pet, Blow(Defence.Armor, 50))
        s.run(3000)
        val restedAt = pet.cell
        val noTarget = pet.target.isEmpty
        val foeHp    = foe.hp
        val toAttack = s.cmd(p, GameCmd.SetPetMode(PetMode.Attack))
        s.run(1000)
        assertTrue(
          toRest.contains(ServerMsg.Notice("宝宝模式：休息", Tone.Good)),
          toRest.contains(ServerMsg.PetMode(PetMode.Rest)),
          again.isEmpty,
          restedAt == Cell(40, 30),
          foeHp == foe.maxHp,
          noTarget,
          toAttack.contains(ServerMsg.Notice("宝宝模式：进攻", Tone.Good)),
          s.views(p.id).petMode == PetMode.Attack,
          pet.cell.chebyshev(p.cell) <= 3
        )
      },
      test("宝宝休息时主人同图传送，宝宝留在原地；换图带着模式走（#1386）") {
        val s   = sim()
        val p   = join(s.w, "甲", Cell(10, 30))
        val pet = put(s.w, "蛤蟆", Cell(11, 30))
        pet.adopt(p)
        p.followers += pet.id
        s.cmd(p, GameCmd.SetPetMode(PetMode.Rest))
        s.w.roster.transfer(p, Place(s.w.mapId, Cell(50, 50)))
        s.flush()
        val stayed = pet.cell == Cell(11, 30)
        s.cmd(p, GameCmd.Teleport(TeleportRef("城市", "盟重省")))
        val d = s.departures.find(_.player == p.id).get
        val s2 = sim()
        val p2 = s2.w.player(s2.w.join(d.data.copy(place = Place(s2.w.mapId, Cell(20, 20))), d.carried)).get
        assertTrue(stayed, d.carried.petMode == PetMode.Rest, p2.petMode == PetMode.Rest, d.data.pets.nonEmpty)
      },
      test("换图带着烈火、逐日蓄力和攻杀计数，技能冷却不清零（过期的不带）；旧快照缺这两项按没蓄、没冷却（#1833）") {
        import zio.json.*
        import FrozenCodecs.given
        val s = sim()
        s.w.tick(Millis(100_000))
        val p = join(s.w, "甲", Cell(10, 30))
        p.fireReady = true
        p.sunReady = true
        p.powerHitCount = 4
        p.powerHitPoint = 2
        p.cooldown(Skill.FireSword.id) = s.w.now + 9_000
        p.cooldown(Skill.SunSword.id) = Millis(100_500)
        s.cmd(p, GameCmd.Teleport(TeleportRef("城市", "盟重省")))
        val d  = s.departures.find(_.player == p.id).get
        val s2 = sim(testMap.copy(id = MapId("U")))
        s2.w.tick(Millis(101_000))
        val p2  = s2.w.player(s2.w.join(d.data.copy(place = Place(s2.w.mapId, Cell(20, 20))), d.carried)).get
        val old = "{}".fromJson[Carried]
        assertTrue(
          d.carried.sword == SwordCharge(fireReady = true, sunReady = true, powerHitCount = 4, powerHitPoint = 2),
          p2.fireReady, p2.sunReady, p2.powerHitCount == 4, p2.powerHitPoint == 2, !p2.powerHitReady,
          p2.cooldown.toMap == Map(Skill.FireSword.id -> Millis(109_000)),
          d.carried.toJson.fromJson[Carried] == Right(d.carried),
          old.map(_.sword) == Right(SwordCharge()), old.map(_.cooldowns) == Right(Map.empty)
        )
      },
      test("宝宝离主人 20 格以内不瞬移，自己走回去（#1210）") {
        val s   = sim()
        val p   = join(s.w, "甲", Cell(10, 30))
        val pet = put(s.w, "蛤蟆", Cell(30, 30))
        pet.adopt(p)
        p.followers += pet.id
        s.run(2500)
        assertTrue(pet.cell.chebyshev(p.cell) >= 12, pet.cell.chebyshev(p.cell) <= 20)
      },
      test("主人在同一张图里传送，宝宝跟到新位置旁边（#1210）") {
        val s   = sim()
        val p   = join(s.w, "甲", Cell(10, 30))
        val pet = put(s.w, "蛤蟆", Cell(11, 30))
        pet.adopt(p)
        p.followers += pet.id
        s.w.roster.transfer(p, Place(s.w.mapId, Cell(50, 50)))
        s.flush()
        assertTrue(p.cell.chebyshev(Cell(50, 50)) <= 1, pet.cell.chebyshev(p.cell) <= 2)
      },
      test("传送菜单：每个目的地都是游戏里有的地图，传到别的图交给服务端；菜单表里没有的目的地拒绝（#1532）") {
        val s    = sim()
        val p    = join(s.w, "甲", Cell(30, 30))
        val list = mir.tuning.Tables.builtin.teleports.rows
        val dest = list(1)
        s.flush()
        s.cmd(p, GameCmd.Teleport(TeleportRef("沃玛", "盟重省")))
        val refused = s.w.player(p.id).isDefined && s.departures.isEmpty
        s.cmd(p, GameCmd.Teleport(TeleportRef("城市", "盟重省")))
        assertTrue(
          list.size > 10,
          list.forall(t => catalog.map(t.map).isDefined),
          refused,
          s.departures.map(_.to) == Vector(Place(dest.map, dest.at)),
          s.w.player(p.id).isEmpty
        )
      }
    ),
    suite("多人")(
      test("组队分经验（#1220，照原版 GainExp）：同图 12 格内活着的队友按人数加成后按等级分，远的、死的、不在队里的不分") {
        val team = Set("甲", "乙", "丙", "丁")
        val w    = World(catalog, testMap, Terrain.open(60, 60), Rng.seeded(1), UidSource.counter(1_000_000), Millis(0), n => if team(n) then team.toSeq else Nil)
        val s    = Sim(w)
        val a    = join(w, "甲", Cell(20, 30))
        val b    = join(w, "乙", Cell(28, 38)) // 横竖都在 12 格内
        val far  = join(w, "丙", Cell(20, 43)) // 纵向 13 格：不分
        val dead = join(w, "丁", Cell(21, 30))
        val out  = join(w, "戊", Cell(22, 30)) // 不在队里
        a.level = 1
        b.level = 3
        w.vitals.damage(dead, 1_000_000, None)
        val chick = put(w, "鸡", Cell(21, 31))
        s.flush()
        def gained(p: Player, got: Map[ActorId, Vector[ServerMsg]]): Long =
          got.getOrElse(p.id, Vector.empty).collect { case ServerMsg.Notice(t, _) if t.startsWith("获得经验 ") => t.drop(5).toLong }.sum
        w.vitals.damage(chick, 1_000_000, Some(a.id))
        val got   = s.flush()
        val exp   = Rates.killExp(chick.defn.exp, 1.0)
        val total = math.round(exp.value * 1.3)
        assertTrue(
          exp.value > 0,
          gained(a, got) == math.round(total / 4.0 * 1),
          gained(b, got) == math.round(total / 4.0 * 3),
          gained(far, got) == 0L, gained(dead, got) == 0L, gained(out, got) == 0L
        )
      },
      test("组队但附近没有活着的队友：打死怪的人照常全拿") {
        val w = World(catalog, testMap, Terrain.open(60, 60), Rng.seeded(1), UidSource.counter(1_000_000), Millis(0), _ => Seq("甲", "乙"))
        val s = Sim(w)
        val a = join(w, "甲", Cell(20, 30))
        join(w, "乙", Cell(50, 50))
        val chick = put(w, "鸡", Cell(21, 30))
        s.flush()
        w.vitals.damage(chick, 1_000_000, Some(a.id))
        val got = s.flush().getOrElse(a.id, Vector.empty)
        assertTrue(got.contains(ServerMsg.Notice(s"获得经验 ${Rates.killExp(chick.defn.exp, 1.0).value}", Tone.Good)))
      },
      test("两人同图互相看见，视野副本与世界一致") {
        val s = sim()
        val a = join(s.w, "甲", Cell(30, 30))
        val b = join(s.w, "乙", Cell(33, 30))
        s.flush()
        val va = s.views(a.id)
        val vb = s.views(b.id)
        assertTrue(
          va.actors.contains(b.id), vb.actors.contains(a.id),
          va.actors(b.id).look == Look.Human("乙", Job.Warrior, Sex.Male, 1, Some(ItemName("铁剑")), Some(ItemName("布衣(男)")), level = b.level),
          s.consistent(a), s.consistent(b)
        )
      },
      test("别人升级后旁人看到的等级跟着变（#1623：锁定信息卡写等级）") {
        val s = sim()
        val a = join(s.w, "甲", Cell(30, 30))
        val b = join(s.w, "乙", Cell(33, 30))
        s.flush()
        val start  = a.level
        val before = s.views(b.id).actors(a.id).look
        s.w.vitals.gainExp(a, Rates.killExp(1_000_000, 1.0))
        s.flush()
        val after = s.views(b.id).actors(a.id).look
        assertTrue(
          before.asInstanceOf[Look.Human].level == start,
          a.level > start,
          after.asInstanceOf[Look.Human].level == a.level,
          s.consistent(b)
        )
      },
      test("别人开魔法盾旁人看得见，后进视野的也看得见，到期一起消失（#1297）") {
        val s = sim()
        val a = join(s.w, "甲", Cell(30, 30))
        val b = join(s.w, "乙", Cell(33, 30))
        s.flush()
        val before = s.views(b.id).actors(a.id).auras
        s.w.conditions.addStatus(a, Status.Shielded(2), 5_000)
        s.flush()
        val seenB = s.views(b.id).actors(a.id).auras
        val c     = join(s.w, "丙", Cell(30, 33))
        s.flush()
        val seenC = s.views(c.id).actors(a.id).auras
        s.run(6_000)
        assertTrue(
          before.isEmpty,
          seenB == Set(Aura.MagicShield), seenC == Set(Aura.MagicShield),
          s.views(b.id).actors(a.id).auras.isEmpty, s.views(c.id).actors(a.id).auras.isEmpty,
          s.views(a.id).actors(a.id).auras.isEmpty,
          s.consistent(a), s.consistent(b)
        )
      },
      test("魔法盾挡满上限就破：最后一下只挡剩下的，破了旁人看不到光效（#1373）") {
        val s = sim()
        val a = join(s.w, "甲", Cell(30, 30))
        val b = join(s.w, "乙", Cell(33, 30))
        a.hp = 5_000
        s.w.conditions.addStatus(a, Status.Shielded(0), 60_000) // 0 级：挡 40%，共 200
        s.flush()
        val shown = s.views(b.id).actors(a.id).auras
        s.w.vitals.damage(a, 300, None)                          // 挡 120，掉 180
        val afterFirst = a.statuses.find { case x: Status.Shielded => x.absorbed }
        val hp1 = a.hp
        s.w.vitals.damage(a, 300, None)                          // 只剩 80 可挡，掉 220，盾破
        val hp2 = a.hp
        s.flush()
        assertTrue(
          shown == Set(Aura.MagicShield), afterFirst == Some(120),
          hp1 == 5_000 - 180, hp2 == hp1 - 220,
          !a.statuses.has(StatusKind.Shield), s.views(b.id).actors(a.id).auras.isEmpty
        )
      },
      test("各打各的怪；怪的血量、死活以世界为准，两人看到的一样") {
        val s  = sim(seed = 7)
        val a  = join(s.w, "甲", Cell(20, 30))
        val b  = join(s.w, "乙", Cell(26, 30))
        val ma = put(s.w, "鸡", Cell(21, 30))
        val mb = put(s.w, "鸡", Cell(27, 30))
        s.flush()
        (1 to 40).foreach { _ =>
          if !ma.dead then s.w.handle(a.id, GameCmd.Attack(Dir.Right, Some(ma.id)))
          if !mb.dead then s.w.handle(b.id, GameCmd.Attack(Dir.Right, Some(mb.id)))
          s.run(1000)
        }
        val va = s.views(a.id)
        val vb = s.views(b.id)
        assertTrue(
          ma.dead, mb.dead,
          a.exp.value > 0, b.exp.value > 0,
          va.actors.get(mb.id).map(_.dead) == vb.actors.get(mb.id).map(_.dead),
          s.consistent(a), s.consistent(b)
        )
      },
      test("掉落保护按「掉下的时刻 + 现在表里的 lootWardMs」现算（#1586）：换表后已在地上的也跟着变，换回来复原") {
        import mir.tuning.{Builtin, GlobalRates, Tables, Tuning}
        val s = sim()
        val p = join(s.w, "甲", Cell(30, 30))
        s.w.dropAt(p.cell, Loot.Coins(Gold(5)), Some("乙"))
        val g  = s.w.groundItems.head
        val t0 = g.droppedAt
        val longer = Tables.decode(Builtin.files.updated(GlobalRates.File, Builtin.files(GlobalRates.File).split("\n", -1).map { l =>
          val c = l.split("\t", -1)
          if c.head == "lootWardMs" then c.updated(1, "120000").mkString("\t") else l
        }.mkString("\n"))).fold(e => throw AssertionError(e.mkString("；")), identity)
        val before = g.ward
        val during = Tuning.withTables(longer)((g.ward, g.ward.exists(_.admits("甲", Nil, t0 + 90_000))))
        assertTrue(
          before == Some(mir.rules.Ward("乙", t0 + Rates.lootWardMs)), Rates.lootWardMs == 60_000L,
          during == (Some(mir.rules.Ward("乙", t0 + 120_000)), false),
          g.ward.exists(_.admits("甲", Nil, t0 + 90_000))
        )
      },
      test("挂机要的视野（#1483）：旁人看得到怪归谁、待回治疗量、地上东西的保护；亲手打怪后算在打它，停手 3 秒不算；只捡点名的那几件") {
        val s = sim()
        val p = join(s.w, "甲", Cell(30, 30))
        val q = join(s.w, "乙", Cell(33, 30))
        val m = put(s.w, "半兽人", Cell(31, 30))
        m.statuses.put(Status.Seized, Millis(Long.MaxValue / 2))
        s.w.vitals.setMaxHp(m, 100_000)
        m.hp = 100_000
        s.run(100)
        p.busyUntil = s.w.now
        s.cmd(p, GameCmd.Attack(Dir.Right, Some(m.id)))
        s.w.vitals.strike(Some(p), m, Blow(Defence.Pierce, 10)): Unit
        s.flush()
        val claimSeen = s.views(q.id).actors.get(m.id).flatMap(_.claim).contains(p.id)
        val fighting  = p.foe(s.w.now).contains(m.id)
        s.run(3500)
        val stopped = p.foe(s.w.now).isEmpty
        q.hp = 50_000
        s.w.vitals.mend(q, 100)
        s.flush()
        val mendSeen = s.views(p.id).actors.get(q.id).exists(_.mending == 100)
        s.w.dropAt(p.cell, Loot.Coins(Gold(7)))
        s.w.dropAt(p.cell, Loot.Coins(Gold(5)), Some("乙"))
        s.flush()
        val wards = s.views(p.id).ground.values.map(_.ward.map(_.owner)).toSet
        val here  = s.w.groundItems.filter(_.cell == p.cell).map(_.id).toSet
        val g0    = p.gold
        s.cmd(p, GameCmd.PickUpOnly(Set.empty))
        val untouched = p.gold == g0
        s.cmd(p, GameCmd.PickUpOnly(here))
        assertTrue(claimSeen, fighting, stopped, mendSeen, wards == Set(Some("乙"), None), here.size == 1, untouched, p.gold == Gold(g0.value + 7), s.w.groundItems.size == 1)
      },
      test("掉落以世界为准：一人打死怪，附近两人看到同样的地上物品，只有一人捡得到") {
        val s = sim(seed = 3)
        val a = join(s.w, "甲", Cell(20, 30))
        val b = join(s.w, "乙", Cell(24, 30))
        a.settings = a.settings.copy(autoPickup = false)
        b.settings = b.settings.copy(autoPickup = false)
        s.w.dropAt(Cell(21, 30), Loot.Coins(Gold(500)))
        s.flush()
        val seenA = s.views(a.id).ground.values.toSet
        val seenB = s.views(b.id).ground.values.toSet
        val g     = s.w.groundItems.head
        s.w.grid.teleportActor(a, g.cell)
        s.cmd(a, GameCmd.PickUp)
        s.w.grid.teleportActor(a, Cell(g.cell.x - 2, g.cell.y))
        s.w.grid.teleportActor(b, g.cell)
        val gold0 = b.gold
        s.cmd(b, GameCmd.PickUp)
        assertTrue(
          seenA == seenB, seenA.size == 1,
          a.gold == Gold(800), b.gold == gold0,
          s.views(a.id).ground.isEmpty, s.views(b.id).ground.isEmpty
        )
      },
      test("地上的东西不落在出入口格上：门上、门边打死怪或丢东西，附近占满了也换到别的格（#1963）") {
        henDrops(line("木剑", 1, 1)) {
        val (mapId, routes) = catalog.routesByMap.find(_._2.nonEmpty).get
        val map   = catalog.map(mapId).get
        val w     = world(map)
        val doors = routes.map(_.at).toSet
        val door  = routes.head.at
        val p     = join(w, "甲", Cell(door.x + 5, door.y))
        p.settings = p.settings.copy(autoPickup = false)
        // 门上掉 60 堆（半径内的格子不够放，逼出「叠放」那条路），门边再掉几堆
        (1 to 60).foreach(i => w.dropAt(door, Loot.Coins(Gold(i))))
        (1 to 5).foreach(i => w.dropAt(Cell(door.x + 1, door.y), Loot.Coins(Gold(i))))
        val hen = put(w, "鸡", door)
        w.vitals.damage(hen, 100_000, Some(p.id))
        val swords = w.groundItems.count(_.loot match { case Loot.Item(it) => it.name == ItemName("木剑"); case _ => false })
        assertTrue(
          hen.dead, swords == 1,
          w.groundItems.size == 66,
          w.groundItems.forall(g => !doors.contains(g.cell)),
          w.groundItems.forall(_.cell.chebyshev(door) <= World.DropSearchRadius + 1)
        )
        }
      },
      test("一只怪最多掉 10 件：掷中 13 件时留最稀有的，金币照掉不占名额（#1241）；金币、药和祝福油直接进归属者身上（#1328、#1389）") {
        // 药掷 11 次各一叠（必中）+ 祝福油（99/100，比药稀有）+ 裁决之杖（49/50，最稀有）+ 金币；种子 1 下都掷中
        henDrops(line("金创药(小量)", 1, 1, rolls = 11), line("祝福油", 99, 100), line("裁决之杖", 49, 50), line("金币", 1, 1, 100)) {
        val cat  = catalog
        val w    = World(cat, testMap, Terrain.open(testMap.width, testMap.height), Rng.seeded(1), UidSource.counter(1_000_000), Millis(0))
        val p    = join(w, "甲", Cell(20, 30))
        def pots = (p.bag.iterator ++ p.belt.iterator).flatten.filter(_.name == ItemName("金创药(小量)")).map(_.count).sum
        def oils = (p.bag.iterator ++ p.belt.iterator).flatten.filter(_.name == ItemName("祝福油")).map(_.count).sum
        val (pots0, gold0) = (pots, p.gold)
        val hen  = put(w, "鸡", Cell(21, 30))
        w.vitals.damage(hen, 100_000, Some(p.id))
        val loot  = w.groundItems.map(_.loot).toList
        val items = loot.collect { case Loot.Item(it) => it.name.value }
        assertTrue(
          hen.dead,
          items == List("裁决之杖"),
          pots - pots0 == 8,
          oils == 1,
          p.gold.value > gold0.value,
          loot.count { case Loot.Coins(_) => true; case _ => false } == 0
        )
        }
      },
      test("怪掉的药放不下（包裹和快捷栏满了）照旧掉地上，带归属保护（#1328）") {
        henDrops(line("金创药(中量)", 1, 1), line("金币", 1, 1, 100)) {
        val cat  = catalog
        val w    = World(cat, testMap, Terrain.open(testMap.width, testMap.height), Rng.seeded(1), UidSource.counter(1_000_000), Millis(0))
        val p    = join(w, "甲", Cell(20, 30))
        p.settings = p.settings.copy(autoPickup = false)
        val pot  = cat.item(ItemName("金创药(中量)")).get
        p.bag.indices.foreach(i => p.bag(i) = w.newItem(ItemName("木剑")))
        p.belt.indices.foreach(i => p.belt(i) = w.newItem(ItemName("木剑")))
        val gold0 = p.gold
        val hen  = put(w, "鸡", Cell(21, 30))
        w.vitals.damage(hen, 100_000, Some(p.id))
        val ground = w.groundItems.toList
        assertTrue(
          !Inventory.hasRoom(p, pot),
          ground.map(_.loot).collect { case Loot.Item(it) => it.name } == List(pot.name),
          ground.forall(_.ward.exists(_.owner == "甲")),
          p.gold.value > gold0.value
        )
        }
      },
      test("归属照原版（#1158）：先打的人拿经验和掉落，补最后一刀的拿不走；保护 1 分钟内只有他和队友捡得起") {
        henDrops(line("铁剑", 1, 1, rolls = 2)) {
        val cat  = catalog
        val team = Set("甲", "丙")
        val w    = World(cat, testMap, Terrain.open(60, 60), Rng.seeded(1), UidSource.counter(1_000_000), Millis(0), n => if team(n) then team.toSeq else Nil)
        val s    = Sim(w)
        val a    = join(w, "甲", Cell(20, 30))
        val b    = join(w, "乙", Cell(22, 30))
        val c    = join(w, "丙", Cell(40, 40)) // 甲的队友，离得远不分经验
        Seq(a, b, c).foreach(p => p.settings = p.settings.copy(autoPickup = false))
        val hen = put(w, "鸡", Cell(21, 30))
        w.vitals.damage(hen, 1, Some(a.id))
        w.vitals.damage(hen, 1_000_000, Some(b.id))
        val exp0 = (a.exp, b.exp)
        val drops = w.groundItems.toVector
        def heldIn(p: Player) = p.bag.flatten.count(_.name == ItemName("铁剑"))
        val start = Seq(b, c).map(p => p.id -> heldIn(p)).toMap
        def bagged(p: Player) = heldIn(p) - start(p.id)
        s.flush()
        w.grid.teleportActor(b, drops(0).cell)
        val refused = s.cmd(b, GameCmd.PickUp).contains(ServerMsg.Notice("在一定时间以内无法捡起此物品！", Tone.Bad)) && bagged(b) == 0
        w.grid.teleportActor(c, drops(0).cell)
        s.cmd(c, GameCmd.PickUp)
        val mateOk = bagged(c) == 1
        w.tick(w.now + Rates.lootWardMs)
        w.grid.teleportActor(b, drops(1).cell)
        s.cmd(b, GameCmd.PickUp)
        assertTrue(
          hen.dead, exp0._1.value > 0, exp0._2.value == 0L,
          drops.size == 2, drops.forall(_.ward.exists(_.owner == "甲")),
          refused, mateOk, bagged(b) == 1
        )
        }
      },
      test("归属者停手超过 6 秒就作废，下一个打它的人接手（#1158）") {
        val w   = world()
        val s   = Sim(w)
        val a   = join(w, "甲", Cell(20, 30))
        val b   = join(w, "乙", Cell(40, 30))
        val hen = put(w, "鸡", Cell(30, 30))
        w.vitals.damage(hen, 1, Some(a.id))
        s.run(6500)
        w.vitals.damage(hen, 1, Some(b.id))
        w.vitals.damage(hen, 1_000_000, Some(a.id))
        assertTrue(hen.dead, b.exp.value > 0, a.exp.value == 0L, w.groundItems.forall(_.ward.exists(_.owner == "乙")))
      },
      test("一人换图后从另一人视野消失") {
        val s = sim()
        val a = join(s.w, "甲", Cell(30, 30))
        val b = join(s.w, "乙", Cell(32, 30))
        s.flush()
        val before = s.views(b.id).actors.contains(a.id)
        s.w.handle(a.id, GameCmd.Teleport(TeleportRef("城市", "比奇省")))
        val got = s.flush()
        assertTrue(
          before,
          got(b.id).contains(ServerMsg.Disappear(a.id)),
          !s.views(b.id).actors.contains(a.id),
          s.departures.exists(_.player == a.id),
          s.consistent(b)
        )
      },
      test("喝了普通药马上换图：待回池里没回完的药、魔法盾跟到新图接着生效（#1170、#1728）") {
        val s   = sim()
        val p   = join(s.w, "甲", Cell(30, 30), tough = false)
        val pot = p.belt.flatten.head
        val hp  = catalog.item(pot.name).map(_.kind).collect { case mir.data.ItemKind.Potion(h, _, false) => h }.get
        p.settings = p.settings.copy(autoHpPercent = 0, rescueHpPercent = 0) // 只看这一瓶，不让自动喝药再补
        p.hp = 1
        s.w.conditions.addStatus(p, Status.Shielded(2), 60_000)
        s.cmd(p, GameCmd.UseItem(pot.uid))
        s.w.handle(p.id, GameCmd.Teleport(TeleportRef("城市", "比奇省")))
        s.flush()
        val d   = s.departures.find(_.player == p.id).get
        val s2  = sim(testMap.copy(id = MapId("U")))
        val p2  = s2.w.player(s2.w.join(d.data.copy(place = Place(s2.w.mapId, Cell(30, 30))), d.carried)).get
        p2.lastRegen = Millis(Long.MaxValue / 2) // 只看药，不让它自然回血
        val pool = p2.refill.map(_.pools.hp)
        val ticks = (hp + mir.rules.Refill.drugPerTick(p2.level) - 1) / mir.rules.Refill.drugPerTick(p2.level)
        s2.run(ticks * mir.rules.Refill.tickMs(p2.level) + 100)
        assertTrue(
          s.w.player(p.id).isEmpty,
          pool.contains(hp),
          p2.hp == math.min(p2.stats.maxHp, 1 + hp),
          p2.refill.isEmpty,
          s2.w.visibility.selfView(p2).status.shieldUntil.contains(Millis(60_000))
        )
      },
      test("停服重启后带回来的药池（#1737）：下一拍从进图起算，不一口补回停服期间欠的拍") {
        val s  = sim()
        s.w.tick(Millis(600_000))
        val d  = CharacterData.newbie(catalog, "乙", Job.Warrior, Sex.Male, UidSource.counter(777000))
        // 停服前的节拍时刻：比现在早 10 分钟
        val c  = Carried(refill = Some(Refilling(mir.rules.Refill.Pools(500, 0, 0), Millis(1_000))))
        val p  = s.w.player(s.w.join(d.copy(place = Place(s.w.mapId, Cell(30, 30)), hp = Hp(1)), c)).get
        p.lastRegen = Millis(Long.MaxValue / 2)
        p.settings = p.settings.copy(autoHpPercent = 0, rescueHpPercent = 0)
        val hp0 = p.hp
        s.run(50)
        val (per, gap) = (mir.rules.Refill.drugPerTick(p.level), mir.rules.Refill.tickMs(p.level))
        val early = p.hp
        s.run(gap)
        assertTrue(early == hp0, p.hp == hp0 + per)
      },
      test("普通药照原版（#1728）：狂按几瓶只攒进待回池，一拍只回 等级÷10+5 点；过一拍才回第一下；血满了池子作废") {
        val s   = sim()
        val p   = join(s.w, "甲", Cell(30, 30), tough = false)
        p.settings = p.settings.copy(autoHpPercent = 0, rescueHpPercent = 0)
        p.lastRegen = Millis(Long.MaxValue / 2)
        val at  = p.belt.indexWhere(_.isDefined)
        val pot = p.belt(at).get.copy(count = 5)
        p.belt(at) = Some(pot)
        val hp  = catalog.item(pot.name).map(_.kind).collect { case mir.data.ItemKind.Potion(h, _, false) => h }.get
        val bottles = 3
        p.hp = 1
        (1 to bottles).foreach(_ => s.cmd(p, GameCmd.UseItem(pot.uid)))
        val (per, gap) = (mir.rules.Refill.drugPerTick(p.level), mir.rules.Refill.tickMs(p.level))
        val (hpNow, pool) = (p.hp, p.refill.map(_.pools.hp))
        s.run(gap + 20)
        val oneTick = p.hp
        p.hp = p.maxHp - 1
        s.run(gap * 2)
        assertTrue(
          p.belt(at).exists(_.count == 5 - bottles), hpNow == 1, pool.contains(hp * bottles), oneTick == 1 + per,
          p.hp == p.maxHp, p.refill.isEmpty
        )
      },
      test("普通药分战斗中、脱离战斗（#1760）：5 秒内挨过打照原版每拍量，脱离战斗每拍至少回上限的 2%") {
        val s   = sim()
        val p   = join(s.w, "甲", Cell(30, 30), tough = false)
        p.settings = p.settings.copy(autoHpPercent = 0, rescueHpPercent = 0)
        p.lastRegen = Millis(Long.MaxValue / 2)
        p.stats = p.stats.copy(maxHp = 10_000, maxMp = 10_000)
        val (per, gap) = (mir.rules.Refill.drugPerTick(p.level), mir.rules.Refill.tickMs(p.level))
        val fast = mir.rules.Refill.calmFloor(10_000)
        p.hp = 1
        p.mp = 0
        s.w.vitals.drink(p, 5_000, 5_000)
        s.run(gap + 20)
        val calm = (p.hp, p.mp)
        p.brawlAt = Some(s.w.now) // 刚挨了一下
        val before = p.hp
        s.run(gap)
        val fighting = p.hp - before
        s.run(mir.rules.Refill.calmMs)
        val late = p.hp
        s.run(gap)
        val back = p.hp - late
        p.engaged = Some(Engaged(p.id, s.w.now)) // 自己刚出了手
        val swung = p.hp
        s.run(gap)
        assertTrue(
          mir.rules.Refill.calmMs == 5_000, mir.rules.Refill.calmPct == 2, fast == 200, per < fast,
          calm == (1 + fast, fast), fighting == per, back == fast, p.hp - swung == per
        )
      },
      test("脱离战斗的下限不比原版每拍量少（#1760）：上限小的低等级照原版；最后一次打仗之后满 5 秒才算脱离战斗") {
        import mir.rules.Refill
        val lv = 30
        assertTrue(
          Refill.draw(lv, Refill.Pace.Calm(100, 100)) == Refill.Draw(Refill.drugPerTick(lv), Refill.drugPerTick(lv)),
          Refill.draw(lv, Refill.Pace.Calm(10_000, 100)) == Refill.Draw(200, Refill.drugPerTick(lv)),
          Refill.draw(lv, Refill.Pace.Fighting) == Refill.Draw(Refill.drugPerTick(lv), Refill.drugPerTick(lv)),
          Refill.Pace.of(Some(Millis(1_000)), Millis(5_999), 1, 1) == Refill.Pace.Fighting,
          Refill.Pace.of(Some(Millis(1_000)), Millis(6_000), 1, 1) == Refill.Pace.Calm(1, 1),
          Refill.Pace.of(None, Millis(6_000), 1, 1) == Refill.Pace.Calm(1, 1)
        )
      },
      test("挑药（#1482）：只在本档里挑回得最多的，本档没有就不挑") {
        import mir.rules.{AutoRules, PotionTier}
        val pots = List[(String, ItemKind.Potion)]("红" -> ItemKind.Potion(90, 0, false), "蓝" -> ItemKind.Potion(0, 150, false),
          "太阳水" -> ItemKind.Potion(30, 40, true), "疗伤药" -> ItemKind.Potion(200, 350, true))
        assertTrue(
          AutoRules.pickPotion(pots, PotionTier.Regular, _.hp).contains("红"),
          AutoRules.pickPotion(pots, PotionTier.Rescue, _.hp).contains("疗伤药"),
          AutoRules.pickPotion(pots, PotionTier.Regular, _.mp).contains("蓝"),
          AutoRules.pickPotion(pots.take(1), PotionTier.Rescue, _.hp).isEmpty
        )
      },
      test("诱惑宝宝换图带着血量，身板按现在的怪物表那行（#1209；#1588 起身上被改过的身板换图后回到表里的数，血按比例）") {
        val s    = sim()
        val p    = join(s.w, "甲", Cell(30, 30))
        val pet  = put(s.w, "蛤蟆", Cell(31, 30))
        val row  = mir.rules.PetBody.of(pet.defn)
        pet.adopt(p)
        p.followers += pet.id
        pet.hp = row.hp / 2
        val hp   = pet.hp
        val twin = put(s.w, "蛤蟆", Cell(32, 30))
        twin.adopt(p)
        p.followers += twin.id
        // 身上被改过的身板（旧表收服的那种）：上限翻倍、血正好一半
        s.w.vitals.shape(twin, row.copy(hp = row.hp * 2, ac = Span(11, 12)), Some(2 * hp))
        s.w.handle(p.id, GameCmd.Teleport(TeleportRef("城市", "比奇省")))
        s.flush()
        val d   = s.departures.find(_.player == p.id).get
        val s2  = sim(testMap.copy(id = MapId("U")))
        val p2  = s2.w.player(s2.w.join(d.data.copy(place = Place(s2.w.mapId, Cell(30, 30))), d.carried)).get
        val got = p2.followers.flatMap(s2.w.actor).collect { case m: Monster => m }.toList
        assertTrue(got.size == 2, got.forall(_.body == row), got.forall(_.hp == hp), hp > 0)
      },
      test("窄通道里宝宝多：上线时附近放不下的往远处放、再放不下叠在主人脚下，一只不丢并记日志（#1402）") {
        // 60×5 的图只有 y=2 一行能走：主人两边 12 格内共 24 个空格，30 只宝宝里 6 只要叠在主人脚下
        val flags = Array.tabulate[Byte](60 * 5)(i => if i / 60 == 2 then 0 else 1)
        val map   = testMap.copy(width = 60, height = 5)
        val w     = World(catalog, map, Terrain.fromFlags(60, 5, flags), Rng.seeded(1), UidSource.counter(1_000_000), Millis(0))
        val body  = mir.rules.PetBody(500, Span(20, 30), Span(11, 12), Span(13, 14))
        // 用召唤的骷髅：诱惑来的上线只留 6 只（#1431）
        val pets  = List.fill(30)(PetData(mir.rules.SpellRules.SkeletonPet, 400, body, 0))
        val d     = CharacterData.newbie(catalog, "甲", Job.Taoist, Sex.Male, UidSource.counter(7_000))
        val p     = w.player(w.join(d.copy(place = Place(w.mapId, Cell(30, 2)), pets = pets))).get
        val got   = p.followers.toList.flatMap(w.actor)
        val far   = got.count(_.cell.chebyshev(p.cell) > 3)
        val piled = w.flush().chronicle.collect { case e: Chronicle.PetStacked => e }
        assertTrue(
          got.size == 30,
          got.forall(_.cell.y == 2),
          far == 24 - 6,
          piled.size == 6,
          piled.forall(e => e.master == "甲" && e.at == Cell(30, 2)),
          got.count(_.cell == p.cell) == 6
        )
      },
      test("离开视野范围就消失，走回来重新出现") {
        val s = sim()
        val a = join(s.w, "甲", Cell(5, 30))
        val b = join(s.w, "乙", Cell(8, 30))
        s.flush()
        s.w.grid.teleportActor(b, Cell(5 + World.ViewRange + 3, 30))
        s.flush()
        val gone = !s.views(a.id).actors.contains(b.id)
        s.w.grid.teleportActor(b, Cell(9, 30))
        s.flush()
        assertTrue(gone, s.views(a.id).actors.contains(b.id), s.consistent(a), s.consistent(b))
      },
      test("一群人打一群怪跑 60 秒，每一步视野副本都与世界一致") {
        val s    = sim(seed = 11)
        val ps   = List(join(s.w, "甲", Cell(20, 20)), join(s.w, "乙", Cell(25, 25), Job.Wizard), join(s.w, "丙", Cell(40, 40), Job.Taoist))
        List("鸡", "鹿", "稻草人", "钉耙猫", "多钩猫", "半兽人", "食人花", "洞蛆").zipWithIndex.foreach { (n, i) =>
          put(s.w, n, Cell(15 + i * 4, 22 + (i % 3) * 5))
        }
        val rng = Rng.seeded(5)
        val bad = (1 to 600).count { step =>
          ps.foreach { p =>
            rng.random(4) match
              case 0 => s.w.handle(p.id, GameCmd.Walk(p.cell, Dir.fromCode(rng.random(8))))
              case 1 => s.w.handle(p.id, GameCmd.Attack(Dir.fromCode(rng.random(8)), None))
              case 2 => s.w.handle(p.id, GameCmd.Turn(Dir.fromCode(rng.random(8))))
              case _ => ()
          }
          s.w.tick(s.w.now + 100)
          s.flush()
          !ps.forall(s.consistent)
        }
        assertTrue(bad == 0)
      }
    ),
    suite("人物穿怪（#1240）")(
      test("被怪堵在角落：走到怪身上、跑过两只怪都行，怪还在原地；离开后格子还给怪") {
        val s  = sim()
        val p  = join(s.w, "甲", Cell(0, 0))
        val ms = List(Cell(1, 0), Cell(0, 1), Cell(1, 1)).map(put(s.w, "蛤蟆", _))
        s.flush()
        val walked = s.cmd(p, GameCmd.Walk(Cell(0, 0), Dir.DownRight)).contains(ServerMsg.MoveOk)
        val onTop  = p.cell == Cell(1, 1) && s.w.occupants(Cell(1, 1)).map(_.id) == List(ms(2).id, p.id)
        // 跑：起点 (0,0)，(1,1)、(2,2) 都站着怪，一口气跑到 (2,2)
        val s2 = sim()
        val q  = join(s2.w, "乙", Cell(0, 0))
        List(Cell(1, 0), Cell(0, 1), Cell(1, 1), Cell(2, 2)).foreach(put(s2.w, "蛤蟆", _))
        s2.flush()
        val ran = s2.cmd(q, GameCmd.Run(Cell(0, 0), Dir.DownRight)).contains(ServerMsg.MoveOk) && q.cell == Cell(2, 2)
        // 走开后那格只剩怪
        s.run(1000)
        val left = s.cmd(p, GameCmd.Walk(Cell(1, 1), Dir.Right)).contains(ServerMsg.MoveOk) &&
          s.w.occupants(Cell(1, 1)).map(_.id) == List(ms(2).id)
        assertTrue(walked, onTop, ran, left, ms.forall(m => !m.dead))
      },
      test("别的玩家照旧挡路；怪不能走进玩家站的格子（叠着怪和人的格子也不行）") {
        val s = sim()
        val p = join(s.w, "甲", Cell(10, 10))
        val q = join(s.w, "乙", Cell(11, 10))
        val m = put(s.w, "蛤蟆", Cell(10, 12))
        s.flush()
        val blocked = s.cmd(p, GameCmd.Walk(Cell(10, 10), Dir.Right)).contains(ServerMsg.MoveDenied(Cell(10, 10), p.dir))
        s.run(1000)
        s.cmd(p, GameCmd.Walk(Cell(10, 10), Dir.Down)): Unit
        s.run(1000)
        s.cmd(p, GameCmd.Walk(Cell(10, 11), Dir.Down)): Unit
        val stacked = p.cell == Cell(10, 12)
        assertTrue(
          blocked, stacked,
          !s.w.walkableFor(m)(Cell(11, 10)), !s.w.walkableFor(m)(Cell(10, 12)), !s.w.canEnter(Cell(10, 12)),
          s.w.walkableFor(q)(Cell(10, 12)) == false // 叠着玩家的格子别的玩家也进不去
        )
      },
      test("尸体不挡路（#1624）：死了的玩家、怪让出格子，玩家能走上去、怪能走进去，寻路直穿；复活重新占格") {
        val s = sim()
        val p = join(s.w, "甲", Cell(10, 10))
        val q = join(s.w, "乙", Cell(11, 10), tough = false)
        val m = put(s.w, "蛤蟆", Cell(12, 10))
        val n = put(s.w, "蛤蟆", Cell(14, 14))
        s.flush()
        s.w.vitals.damage(q, q.hp, None)
        s.w.vitals.damage(m, m.hp, None)
        val freed = q.dead && m.dead && s.w.occupants(Cell(11, 10)).isEmpty && s.w.occupants(Cell(12, 10)).isEmpty &&
          s.w.canEnter(Cell(11, 10)) && s.w.walkableFor(n)(Cell(11, 10)) && s.w.walkableFor(p)(Cell(12, 10))
        // 两具尸体上下夹着活怪成一条窄道：寻路从 (10,10) 到 (13,10) 直穿尸体 3 步（尸体挡路就得绕 5 步以上）
        List(Cell(11, 9), Cell(11, 11), Cell(12, 9), Cell(12, 11)).foreach(put(s.w, "蛤蟆", _))
        val straight = mir.terrain.Path.find(s.w.canEnter, Cell(10, 10), Cell(13, 10), 100, adjacent = false).exists(_.size == 3)
        val walked   = s.cmd(p, GameCmd.Walk(Cell(10, 10), Dir.Right)).contains(ServerMsg.MoveOk) && p.cell == Cell(11, 10)
        // 怪原地爬起（僵尸）重新占格
        s.w.vitals.reviveMonster(m)
        val monBack = s.w.occupants(Cell(12, 10)).map(_.id) == List(m.id)
        // 玩家回城复活：不留在尸体那格，到了城里（在本图时）重新占格
        s.cmd(q, GameCmd.Revive): Unit
        val personBack = !q.dead && !s.w.occupants(Cell(11, 10)).exists(_.id == q.id) &&
          (!s.w.present(q) || s.w.occupants(q.cell).exists(_.id == q.id))
        assertTrue(freed, straight, walked, monBack, personBack)
      },
      test("站在锁定的怪身上时，寻路「走到旁边」会先挪开一格") {
        val t    = Terrain.open(10, 10)
        val path = mir.terrain.Path.find(t.walkable, Cell(5, 5), Cell(5, 5), 100, adjacent = true)
        assertTrue(path.exists(_.size == 1), mir.terrain.Path.find(t.walkable, Cell(5, 5), Cell(5, 5), 100, adjacent = false).contains(Nil))
      },
      test("挥刀打前面一格：那格叠着怪和玩家时打得到怪") {
        val s = sim()
        val p = join(s.w, "甲", Cell(10, 10))
        val q = join(s.w, "乙", Cell(20, 20))
        val m = put(s.w, "蛤蟆", Cell(11, 10))
        s.w.grid.teleportActor(q, Cell(11, 10))
        val hp = m.hp
        (0 until 10).foreach { _ =>
          s.run(1500)
          s.cmd(p, GameCmd.Attack(Dir.Right, Some(m.id))): Unit
        }
        assertTrue(m.hp < hp || m.dead)
      }
    ),
    suite("防加速（#1319）：早到的指令照收，但提前量不累积")(
      test("每步都抢早发走路：10 步至少花 9×600−余量 毫秒（旧规则每步都快一个余量）") {
        val s  = sim()
        val p  = join(s.w, "甲", Cell(30, 30))
        s.flush()
        // 改版客户端：每 50 毫秒都试一次，能收就收
        val oks = Iterator.continually {
          s.run(50)
          val dir = if p.cell.x < 35 then Dir.Right else Dir.Left
          Option.when(s.cmd(p, GameCmd.Walk(p.cell, dir)).contains(ServerMsg.MoveOk))(s.w.now)
        }.flatten.take(10).toVector
        assertTrue(oks.last - oks.head >= 9L * Pace.WalkMs - World.Slack)
      },
      test("每下都抢早发普通攻击：10 下至少花 9×攻击间隔−余量 毫秒") {
        val s  = sim()
        val p  = join(s.w, "甲", Cell(30, 30))
        s.flush()
        val gap = math.max(Pace.HitAnimMs, p.stats.hitInterval)
        val oks = Iterator.continually {
          s.run(50)
          Option.when(Combat.attack(s.w, p, Dir.Up, World.Slack) == Outcome.Done)(s.w.now)
        }.flatten.take(10).toVector
        assertTrue(oks.last - oks.head >= 9L * gap - World.Slack)
      },
      test("正常节奏带 0~250 毫秒网络抖动：走路、攻击、施法都不被拒") {
        val s  = sim()
        val p  = join(s.w, "甲", Cell(30, 30), job = Job.Wizard)
        s.flush()
        val jitter = Vector(250, 0, 250, 0, 120, 30, 0, 250, 90, 10, 150, 0, 60, 240, 0, 250, 100, 0, 250, 75)
        // 客户端按节奏发，每条在路上多耽搁 jitter 毫秒才到
        def paced(every: Int)(act: => Boolean): Boolean =
          val t0 = s.w.now + 1000
          jitter.zipWithIndex.forall { (j, k) =>
            s.w.tick(t0 + (k.toLong * every + j))
            s.flush()
            act
          }
        val walked = paced(Pace.WalkMs) {
          val dir = if p.cell.x < 35 then Dir.Right else Dir.Left
          s.cmd(p, GameCmd.Walk(p.cell, dir)).contains(ServerMsg.MoveOk)
        }
        val gap = math.max(Pace.HitAnimMs, p.stats.hitInterval)
        val hit = paced(gap)(Combat.attack(s.w, p, Dir.Up, World.Slack) == Outcome.Done)
        // 施法：「忙到」和冷却（火球术 800 毫秒）都容忍抖动（#1321）
        val fireBall = SkillId(1)
        p.skills += LearnedSkill(fireBall, 3, 0, None)
        val dummy = put(s.w, "鸡", p.cell.step(Dir.Up, 3))
        def castAt(skill: SkillId) =
          p.mp = 1000
          dummy.hp = 1_000_000 // 打不死的靶子
          Combat.cast(s.w, p, skill, SpellTarget(dummy.cell, Some(dummy)), World.Slack) == Outcome.Done
        val cast = paced(Pace.SpellIntervalMs)(castAt(fireBall))
        // 冷却比施法间隔长的（雷电术 1000 毫秒）按冷却的节奏发
        val thunder = SkillId(11)
        p.skills += LearnedSkill(thunder, 3, 0, None)
        val cd = mir.model.Skill.of(thunder).flatMap(sk => s.w.catalog.skill(thunder).flatMap(mir.rules.SkillCost.cooldownMs(sk, _, 0))).get
        val cooled = paced(cd)(castAt(thunder))
        assertTrue(walked, hit, cast, cooled, cd > Pace.SpellIntervalMs)
      },
      test("放完魔法走跑只等施法动作、再放魔法等满施法间隔（#1525）") {
        val s = sim()
        val p = join(s.w, "甲", Cell(30, 30), job = Job.Wizard)
        p.skills += LearnedSkill(SkillId(1), 3, 0, None)
        val dummy = put(s.w, "鸡", Cell(30, 26))
        dummy.hp = 1_000_000
        s.flush()
        def fire() = Combat.cast(s.w, p, SkillId(1), SpellTarget(dummy.cell, Some(dummy)))
        val t0 = s.w.now + 1000
        s.w.tick(t0)
        val first = fire()
        s.w.tick(t0 + Pace.SpellAnimMs)
        val again = fire()
        val walked = s.cmd(p, GameCmd.Walk(p.cell, Dir.Down)).contains(ServerMsg.MoveOk)
        s.w.tick(t0 + Pace.SpellIntervalMs + Pace.WalkMs)
        val later = fire()
        assertTrue(first == Outcome.Done, again == Outcome.Busy, walked, later == Outcome.Done)
      },
      test("每次都抢早发雷电术（冷却 1000）：10 次至少花 9×冷却−余量 毫秒（#1321 冷却加了余量也不累积）") {
        val s  = sim()
        val p  = join(s.w, "甲", Cell(30, 30), job = Job.Wizard)
        s.flush()
        val thunder = SkillId(11)
        p.skills += LearnedSkill(thunder, 3, 0, None)
        val dummy = put(s.w, "鸡", p.cell.step(Dir.Up, 3))
        val cd    = mir.model.Skill.of(thunder).flatMap(sk => s.w.catalog.skill(thunder).flatMap(mir.rules.SkillCost.cooldownMs(sk, _, 0))).get
        val oks = Iterator.continually {
          s.run(50)
          p.mp = 1000
          dummy.hp = 1_000_000
          Option.when(Combat.cast(s.w, p, thunder, SpellTarget(dummy.cell, Some(dummy)), World.Slack) == Outcome.Done)(s.w.now)
        }.flatten.take(10).toVector
        assertTrue(oks.last - oks.head >= 9L * cd - World.Slack)
      }
    ),
    suite("非法指令被拒，不能凭空生成物品和金币")(
      test("用、扔、卖不在身上的物品；仓库里没有的取不出；走错起点被拉回") {
        val s    = sim()
        val p    = join(s.w, "甲", Cell(30, 30))
        s.flush()
        val gold = p.gold
        val bag  = s.w.visibility.selfView(p)
        val fake = ItemUid(999_999_999L)
        val r1 = s.cmd(p, GameCmd.UseItem(fake))
        val r2 = s.cmd(p, GameCmd.DropItem(fake))
        val r3 = s.cmd(p, GameCmd.Sell(ActorId(12345), p.belt.flatten.head.uid))
        val r4 = s.cmd(p, GameCmd.Withdraw(StorageAccess.AtNpc(ActorId(12345)), fake))
        val r5 = s.cmd(p, GameCmd.Buy(ActorId(12345), ItemName("木剑")))
        val r6 = s.cmd(p, GameCmd.Walk(Cell(10, 10), Dir.Up))
        val r7 = s.cmd(p, GameCmd.MoveItem(p.belt.flatten.head.uid, ItemPlace.Bag(99)))
        val r8 = s.cmd(p, GameCmd.Equip(p.belt.flatten.head.uid, None))
        def refused(r: Vector[ServerMsg]) = r.exists { case ServerMsg.Refused(_, _) => true; case _ => false }
        assertTrue(
          List(r1, r2, r3, r4, r5, r7, r8).forall(refused),
          r6.contains(ServerMsg.MoveDenied(Cell(30, 30), p.dir)),
          p.gold == gold,
          s.w.visibility.selfView(p).bag == bag.bag, s.w.visibility.selfView(p).belt == bag.belt,
          s.w.groundItems.isEmpty
        )
      },
      test("在商店买东西：钱够才买，离远了不卖，卖出拿一半价钱；买的药并进同名一叠，一叠可以只卖一个") {
        val bichi = catalog.map(MapId("0")).get
        val s     = sim(bichi)
        val shopR = catalog.merchants.find(m => m.map == bichi.id && catalog.goods(m.ref).exists(_.name == ItemName("金创药(小量)"))).get.ref
        val shop  = s.w.actorsNow.collectFirst { case n: Npc if n.ref == shopR => n }.get
        val p     = join(s.w, "甲", shop.cell.step(Dir.Down, 2))
        s.flush()
        val price = catalog.item(ItemName("金创药(小量)")).get.price
        val g0    = p.gold
        s.cmd(p, GameCmd.Buy(shop.id, ItemName("金创药(小量)")))
        val g1    = p.gold
        val notSold = s.cmd(p, GameCmd.Buy(shop.id, ItemName("裁决之杖")))
        p.gold = Gold(0)
        val poor  = s.cmd(p, GameCmd.Buy(shop.id, ItemName("金创药(小量)")))
        p.gold = Gold(1000)
        s.w.grid.teleportActor(p, shop.cell.step(Dir.Down, 10))
        val far   = s.cmd(p, GameCmd.Buy(shop.id, ItemName("金创药(小量)")))
        s.w.grid.teleportActor(p, shop.cell.step(Dir.Down, 2))
        val stack = p.belt.flatten.head
        val uid   = stack.uid
        s.cmd(p, GameCmd.Sell(shop.id, uid, Some(1)))
        val sold1 = p.gold == Gold(1000 + price / 2) && p.belt.flatten.head.count == stack.count - 1
        s.cmd(p, GameCmd.Sell(shop.id, uid))
        def refused(r: Vector[ServerMsg]) = r.exists { case ServerMsg.Refused(_, _) => true; case _ => false }
        assertTrue(
          g1 == Gold(g0.value - price),
          refused(notSold), refused(poor), refused(far),
          sold1,
          p.gold == Gold(1000 + price / 2 * stack.count),
          !p.belt.flatten.exists(_.uid == uid),
          s.consistent(p)
        )
      },
      test("批量买（#1304）：药并成一叠、装备一件一格；金币或格子不够买这么多、数量非法都整单拒绝") {
        val bichi = catalog.map(MapId("0")).get
        val s     = sim(bichi)
        def shopSelling(n: String) =
          val r = catalog.merchants.find(m => m.map == bichi.id && catalog.goods(m.ref).exists(_.name == ItemName(n))).get.ref
          s.w.actorsNow.collectFirst { case npc: Npc if npc.ref == r => npc }.get
        val drug  = shopSelling("金创药(小量)")
        val p     = join(s.w, "甲", drug.cell.step(Dir.Down, 2))
        s.flush()
        def refused(r: Vector[ServerMsg]) = r.exists { case ServerMsg.Refused(_, _) => true; case _ => false }
        def potions = (p.belt.toVector ++ p.bag.toVector).flatten.filter(_.name == ItemName("金创药(小量)"))
        val price  = catalog.item(ItemName("金创药(小量)")).get.price
        p.gold = Gold(price * 30)
        val have0  = potions.map(_.count).sum
        val stacks0 = potions.size
        s.cmd(p, GameCmd.Buy(drug.id, ItemName("金创药(小量)"), 25))
        val bought = potions.map(_.count).sum == have0 + 25 && potions.size == math.max(1, stacks0) && p.gold == Gold(price * 5)
        val poor   = s.cmd(p, GameCmd.Buy(drug.id, ItemName("金创药(小量)"), 6))
        val zero   = s.cmd(p, GameCmd.Buy(drug.id, ItemName("金创药(小量)"), 0))
        val neg    = s.cmd(p, GameCmd.Buy(drug.id, ItemName("金创药(小量)"), -3))
        p.gold = Gold(Int.MaxValue)
        val huge   = s.cmd(p, GameCmd.Buy(drug.id, ItemName("金创药(小量)"), Int.MaxValue))
        val afterBad = p.gold == Gold(Int.MaxValue) && potions.map(_.count).sum == have0 + 25
        // 装备：包裹只剩 2 格时买 3 把整单拒绝，买 2 把正好放满
        val weapon = catalog.merchants.find(m => m.map == bichi.id && catalog.goods(m.ref).exists(g => catalog.item(g.name).exists(d => !mir.data.ItemKind.stacks(d))))
          .flatMap(m => catalog.goods(m.ref).map(_.name).find(n => catalog.item(n).exists(d => !mir.data.ItemKind.stacks(d)))).get
        val smith  = shopSelling(weapon.value)
        s.w.grid.teleportActor(p, smith.cell.step(Dir.Down, 2))
        val filler = ItemInstance.fresh(ItemUid(888_000_000L), catalog.item(weapon).get)
        p.bag.indices.foreach(i => p.bag(i) = Option.when(i >= 2)(filler.copy(uid = ItemUid(888_000_000L + i))))
        val free   = p.bag.count(_.isEmpty)
        val tooMany = s.cmd(p, GameCmd.Buy(smith.id, weapon, free + 1))
        val g2     = p.gold
        s.cmd(p, GameCmd.Buy(smith.id, weapon, free))
        val wprice = catalog.item(weapon).get.price
        assertTrue(
          bought,
          refused(poor), refused(zero), refused(neg), refused(huge),
          afterBad,
          free == 2, refused(tooMany),
          p.bag.forall(_.isDefined),
          p.gold == Gold(g2.value - wprice * free),
          s.consistent(p)
        )
      },
      test("随时出售（#1178）：不用 NPC，一叠可只卖几个，价钱同商店；穿着的、不在身上的、死了都卖不了") {
        val s     = sim()
        val p     = join(s.w, "甲", Cell(30, 30))
        p.settings = p.settings.copy(autoPickup = false)
        s.flush()
        def refused(r: Vector[ServerMsg]) = r.exists { case ServerMsg.Refused(_, _) => true; case _ => false }
        val stack = p.belt.flatten.head
        val each  = mir.rules.Pricing.sell(catalog.item(stack.name).get)
        val g0    = p.gold
        s.cmd(p, GameCmd.QuickSell(stack.uid, Some(1)))
        val one   = p.gold == Gold(g0.value + each) && p.belt.flatten.head.count == stack.count - 1
        val sword = s.w.newItem(ItemName("铁剑")).get
        Inventory.add(catalog, p, sword)
        val swordPrice = mir.rules.Pricing.sell(catalog.item(sword.name).get)
        val g1    = p.gold
        s.cmd(p, GameCmd.QuickSell(sword.uid))
        val soldSword = p.gold == Gold(g1.value + swordPrice) && !p.bag.flatten.exists(_.uid == sword.uid)
        val worn  = p.worn(EquipSlot.Weapon)
        val g2    = p.gold
        val rWorn = s.cmd(p, GameCmd.QuickSell(worn.uid))
        val rFake = s.cmd(p, GameCmd.QuickSell(ItemUid(999_999_999L)))
        val synced = s.consistent(p)
        p.hp = 0
        p.dead = true
        val rDead = s.cmd(p, GameCmd.QuickSell(stack.uid))
        assertTrue(
          each > 0, one, soldSword,
          refused(rWorn), refused(rFake), refused(rDead),
          p.gold == g2, p.worn.get(EquipSlot.Weapon).contains(worn),
          synced
        )
      },
      suite("护身符、药粉按次叠成一格（#1213）")(
        test("新拿到的一份就是它的次数；同名的并进那一格，次数相加；不同名的不混") {
          val s  = sim()
          val p  = join(s.w, "甲", Cell(30, 30))
          val a  = s.w.newItem(ItemName("护身符")).get
          val b  = s.w.newItem(ItemName("护身符")).get
          val g  = s.w.newItem(ItemName("灰色药粉(少量)")).get
          List(a, b, g).foreach(Inventory.add(catalog, p, _))
          val charms  = p.bag.toList.flatten.filter(_.name == ItemName("护身符"))
          val powders = p.bag.toList.flatten.filter(_.name == ItemName("灰色药粉(少量)"))
          assertTrue(a.count == 300, g.count == 100, charms.map(_.count) == List(600), powders.map(_.count) == List(100))
        },
        test("旧存档里一份一格的符和毒：进游戏并成一格，次数是每份剩余次数之和，不丢；左手镯戴着的也换成次数") {
          val s = sim()
          val d = CharacterData.newbie(catalog, "乙", Job.Taoist, Sex.Male, UidSource.counter(7000))
          def old(uid: Long, name: String, dura: Int) = Some(ItemInstance(ItemUid(uid), ItemName(name), dura, 30_000))
          val bag = d.bag.updated(0, old(1L, "护身符", 30_000)).updated(3, old(2L, "护身符", 1_200)).updated(5, old(3L, "护身符", 0))
            .updated(7, old(4L, "黄色药粉(少量)", 900))
          val worn = d.worn + (EquipSlot.BraceletL -> ItemInstance(ItemUid(5L), ItemName("灰色药粉(少量)"), 5_000, 10_000))
          val id = s.w.join(d.copy(bag = bag, worn = worn, place = Place(s.w.mapId, Cell(30, 30))))
          val p  = s.w.player(id).get
          assertTrue(
            p.bag(0).map(_.count).contains(312),
            p.bag(3).isEmpty, p.bag(5).isEmpty,
            p.bag(7).map(_.count).contains(9),
            p.worn.get(EquipSlot.BraceletL).map(_.count).contains(50)
          )
        },
        test("出售按次折算（一份 300 次卖 250，卖 150 次得 125）；左手镯上的一叠脱下来并回包裹那一格") {
          val s = sim()
          val p = join(s.w, "甲", Cell(30, 30))
          val c = s.w.newItem(ItemName("护身符")).get
          Inventory.add(catalog, p, c)
          val each = mir.rules.Pricing.sell(catalog.item(c.name).get)
          val g0   = p.gold
          s.cmd(p, GameCmd.QuickSell(c.uid, Some(150)))
          val half = p.gold == Gold(g0.value + each / 2) && p.bag.flatten.find(_.name == c.name).map(_.count).contains(150)
          val worn = s.w.newItem(ItemName("护身符")).get
          p.worn(EquipSlot.BraceletL) = worn
          s.cmd(p, GameCmd.Unequip(EquipSlot.BraceletL))
          val merged = p.bag.toList.flatten.filter(_.name == c.name).map(_.count) == List(450) && !p.worn.contains(EquipSlot.BraceletL)
          val g1 = p.gold
          s.cmd(p, GameCmd.QuickSell(c.uid))
          assertTrue(each == 250, half, merged, p.gold == Gold(g1.value + 375), !p.bag.flatten.exists(_.name == c.name), s.consistent(p))
        },
        test("怪一次掉几份就是一叠几份的次数，捡起来并进身上那一格") {
          val s = sim()
          val p = join(s.w, "甲", Cell(30, 30))
          Inventory.add(catalog, p, s.w.newItem(ItemName("护身符")).get)
          val d = catalog.item(ItemName("护身符")).get
          s.w.dropAt(Cell(30, 30), Loot.Item(mir.rules.Charges.settle(d, ItemInstance.fresh(s.w.newUid(), d).copy(count = 2))))
          PlayerOps.pickUp(s.w, p)
          assertTrue(p.bag.toList.flatten.filter(_.name == d.name).map(_.count) == List(900))
        }
      ),
      test("祝福油：给手上的武器加幸运并计入人物幸运；手上没武器不消耗（#1320）") {
        val s   = sim()
        val p   = join(s.w, "甲", Cell(30, 30))
        val oil = s.w.newItem(ItemName("祝福油")).get
        p.bag(0) = Some(oil)
        val before = p.stats.luck
        s.cmd(p, GameCmd.UseItem(oil.uid))
        val b      = mir.rules.BlessOil.blessing(p.worn(EquipSlot.Weapon))
        val used   = !p.bag.flatten.exists(_.uid == oil.uid)
        val after  = p.stats.luck
        val oil2   = s.w.newItem(ItemName("祝福油")).get
        p.bag(0) = Some(oil2)
        p.worn.remove(EquipSlot.Weapon)
        s.w.vitals.recalc(p)
        val refused = s.cmd(p, GameCmd.UseItem(oil2.uid)).exists { case ServerMsg.Refused(_, _) => true; case _ => false }
        assertTrue(
          used,
          b.luck + b.curse == 1, // 0 点的武器：必加 1 点幸运，或 1/100 机会被诅咒 1 点
          refused,
          p.bag.flatten.exists(_.uid == oil2.uid),
          after == before + b.luck - b.curse
        )
      },
      test("物品按 StdMode 分到自动捡物的各类：肉和矿石一类、捆装药算药品") {
        def kind(n: String) = mir.data.ItemKind.pickupKind(catalog.item(ItemName(n)).get)
        assertTrue(
          kind("肉") == PickupKind.Material, kind("铁矿") == PickupKind.Material, kind("蝎子尾巴") == PickupKind.Material,
          kind("金创药(小)包") == PickupKind.Potion, kind("太阳水") == PickupKind.Potion,
          kind("铁剑") == PickupKind.Equip, kind("护身符") == PickupKind.Amulet, kind("回城卷") == PickupKind.Scroll,
          kind("治愈术") == PickupKind.Book, kind("祖玛头像") == PickupKind.Other
        )
      },
      test("仓库：存进去取出来是同一件") {
        val m      = catalog.merchants.find(_.service == MerchantService.Storage).get
        val map    = catalog.map(m.map).get
        val s      = sim(map)
        val npc    = s.w.actorsNow.collectFirst { case n: Npc if n.ref == m.ref => n }.get
        val p      = join(s.w, "甲", npc.cell.step(Dir.Down, 2))
        val it     = p.belt.flatten.head
        s.cmd(p, GameCmd.Deposit(StorageAccess.AtNpc(npc.id), it.uid))
        val stored = p.storage.toList
        val again  = s.cmd(p, GameCmd.Deposit(StorageAccess.AtNpc(npc.id), it.uid))
        s.cmd(p, GameCmd.Withdraw(StorageAccess.AtNpc(npc.id), it.uid))
        assertTrue(
          stored == List(it),
          again.exists { case ServerMsg.Refused(_, _) => true; case _ => false },
          p.storage.isEmpty,
          (p.belt.iterator ++ p.bag.iterator).flatten.contains(it),
          s.consistent(p)
        )
      },
      test("叠放（#1159）：捡、拆包并进同名一叠，喝一个减一，仓库存取几个，装备不叠") {
        val m      = catalog.merchants.find(_.service == MerchantService.Storage).get
        val s      = sim(catalog.map(m.map).get)
        val npc    = s.w.actorsNow.collectFirst { case n: Npc if n.ref == m.ref => n }.get
        val p      = join(s.w, "甲", npc.cell.step(Dir.Down, 2))
        s.flush()
        val red    = ItemName("金创药(小量)")
        def reds   = (p.belt.iterator ++ p.bag.iterator).flatten.filter(_.name == red).toList
        val start  = reds.map(_.count)
        s.w.newItem(red).foreach(it => PlayerOps.addToBag(s.w, p, it.copy(count = 5)))
        val merged = reds.map(_.count)
        val bundle = catalog.items.find(d => d.kind == ItemKind.Bundle(red, 6)).get
        s.w.newItem(bundle.name).foreach(it => PlayerOps.addToBag(s.w, p, it.copy(count = 2)))
        val bUid   = (p.belt.iterator ++ p.bag.iterator).flatten.find(_.name == bundle.name).get.uid
        s.cmd(p, GameCmd.UseItem(bUid))
        val opened = reds.map(_.count)
        val leftB  = (p.belt.iterator ++ p.bag.iterator).flatten.find(_.uid == bUid).map(_.count)
        p.hp = 1
        s.cmd(p, GameCmd.UseItem(reds.head.uid))
        val drank  = reds.map(_.count)
        s.cmd(p, GameCmd.Deposit(StorageAccess.AtNpc(npc.id), reds.head.uid, Some(3)))
        s.cmd(p, GameCmd.Deposit(StorageAccess.AtNpc(npc.id), reds.head.uid, Some(2)))
        val stored = p.storage.toList.map(x => x.name -> x.count)
        s.cmd(p, GameCmd.Withdraw(StorageAccess.AtNpc(npc.id), p.storage.toList.head.uid, Some(4)))
        val back   = (reds.map(_.count), p.storage.toList.map(_.count))
        val sword  = ItemName("木剑")
        (1 to 2).foreach(_ => s.w.newItem(sword).foreach(PlayerOps.addToBag(s.w, p, _)))
        val swords = p.bag.toList.flatten.filter(_.name == sword).map(_.count).toList
        assertTrue(
          start == List(4), merged == List(9), opened == List(15), leftB.contains(1), drank == List(14),
          stored == List(red -> 5), back == (List(13), List(1)), swords == List(1, 1),
          { s.flush(); s.consistent(p) }
        )
      },
      test("旧存档：没有数量的物品按 1，进图时同名药并成一叠") {
        import zio.json.*
        val s    = sim()
        val base = CharacterData.newbie(catalog, "甲", Job.Warrior, Sex.Male, UidSource.counter(1))
        val json = base.toJson.replaceAll(",\"count\":\\d+", "")
        val old  = json.fromJson[CharacterData].fold(e => throw new AssertionError(e), identity)
        val pot  = old.belt.flatten.head
        val split = old.copy(belt = old.belt.updated(1, Some(pot.copy(uid = ItemUid(77L)))).updated(2, Some(pot.copy(uid = ItemUid(78L)))))
        val id   = s.w.join(split.copy(place = Place(s.w.mapId, Cell(30, 30))))
        val p    = s.w.actor(id).collect { case p: Player => p }.get
        assertTrue(
          !json.contains("\"count\""),
          old.allItems.forall(_.count == 1),
          p.belt.flatten.filter(_.name == pot.name).map(_.count).toList == List(3)
        )
      },
      test("#1485 前的存档（设置里一条不分职业的捡装备档位）升级：原档位给本职业那行，别的职业赤月；新存档原样读回") {
        import zio.json.*
        val base = CharacterData.newbie(catalog, "甲", Job.Wizard, Sex.Male, UidSource.counter(1))
        val cur  = "\"pickupTiers\":" + base.settings.pickupTiers.toJson
        val json = base.toJson
        def old(floor: String) =
          json.replace(cur, s"\"pickupTier\":\"$floor\"").fromJson[CharacterData].map(_.settings.pickupTiers)
        val mine = base.copy(settings = base.settings.copy(pickupTiers = PickupTiers(PickupFloor.Off, PickupFloor.All, PickupFloor.Thunder)))
        assertTrue(
          json.contains(cur),
          old("Zuma") == Right(PickupTiers(PickupFloor.Redmoon, PickupFloor.Zuma, PickupFloor.Redmoon)),
          old("All") == Right(PickupTiers(wizard = PickupFloor.All)),
          old("Bogus").isLeft,
          mine.toJson.fromJson[CharacterData] == Right(mine)
        )
      },
      test("不限重量：1 级人物包里塞 20 件重盔甲还能再拿，只有格子满了才拿不了") {
        val s     = sim()
        val p     = join(s.w, "甲", Cell(30, 30), tough = false)
        val armor = catalog.item(ItemName("重盔甲(男)")).get
        (1 to 20).foreach(_ => s.w.newItem(armor.name).foreach(PlayerOps.addToBag(s.w, p, _)))
        val heavy = (p.bag.iterator ++ p.belt.iterator).flatten.count(_.name == armor.name)
        val more  = PlayerOps.fits(p, armor)
        while Inventory.hasRoom(p, armor) do s.w.newItem(armor.name).foreach(PlayerOps.addToBag(s.w, p, _))
        assertTrue(heavy == 20, armor.weight * 20 > 100, more.isRight, PlayerOps.fits(p, armor) == Left("包裹满了"))
      },
      test("穿脱装备、挪位置、喝药都由服务端改，副本跟着变") {
        val s   = sim()
        val p   = join(s.w, "甲", Cell(30, 30), tough = false)
        s.flush()
        val pot = p.belt.flatten.head
        p.hp = 1
        s.cmd(p, GameCmd.UseItem(pot.uid))
        s.run(3000)
        val healed = p.hp > 1
        val weapon = p.worn(EquipSlot.Weapon).name
        s.cmd(p, GameCmd.Unequip(EquipSlot.Weapon))
        val noWeapon = !p.worn.contains(EquipSlot.Weapon) && s.views(p.id).worn.get(EquipSlot.Weapon).isEmpty
        val sword = p.bag.flatten.find(_.name == weapon).get
        s.cmd(p, GameCmd.MoveItem(sword.uid, ItemPlace.Bag(10)))
        val moved = p.bag(10).contains(sword)
        s.cmd(p, GameCmd.MoveItem(sword.uid, ItemPlace.Worn(EquipSlot.Weapon)))
        val beltRefused = s.cmd(p, GameCmd.MoveItem(p.worn(EquipSlot.Dress).uid, ItemPlace.Belt(0)))
        assertTrue(
          healed, noWeapon, moved, p.worn.get(EquipSlot.Weapon).contains(sword),
          beltRefused.exists { case ServerMsg.Refused(_, _) => true; case _ => false },
          s.consistent(p)
        )
      }
    ),
    suite("大图")(
      test("比奇省按刷怪表刷满（上千只怪）、两人在城里待 30 秒：跑得动，只看得到身边的，视野副本一致") {
        val bichi = catalog.map(MapId("0")).get
        val s     = sim(bichi, seed = 2)
        val a     = join(s.w, "甲", CharacterData.start.cell)
        val b     = join(s.w, "乙", CharacterData.start.cell.step(Dir.Right, 3))
        val t0    = java.lang.System.nanoTime()
        s.run(30_000)
        val ms    = (java.lang.System.nanoTime() - t0) / 1_000_000
        val mons  = s.w.monsters.size
        println(s"比奇省 ${mons} 只怪，模拟 30 秒用了 $ms 毫秒")
        assertTrue(mons > 1000, s.consistent(a), s.consistent(b), s.views(a.id).actors.size < mons)
      }
    ),
    suite("自然回血（#1214）")(
      test("怪物每 6 秒回 上限/75+1；中绿毒期间不回，只掉血") {
        val s = sim()
        join(s.w, "甲", Cell(5, 5))
        val m = put(s.w, "僵尸1", Cell(55, 55))
        m.statuses.put(Status.Seized, Millis(Long.MaxValue / 2))
        val half = m.maxHp / 2
        m.hp = half
        s.run(5500)
        val before6s = m.hp
        s.run(1000)
        val after6s = m.hp
        s.w.conditions.poison(m, PoisonKind.Green, 20_000, 1, m.id)
        val poisoned = m.hp
        s.run(19_000)
        assertTrue(before6s == half, after6s == half + m.maxHp / 75 + 1, m.hp < poisoned)
      },
      test("野怪挨打后 5 秒内那一跳只回 20%，5 秒没挨打恢复正常；宝宝不受影响（#1376）") {
        val s = sim()
        val p = join(s.w, "甲", Cell(5, 5))
        val m = put(s.w, "沃玛教主", Cell(55, 55))
        m.statuses.put(Status.Seized, Millis(Long.MaxValue / 2))
        val full = m.maxHp / 75 + 1
        m.hp = m.maxHp / 2
        m.lastRegen = s.w.now
        s.run(2000)
        s.w.vitals.damage(m, 10, None, interrupt = false)
        val hit = m.hp
        s.run(4500) // 第 6 秒那一跳：离挨打 4 秒
        val slowed = m.hp - hit
        val mid    = m.hp
        s.run(6000) // 第 12 秒那一跳：离挨打 10 秒
        val normal = m.hp - mid
        m.adopt(p) // 当成宝宝：战斗中挨打照常回
        s.w.vitals.damage(m, 10, None, interrupt = false)
        s.run(4500)
        s.w.vitals.damage(m, 10, None, interrupt = false)
        val petHit = m.hp
        s.run(1500) // 第 18 秒那一跳：离挨打 1 秒
        val pet = m.hp - petHit
        assertTrue(full >= 5, slowed == full * 20 / 100, normal == full, pet == full)
      },
      test("宝宝 5 秒没挨打也没出手就每 2 秒回 10%，出手或挨打算战斗中照原版节奏（#1399）") {
        val s = sim()
        val p = join(s.w, "甲", Cell(5, 5))
        val m = put(s.w, "沃玛教主", Cell(55, 55))
        m.statuses.put(Status.Seized, Millis(Long.MaxValue / 2))
        m.adopt(p)
        val tenth = m.maxHp * 10 / 100
        val slow  = m.maxHp / 75 + 1
        m.hp = 1
        m.lastRegen = s.w.now
        m.lastAttack = s.w.now // 刚出手：战斗中
        s.run(4500)
        val fighting = m.hp - 1 // 4.5 秒内没到 6 秒一跳
        s.run(1000) // 第 5 秒起脱离战斗，马上回一跳
        val calm1 = m.hp - 1 - fighting
        val before = m.hp
        s.run(2000)
        val calm2 = m.hp - before
        s.run(20_000)
        val full = m.hp
        m.hp = 100
        s.w.vitals.damage(m, 10, None, interrupt = false)
        val hitAt = m.hp
        s.run(4500) // 挨打后 4.5 秒内：距上次回血不到 6 秒，不回
        val struck = m.hp - hitAt
        assertTrue(fighting == 0, calm1 == tenth, calm2 == tenth, full == m.maxHp, struck <= slow)
      },
      test("玩家中绿毒不自然回血回蓝，毒消失后照常回") {
        val s = sim()
        val p = join(s.w, "甲", Cell(5, 5))
        val m = put(s.w, "僵尸1", Cell(55, 55))
        m.statuses.put(Status.Seized, Millis(Long.MaxValue / 2))
        p.belt.indices.foreach(p.belt(_) = None) // 不让它自动喝药
        p.bag.indices.foreach(p.bag(_) = None)
        p.hp = 50_000
        p.mp = 0
        s.w.conditions.poison(p, PoisonKind.Green, 10_000, 1, m.id)
        s.run(9500)
        val (hp1, mp1) = (p.hp, p.mp)
        s.run(3000)
        assertTrue(hp1 < 50_000, mp1 == 0, p.hp > hp1, p.mp > 0)
      }
    ),
    suite("boss 日志（#1277）")(
      test("刷怪点刷出 boss 报一条刷出；被打死报死亡（归属、最后一下、下次刷新时刻）；bossSpots 看得到活着和死了几点刷") {
        val map    = catalog.map(MapId("D2079")).get
        val w      = world(map)
        val p      = join(w, "甲", Cell(10, 10))
        w.tick(Millis(50))
        val born   = w.flush().chronicle
        val boss   = w.monsters.find(_.defn.name == MonsterName("牛魔王")).get
        val spot   = w.bossSpots.find(_.monster == MonsterName("牛魔王")).get
        val minutes = mir.tuning.Tables.builtin.spawns.on(map.id).find(_.monster == MonsterName("牛魔王")).get.minutes
        w.vitals.damage(boss, boss.hp, Some(p.id))
        val died   = w.flush().chronicle
        val after  = w.bossSpots.find(_.monster == MonsterName("牛魔王")).get
        assertTrue(
          born.contains(Chronicle.BossSpawned(MonsterName("牛魔王"), boss.cell)),
          !born.exists { case Chronicle.BossSpawned(m, _) => !Rates.bosses(m); case _ => true }, // 小怪不报
          spot.alive == Vector(BossAlive(boss.cell, boss.maxHp, boss.maxHp)),
          spot.nextRefill.contains(Millis(50 + minutes * 60_000L)),
          died == Vector(Chronicle.BossSlain(MonsterName("牛魔王"), boss.cell, Some("甲"), Some("甲"), Some(Millis(50 + minutes * 60_000L)))),
          after.alive.isEmpty,
          after.nextRefill == spot.nextRefill
        )
      },
      test("虎卫、鹰卫不是 boss 但也盯（#1404）：报刷出、死亡，bossSpots 看得到；爆率、刷新仍按普通怪") {
        val tiger = MonsterName("虎卫")
        val w     = world(catalog.map(MapId("1002")).get)
        val p     = join(w, "甲", Cell(13, 17))
        w.tick(Millis(50))
        val born  = w.flush().chronicle
        val m     = w.monsters.find(_.defn.name == tiger).get
        val spot  = w.bossSpots.find(_.monster == tiger).get
        w.vitals.damage(m, m.hp, Some(p.id))
        val died  = w.flush().chronicle
        val eagle = world(catalog.map(MapId("12")).get)
        assertTrue(
          born.contains(Chronicle.BossSpawned(tiger, m.cell)),
          spot.at == Cell(13, 14), spot.alive.size == 6, // 虎卫 6 只（用户 12-14 #1978）
          died == Vector(Chronicle.BossSlain(tiger, m.cell, Some("甲"), Some("甲"), Some(Millis(50 + 15 * 60_000L)))), // 虎卫 15 分钟刷（用户 11-30 #1451）
          eagle.bossSpots.exists(s => s.monster == MonsterName("鹰卫") && s.at == Cell(175, 246)),
          Rates.rankOf(tiger) == MonsterRank.Common, Rates.rankOf(MonsterName("鹰卫")) == MonsterRank.Common
        )
      },
      test("幻境十层刷牛魔小怪、魔龙怪和赤月恶魔、牛魔王、暗之牛魔王、暗之双头金刚、魔龙教主、暗之魔龙教主、暗之赤月恶魔，打得死（#1317、#1329、#1330、#1331）") {
        val map   = catalog.map(MapId("H010")).get
        val w     = world(map)
        val p     = join(w, "甲", Cell(155, 157))
        w.tick(Millis(50))
        val names = w.monsters.map(_.defn.name.value).toSet
        val count = w.monsters.groupMapReduce(_.defn.name.value)(_ => 1)(_ + _)
        val boss  = w.monsters.find(_.defn.name == MonsterName("暗之牛魔王")).get
        val dark  = w.monsters.find(_.defn.name == MonsterName("暗之魔龙教主")).get
        val moon  = w.monsters.find(_.defn.name == MonsterName("暗之赤月恶魔")).get
        w.vitals.damage(boss, boss.hp, Some(p.id))
        assertTrue(
          Set("牛魔战士", "牛魔法师", "赤月恶魔", "牛魔王", "暗之牛魔王", "暗之双头金刚", "魔龙教主", "暗之魔龙教主", "暗之赤月恶魔").subsetOf(names),
          dark.maxHp == 32000,
          moon.maxHp == 20000,
          // 十层 boss 每种 2 只、爆率减半（12-01 #1530）
          List("赤月恶魔", "牛魔王", "暗之牛魔王", "暗之双头金刚", "魔龙教主", "暗之魔龙教主", "暗之赤月恶魔").forall(count.get(_).contains(2)),
          List("魔龙巨蛾", "魔龙力士", "魔龙战将").forall(count.get(_).contains(3)),
          // 小怪只数翻倍到 60（12-02 #1554），开图第一轮一个刷怪点最多补 40 只
          List("魔龙刀兵", "魔龙破甲兵", "魔龙射手").forall(count.get(_).contains(40)),
          !names.exists(_.startsWith("宝箱")),
          boss.dead
        )
      },
      test("普通怪死了不报") {
        val s = sim()
        val p = join(s.w, "甲", Cell(30, 30))
        val m = put(s.w, "鸡", Cell(31, 30))
        s.w.vitals.damage(m, m.hp, Some(p.id))
        assertTrue(m.dead, s.w.flush().chronicle.isEmpty)
      }
    ),
    suite("地图文件")(
      test("Terrain.parseBin 读格子标记，坏文件报错") {
        val bytes = "M176".getBytes("US-ASCII") ++ Array[Byte](2, 0, 1, 0) ++ Array[Byte](0, 3)
        val t     = Terrain.parseBin(bytes)
        assertTrue(
          t.exists(t => t.width == 2 && t.walkable(Cell(0, 0)) && !t.walkable(Cell(1, 0)) && !t.flyable(Cell(1, 0)) && !t.walkable(Cell(2, 0))),
          Terrain.parseBin("XXXX".getBytes("US-ASCII")).isLeft,
          Terrain.parseBin(bytes.dropRight(1)).isLeft
        )
      }
    )
  )
