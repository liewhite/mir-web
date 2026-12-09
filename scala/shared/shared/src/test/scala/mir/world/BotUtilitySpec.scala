package mir.world

import mir.core.*
import mir.data.*
import mir.model.*
import mir.rules.{BotSquads, Pk, Rng}
import mir.terrain.Terrain
import mir.testkit.TestFiles
import mir.tuning.Tuning
import zio.test.*

/**
 * 人机出招重做（#1851，用户 12-09 定）的场面：对象价值 + 威胁 + 粘性挑目标，攻击招打分；用户 16:08 点名要的三个防被遛的场面
 * （第三个「道士躲在宝宝后面不追出警戒范围」在 BotSpec「宝宝打人机、主人躲在追打范围外」）；人机法师照等级学流星火雨（原 #1849）。
 */
object BotUtilitySpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog = Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)
  private val field = MapDef(MapId("T"), "T", "测试", Set.empty, 100, 100)

  private def world(seed: Long = 7): World =
    val w = World(catalog, field, Terrain.open(100, 100), Rng.seeded(seed), UidSource.counter(1_000_000), Millis(0))
    w.monsters.filter(_.master.isEmpty).foreach(w.remove)
    w

  private def join(w: World, name: String, at: Cell, job: Job = Job.Warrior, level: Int = 40): Player =
    val d = CharacterData.newbie(catalog, name, job, Sex.Male, UidSource.counter(name.hashCode.abs.toLong * 1000))
    val p = w.player(w.join(d.copy(place = Place(w.mapId, at), level = level))).get
    p.stats = p.stats.copy(maxHp = 100_000)
    p.hp = 100_000
    p.arrivedAt = Millis(-Pk.ArrivalGraceMs)
    p.attackMode = AttackMode.All
    p.settings = p.settings.copy(autoHunt = false)
    p

  private def bots(w: World): Vector[Bot] = w.characters.collect { case b: Bot => b }

  /** 守着 at 的一个 job 人机（试炼赤月档，45 级，警戒 range 格），同组没别人 */
  private def guard(w: World, job: Job, at: Cell, range: Int = 10): Bot =
    w.bots.muster("试炼赤月", at, Watch(range, help = 0), Some(45), Some(List(job)))
    val b = bots(w).find(_.job == job).get
    b.stats = b.stats.copy(maxHp = 2_000)
    b.hp = 2_000
    b

  private def focus(w: World, b: Bot): Option[ActorId] = w.bots.minds.get(b.id).flatMap(_.focus)

  private def run(w: World, ms: Long)(each: => Unit = ()): Unit = (0L until ms by 50L).foreach { _ =>
    each
    w.tick(w.now + 50)
    w.flush(): Unit
  }

  def spec = suite("人机出招重做（#1851）")(
    test("雇佣兵打人机、道士在远处（警戒圈里）：人机还手打雇佣兵（或它的主人：雇佣兵打掉的血算主人的威胁），不一直追道士（用户 12-09 16:08）") {
      val results = for job <- List(Job.Warrior, Job.Wizard) yield
        val w      = world()
        val b      = guard(w, job, Cell(50, 50), range = 6)
        val taoist = join(w, "道长", Cell(55, 50), Job.Taoist)
        // 雇佣兵的主人站在警戒圈外（雇佣兵离主人 escortLeash 格内，不然被拴回主人身边）
        val boss   = join(w, "东家", Cell(50, 57))
        val merc   = w.bots.enlist("雇佣赤月", Job.Warrior, boss, Some(45)).get
        merc.arrivedAt = Millis(-Pk.ArrivalGraceMs)
        merc.stats = merc.stats.copy(maxHp = 1_000_000)
        merc.hp = 1_000_000
        w.grid.teleportActor(merc, Cell(50, 51))
        run(w, 1_000)()
        val before = focus(w, b)
        // 主人盯着人机打（雇佣兵护主就去打它）；人机别被打死
        run(w, 6_000) {
          boss.engaged = Some(Engaged(b.id, w.now))
          b.hp = math.max(b.hp, b.maxHp / 2)
        }
        (job, before, focus(w, b), taoist.id, Set(merc.id, boss.id))
      assertTrue(results.forall((_, before, after, t, m) => before.contains(t) && after.exists(m))) ?? results.mkString("\n")
    },
    test("两个人轮流上去拉仇恨（各砍一刀就走开），人机不来回换目标（用户 12-09 16:08）") {
      val w = world()
      val b = guard(w, Job.Warrior, Cell(50, 50))
      val a = join(w, "甲", Cell(53, 50))
      val c = join(w, "乙", Cell(47, 50))
      run(w, 1_000)()
      var switches = 0
      var last = focus(w, b)
      var turn = 0
      (1 to 12).foreach { _ =>
        val hitter = if turn % 2 == 0 then a else c
        turn += 1
        w.vitals.strike(Some(hitter), b, Blow(Defence.Pierce, 30)): Unit
        run(w, 700) {
          b.hp = b.maxHp
          if focus(w, b) != last then
            switches += 1
            last = focus(w, b)
        }
      }
      assertTrue(switches <= 1) ?? s"换了 $switches 次"
    },
    test("人机法师照等级学流星火雨（#1849，用户 12-09 16:10）：47 级起学会，45 级没有；标准列攻击招池里有它") {
      val defs = (id: SkillId) => Tuning.current.skillDefs.skill(id)
      val at45 = BotSquads.learned(Job.Wizard, 45, 3, defs).map(_._1)
      val at50 = BotSquads.learned(Job.Wizard, 50, 3, defs).toMap
      assertTrue(
        !at45.contains(Skill.MeteorRain), at50.contains(Skill.MeteorRain),
        mir.rules.BotTactics.standard(mir.tuning.BotParams.wizardSpells).exists(_.move == mir.tuning.BotMove.MeteorRain)
      )
    },
    test("50 级法师人机打挤在一起的一群人会放流星火雨") {
      val w = world(3)
      w.bots.muster("试炼赤月", Cell(50, 50), Watch(12, help = 0), Some(50), Some(List(Job.Wizard)))
      val b = bots(w).head
      val crowd = Vector(Cell(56, 50), Cell(56, 51), Cell(57, 50), Cell(57, 51)).zipWithIndex.map((c, i) => join(w, s"人$i", c))
      var cast = false
      run(w, 8_000) {
        crowd.foreach(p => p.busyUntil = w.now + 1_000)
        cast = cast || b.cooldown.contains(Skill.MeteorRain.id)
      }
      assertTrue(cast)
    }
  )
