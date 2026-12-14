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
      escortBotsAs("还手") { // 雇佣兵按「还手」才看得出人机还手（#1962 起雇佣兵列默认主动打）
        val results = for job <- List(Job.Warrior, Job.Wizard, Job.Taoist) yield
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
      }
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
        mir.rules.BotTactics.standard(mir.tuning.BotParams.wizardSpells).exists(_.move == mir.tuning.AttackSpell.MeteorRain)
      )
    },
    test("道士辅助和攻击同一把尺子（#1852）：同伴战士被打成残血就治愈他（和攻击轮流）；只掉一点血不加，加防、无极真气、打人照常") {
      def scene(left: Player => Int): (Boolean, Boolean, Boolean, Boolean) =
        val w     = world(5)
        w.bots.muster("试炼赤月", Cell(50, 50), Watch(12, help = 0), Some(45), Some(List(Job.Warrior, Job.Taoist)))
        val war   = bots(w).find(_.job == Job.Warrior).get
        val tao   = bots(w).find(_.job == Job.Taoist).get
        val enemy = join(w, "来犯", Cell(56, 50))
        // 来犯的照真属性算血（#1852 起按占血上限打分，血上限十万的假人打一下不到 1%）
        w.vitals.recalc(enemy)
        var healed = false
        run(w, 6_000) {
          // 战士一直被压在这个血量（被打着），他自己喝药也回不上来
          war.hp = math.min(war.hp, left(war))
          enemy.busyUntil = w.now + 1_000
          healed = healed || war.mendingLeft > 0
        }
        (healed, enemy.hp < enemy.maxHp, tao.statuses.has(StatusKind.ArmorUp) || war.statuses.has(StatusKind.ArmorUp), tao.statuses.has(StatusKind.ScUp) || tao.cooldown.contains(Skill.UltEnhancer.id))
      val low  = scene(_.maxHp / 4)
      val near = scene(a => a.maxHp - 5)
      // 一直压在残血：治愈一直比加防、火符分高（救急另加价值），和攻击轮流放；只少 5 血：不治，加防、无极真气、打人
      assertTrue(low._1, low._2, !near._1, near._2, near._3, near._4) ?? s"残血 $low 少 5 血 $near"
    },
    test("守点的自己人按叫帮手范围算（#1863）：邻组的战士在叫帮手范围内被打成残血，别组的道士也治愈他；叫帮手 0 时不管") {
      def scene(help: Int): (Boolean, Boolean) =
        val w     = world(5)
        w.bots.muster("试炼赤月", Cell(50, 50), Watch(12, help = help), Some(45), Some(List(Job.Warrior)))
        w.bots.muster("试炼赤月", Cell(50, 54), Watch(12, help = help), Some(45), Some(List(Job.Taoist)))
        val war   = bots(w).find(_.job == Job.Warrior).get
        val tao   = bots(w).find(_.job == Job.Taoist).get
        val enemy = join(w, "来犯", Cell(56, 50))
        w.vitals.recalc(enemy)
        val apart = w.bots.squadOf(war).exists(s => !w.bots.squadOf(tao).contains(s))
        var healed = false
        run(w, 6_000) {
          war.hp = math.min(war.hp, war.maxHp / 4)
          enemy.busyUntil = w.now + 1_000
          healed = healed || war.mendingLeft > 0
        }
        (apart, healed)
      val near = scene(10)
      val none = scene(0)
      assertTrue(near._1, near._2, !none._2) ?? s"叫帮手 10：$near，叫帮手 0：$none"
    },
    test("宝宝挨打的威胁按随从价值折算（#1863）：砍掉宝宝三成血的人，威胁是砍掉人机三成血的 worthPet%") {
      val w   = world()
      val b   = guard(w, Job.Taoist, Cell(50, 50))
      val pet = w.spawner.spawnMonster(catalog.monster(MonsterName("神兽")).get, None, Cell(51, 50), 0).get
      pet.adopt(b)
      b.followers += pet.id
      val x   = join(w, "砍宝宝", Cell(52, 52))
      val y   = join(w, "砍人机", Cell(48, 48))
      w.houses.note(pet, x, pet.maxHp * 3 / 10)
      w.houses.note(b, y, b.maxHp * 3 / 10)
      given t: mir.rules.BotTactics = mir.rules.BotTactics.standard
      val value  = Valuer(w, b, w.bots.squadOf(b).get.crew.aim, Vector(b, pet))
      val tx     = value(x) - value.worth(x)
      val ty     = value(y) - value.worth(y)
      val petPct = t(mir.tuning.BotParams.worthPet)
      assertTrue(ty > 0, tx < ty, math.abs(tx * 100 - ty * petPct) <= 100) ?? s"砍宝宝 $tx 砍人机 $ty worthPet $petPct"
    },
    test("雇佣兵单独一档价值（#1962，用户 12-14 定）：玩家 > 雇佣兵 > 宝宝；雇佣兵的宝宝算宝宝、没主人的人机按职业；同样远时人机先打玩家、再雇佣兵、再宝宝") {
      val w     = world()
      val b     = guard(w, Job.Wizard, Cell(50, 50))
      // 没主人的战士人机先刷（guard 按职业找，别和雇佣兵混了）
      val loner = guard(w, Job.Warrior, Cell(80, 80))
      val boss  = join(w, "东家", Cell(54, 50))
      val merc  = w.bots.enlist("雇佣赤月", Job.Warrior, boss, Some(45)).get
      w.grid.teleportActor(merc, Cell(46, 50))
      val pet   = w.spawner.spawnMonster(catalog.monster(MonsterName("神兽")).get, None, Cell(50, 54), 0).get
      w.retinue.bind(pet, boss)
      val mpet  = w.spawner.spawnMonster(catalog.monster(MonsterName("神兽")).get, None, Cell(50, 46), 0).get
      w.retinue.bind(mpet, merc)
      given t: mir.rules.BotTactics = mir.rules.BotTactics.standard
      import mir.tuning.BotParams as P
      val value = Valuer(w, b, w.bots.squadOf(b).get.crew.aim, Vector(b))
      val mind  = w.bots.minds(b.id)
      def pick(pool: Actor*) = { mind.forget(); w.bots.squadOf(b).get.crew.aim.pick(w, b, mind, pool.toVector, value).map(_.id) }
      val worths = (value.worth(boss), value.worth(merc), value.worth(pet), value.worth(mpet), value.worth(loner))
      assertTrue(
        worths == (t(P.worthWarrior), t(P.worthHireling), t(P.worthPet), t(P.worthPet), t(P.worthWarrior)),
        t(P.worthWarrior) > t(P.worthHireling), t(P.worthHireling) > t(P.worthPet),
        pick(pet, merc, boss).contains(boss.id),
        pick(pet, merc).contains(merc.id),
        pick(pet, mpet).isDefined
      ) ?? s"价值 东家/雇佣兵/宝宝/雇佣兵的宝宝/没主人的人机 = $worths"
    },
    test("打主人的按家认、宝宝的威胁只记在主人头上（#1962，用户 12-14 定）：人机的神兽贴身咬了东家，雇佣兵去打站在后面的人机道士本人，不追神兽") {
      val w    = world()
      val b    = guard(w, Job.Taoist, Cell(56, 50))
      val boss = join(w, "东家", Cell(50, 50))
      val merc = w.bots.enlist("雇佣赤月", Job.Warrior, boss, Some(45)).get
      w.grid.teleportActor(merc, Cell(50, 51))
      val pet  = w.spawner.spawnMonster(catalog.monster(MonsterName("神兽")).get, None, Cell(51, 51), 0).get
      w.retinue.bind(pet, b)
      w.houses.note(boss, pet, boss.maxHp / 5)
      given t: mir.rules.BotTactics = mir.rules.BotTactics.standard
      val aim   = w.bots.squadOf(merc).get.crew.aim
      val value = Valuer(w, merc, aim, Vector(merc, boss))
      val picked = aim.pickNow(w, merc, w.bots.minds(merc.id)).map(_.id)
      assertTrue(
        value(pet) == t(mir.tuning.BotParams.worthPet),            // 宝宝自己没有威胁，「打主人的」加分也不进挑目标
        value(b) > t(mir.tuning.BotParams.worthPetTaoist),         // 宝宝咬的记在主人头上
        value.worth(b) == value.worth(pet) - t(mir.tuning.BotParams.worthPet) + t(mir.tuning.BotParams.worthPetTaoist), // 出招打分两个都加 worthHitMaster
        aim.urgent(w, merc, b),               // 人机本人也算「打主人的」
        picked.contains(b.id)
      ) ?? s"挑了 $picked（人机 ${b.id} 价值 ${value(b)}，神兽 ${pet.id} 价值 ${value(pet)}）"
    },
    test("目标走不到不卡住（#1860）：战士盯上被墙围死的人，看门狗报发呆后放下他、去打走得到的那个") {
      // 围住的人站在 (56,50)，周围 5 格内全是墙（逐日也砍不进去）
      val stuckAt = Cell(56, 50)
      val flags   = new Array[Byte](100 * 100)
      for x <- 51 to 61; y <- 45 to 55 if Cell(x, y) != stuckAt do flags(y * 100 + x) = 1
      val w     = World(catalog, field, Terrain.fromFlags(100, 100, flags), Rng.seeded(7), UidSource.counter(1_000_000), Millis(0))
      w.monsters.filter(_.master.isEmpty).foreach(w.remove)
      val b     = guard(w, Job.Warrior, Cell(50, 50))
      val stuck = join(w, "围住的", stuckAt)
      w.grid.teleportActor(stuck, stuckAt) // 上线落点会挪到墙外，放回墙里
      val open  = join(w, "走得到", Cell(43, 50))
      run(w, 1_000)()
      val first = focus(w, b)
      run(w, 13_000)()
      assertTrue(first.contains(stuck.id), focus(w, b).contains(open.id), b.cell.chebyshev(open.cell) <= 1) ?? s"围住的 ${stuck.cell} 人机在 ${b.cell}"
    },
    test("道士放完辅助、目标在施法距离外时不挡着加血（#1860）：残血的同伴照样治") {
      val w     = world(5)
      w.bots.muster("试炼赤月", Cell(50, 50), Watch(15, help = 0), Some(45), Some(List(Job.Warrior, Job.Taoist)))
      val war   = bots(w).find(_.job == Job.Warrior).get
      val tao   = bots(w).find(_.job == Job.Taoist).get
      val enemy = join(w, "来犯", Cell(50, 64))
      w.vitals.recalc(enemy)
      run(w, 1_000)()
      // 刚放完辅助（该先攻击了），目标还在施法距离外
      w.bots.minds(tao.id).owesAttack = true
      var healed = false
      run(w, 1_500) {
        war.hp = math.min(war.hp, war.maxHp / 4)
        enemy.busyUntil = w.now + 1_000
        if enemy.cell != Cell(50, 64) then w.grid.teleportActor(enemy, Cell(50, 64))
        healed = healed || war.mendingLeft > 0
      }
      assertTrue(focus(w, tao).contains(enemy.id), healed)
    },
    test("道士放完辅助、攻击都 0 分时不卡住（#1862）：目标已中毒、火符打不穿魔防，残血的同伴照样治") {
      val w     = world(5)
      w.bots.muster("试炼赤月", Cell(50, 50), Watch(15, help = 0), Some(45), Some(List(Job.Warrior, Job.Taoist)))
      val war   = bots(w).find(_.job == Job.Warrior).get
      val tao   = bots(w).find(_.job == Job.Taoist).get
      val enemy = join(w, "来犯", Cell(54, 50))
      w.vitals.recalc(enemy)
      // 两种毒都中着（下毒 0 分），魔防高得火符打不进（火符 0 分）；45 级还没学噬血
      def numb(): Unit =
        enemy.stats = enemy.stats.copy(mac = Span(10_000, 10_000))
        PoisonKind.values.foreach(k => enemy.statuses.put(Status.Poisoned(k, 0, Millis(Long.MaxValue / 2), None), Millis(Long.MaxValue / 2)))
      numb()
      run(w, 1_000) { numb(); enemy.busyUntil = w.now + 1_000 }
      // 刚放完辅助（该先攻击了），目标就在施法距离内
      w.bots.minds(tao.id).owesAttack = true
      var healed = false
      val acts = scala.collection.mutable.ArrayBuffer.empty[String]
      run(w, 3_000) {
        numb()
        war.hp = math.min(war.hp, war.maxHp / 4)
        enemy.busyUntil = w.now + 1_000
        if enemy.cell != Cell(54, 50) then w.grid.teleportActor(enemy, Cell(54, 50))
        healed = healed || war.mendingLeft > 0
        val a = tao.action
        if a.kind == ActKind.Spell then acts += s"${a.startedAt.value}:${a.spellEffect}"
      }
      assertTrue(focus(w, tao).contains(enemy.id), tao.cell.chebyshev(enemy.cell) <= mir.rules.SpellRules.CastRange, healed) ?? s"${acts.distinct} owes=${w.bots.minds(tao.id).owesAttack} mac=${enemy.mac} st=${enemy.statuses} tao=${tao.cell} enemy=${enemy.cell} hp=${enemy.hp}/${enemy.maxHp}"
    },
    test("「挂机」列的出招池只能写攻击招（#1852：玩家的辅助走设置里的自动开关），写了辅助整份不要") {
      val good = mir.tuning.Builtin.files
      val file = good(mir.tuning.BotParams.File)
      val cols = file.split("\n").find(_.startsWith("键\t")).get.split("\t", -1)
      val at   = cols.indexOf(mir.tuning.BotParams.Autopilot)
      val bad  = file.split("\n", -1).map { l =>
        val c = l.split("\t", -1)
        if c.head == "taoistSpells" then c.updated(at, "治愈 下毒 火符").mkString("\t") else l
      }.mkString("\n")
      val errs = mir.tuning.Tables.load(good.updated(mir.tuning.BotParams.File, bad), catalog).left.getOrElse(Nil)
      assertTrue(errs.exists(e => e.contains("taoistSpells") && e.contains("治愈")), mir.tuning.Tables.load(good, catalog).isRight) ?? errs.mkString("；")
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
