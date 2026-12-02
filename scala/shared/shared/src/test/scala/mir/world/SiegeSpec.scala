package mir.world

import mir.core.*
import mir.data.*
import mir.model.*
import mir.protocol.Look
import mir.rules.{Pk, Rng, SiegeRules}
import mir.siege.Siege
import mir.terrain.Terrain
import mir.testkit.TestFiles
import zio.test.*

/** 攻沙巴克（#1441）：看旗分敌我、人机配比、裁判判胜负、人机守岗/冲皇宫/回防、诱惑宝宝寄存、战死不掉东西。 */
object SiegeSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  /** 测试用的裁判：谁站哪边直接写 */
  private final class Flags extends Muster:
    var of: Map[String, Banner] = Map.empty
    def bannerOf(name: String): Option[Banner] = of.get(name)

  private def world(flags: Flags, id: MapId = MapId("T"), w: Int = 120, h: Int = 120): World =
    World(catalog, MapDef(id, id.value, "测试", Set.empty, w, h), Terrain.open(w, h), Rng.seeded(5), UidSource.counter(2_000_000), Millis(0), muster = flags)

  private def run(w: World, ms: Long): Unit = (0L until ms by 50L).foreach { _ =>
    w.tick(w.now + 50)
    w.flush(): Unit
  }

  private def join(w: World, name: String, at: Cell, job: Job = Job.Warrior, hp: Int = 100_000): Player =
    val d = CharacterData.newbie(catalog, name, job, Sex.Male, UidSource.counter(name.hashCode.abs.toLong * 1000))
    val p = w.player(w.join(d.copy(place = Place(w.mapId, at)))).get
    p.stats = p.stats.copy(maxHp = hp)
    p.hp = hp
    p.arrivedAt = Millis(-Pk.ArrivalGraceMs)
    p.settings = p.settings.copy(autoHunt = false, autoFightBack = false)
    p

  private def bots(w: World): Vector[Player] = w.characters.collect { case b: Bot => b }

  /** 攻沙巴克人机的警戒（#1593）：警戒 guard 格，叫帮手照 siege.tsv */
  private def watch(guard: Int) = Watch(guard, SiegeRules.HelpRange)

  /** 人机正在打谁 */
  private def focus(w: World, b: Player): Option[ActorId] = w.bots.minds.get(b.id).flatMap(_.focus)

  private def human(name: String, banner: Option[Banner]) =
    Look.Human(name, Job.Warrior, Sex.Male, 1, None, None, banner = banner)
  private def bot(banner: Option[Banner]) =
    Look.Human("赤月战士·1", Job.Warrior, Sex.Male, 1, None, None, pilot = Pilot.Bot, banner = banner)

  def spec = suite("攻沙巴克（#1441）")(
    test("看旗分敌我：两边带旗的互打，同边不打；带旗的人机和不参战的人、野怪互不相干；参战的人照样打野怪") {
      val g      = (_: MonsterName) => false
      val att    = human("甲", Some(Banner.Attack))
      val passer = human("路人", None)
      val dBot   = bot(Some(Banner.Defend))
      val aBot   = bot(Some(Banner.Attack))
      val wild   = Look.Monster(MonsterName("鸡"), Cover.Open, None)
      assertTrue(
        Look.hostile(att, dBot, g), Look.hostile(dBot, att, g), !Look.hostile(att, aBot, g),
        !Look.hostile(passer, dBot, g), !Look.hostile(dBot, passer, g), !Look.attackable(passer, dBot, g),
        !Look.hostile(wild, dBot, g), !Look.hostile(dBot, wild, g),
        Look.hostile(att, wild, g), Look.hostile(wild, att, g),
        // 大厅那种不带旗的人机照旧算野怪
        Look.hostile(bot(None), passer, g)
      )
    },
    test("人机配比：底子 4:3:2:1:1；队伍弱往低挪、强往高挪一格；三职业平均") {
      val base   = SiegeRules.mix(11, GearTier.Redmoon).toMap
      val weak   = SiegeRules.mix(11, GearTier.Woma).toMap
      val strong = SiegeRules.mix(11, GearTier.Ultimate).toMap
      val rs     = SiegeRules.recruits(6, GearTier.Redmoon)
      assertTrue(
        base == Map(GearTier.Woma -> 4, GearTier.Zuma -> 3, GearTier.Redmoon -> 2, GearTier.Thunder -> 1, GearTier.Ultimate -> 1),
        weak == Map(GearTier.Woma -> 5, GearTier.Zuma -> 3, GearTier.Redmoon -> 2, GearTier.Thunder -> 1, GearTier.Ultimate -> 0),
        strong(GearTier.Woma) == 0, strong.values.sum == 11, strong(GearTier.Ultimate) > base(GearTier.Ultimate),
        rs.size == 12, rs.groupBy(_.job).view.mapValues(_.size).toMap == Map(Job.Warrior -> 4, Job.Wizard -> 4, Job.Taoist -> 4),
        rs.map(_.squad).distinct.size == 4
      )
    },
    test("队伍实力：每人身上入档装备的中位数，全队平均四舍五入；没入档装备的算沃玛") {
      val red  = List("屠龙", "圣战头盔", "圣战项链", "圣战手镯").map(ItemName(_))
      val none = List(ItemName("木剑"))
      assertTrue(
        SiegeRules.teamStrength(List(red, none)) == GearTier.Zuma,
        SiegeRules.teamStrength(List(red, red)) == GearTier.Redmoon,
        SiegeRules.teamStrength(List(none)) == GearTier.Woma
      )
    },
    test("裁判：攻方在皇宫站住 1 分钟就赢，守方回来重新计时；出局的人没旗；任一方死光对面赢；满半小时守方赢") {
      val s  = Siege()
      val t0 = Millis(1_000)
      s.open(Banner.Attack, Vector("甲", "乙"), Vector.empty, GearTier.Woma, t0)
      val again = s.open(Banner.Defend, Vector("丙"), Vector.empty, GearTier.Woma, t0)
      val here  = (n: String) => Some((SiegeRules.CityMap, true))
      def census(palace: Map[Banner, Int], city: Map[Banner, Int]) = (m: MapId) => if m == SiegeRules.PalaceMap then palace else city
      val both = census(Map(Banner.Attack -> 1), Map(Banner.Attack -> 1, Banner.Defend -> 3))
      val s1 = s.judge(t0 + 10_000, here, both).get
      val s2 = s.judge(t0 + 40_000, here, both).get
      // 守军回到皇宫：重新计时
      val s3 = s.judge(t0 + 50_000, here, census(Map(Banner.Attack -> 1, Banner.Defend -> 1), Map(Banner.Defend -> 2))).get
      val s4 = s.judge(t0 + 60_000, here, both).get
      val s5 = s.judge(t0 + 120_000, here, both).get
      // 乙死了：出局、没旗
      val gone = s.open(Banner.Attack, Vector("x"), Vector.empty, GearTier.Woma, t0)
      s.close()
      s.open(Banner.Attack, Vector("甲", "乙"), Vector.empty, GearTier.Woma, t0)
      val dead = s.judge(t0 + 5_000, n => Some((SiegeRules.CityMap, n != "乙")), census(Map.empty, Map(Banner.Attack -> 1, Banner.Defend -> 1))).get
      val flags = (s.bannerOf("甲"), s.bannerOf("乙"))
      val wiped = s.judge(t0 + 6_000, here, census(Map.empty, Map(Banner.Defend -> 1))).get
      s.close()
      s.open(Banner.Defend, Vector("甲"), Vector.empty, GearTier.Woma, t0)
      // 开打后换表把时长改成 60 分钟：这一场照开打时定的 30 分钟结束，报的也是 30 分钟（#1586）
      val longer = mir.tuning.Tables.decode(mir.tuning.Builtin.files.updated(mir.tuning.SiegeParams.File,
        mir.tuning.Builtin.files(mir.tuning.SiegeParams.File).split("\n", -1).map { l =>
          val c = l.split("\t", -1)
          if c.head == "durationMs" then c.updated(1, "3600000").mkString("\t") else l
        }.mkString("\n"))).fold(e => throw AssertionError(e.mkString("；")), identity)
      val held = mir.tuning.Tuning.withTables(longer)(s.judge(t0 + 1_800_000, here, census(Map(Banner.Defend -> 1), Map(Banner.Attack -> 5)))).get
      assertTrue(
        again.isLeft, s1.verdict.isEmpty, s1.alarm, !s2.alarm, s2.verdict.isEmpty, s3.verdict.isEmpty, s4.verdict.isEmpty,
        s5.verdict.map(_.winner).contains(Banner.Attack), gone.isLeft,
        dead.fallen == Vector("乙"), flags == (Some(Banner.Attack), None),
        wiped.verdict.map(_.winner).contains(Banner.Defend), held.verdict.map(_.winner).contains(Banner.Defend),
        held.verdict.map(_.why).contains("守方坚守了 30 分钟"), SiegeRules.DurationMs == 1_800_000L
      )
    },
    test("守岗的人机只打对面带旗的人：路过的不打，参战的走近就挨打；离岗太远的不追") {
      val f = Flags()
      val w = world(f)
      w.monsters.foreach(w.remove)
      val post = Cell(60, 60)
      w.enlistBots(Banner.Defend, Vector(SiegeSquad(0, Vector(GearTier.Zuma -> Job.Warrior, GearTier.Zuma -> Job.Wizard, GearTier.Zuma -> Job.Taoist), post, BotOrder.Hold(post, watch(SiegeRules.PostLeash)))))
      val passer = join(w, "路人", Cell(62, 60))
      val far    = join(w, "远客", Cell(60 + SiegeRules.PostLeash + 5, 60))
      f.of = Map("远客" -> Banner.Attack)
      run(w, 6000)
      // 人机道士的群体加防会顺带加到身边的路人身上（属性重算，血上限变回本来的），只看他掉没掉血
      val ignored = passer.hp == passer.maxHp && far.hp == far.maxHp
      val fighter = join(w, "勇士", Cell(63, 60))
      f.of = f.of + ("勇士" -> Banner.Attack)
      run(w, 6000)
      assertTrue(bots(w).size == 3, bots(w).forall(_.banner.contains(Banner.Defend)), ignored, fighter.hp < 100_000, passer.hp == passer.maxHp)
    },
    test("往皇宫冲的人机：走到皇宫门旁边就换到皇宫那张图（没真人的图也推进），在那边落地守着正中") {
      val f      = Flags()
      val city   = world(f, SiegeRules.CityMap, 700, 400)
      val palace = World(catalog, catalog.map(SiegeRules.PalaceMap).get, Terrain.open(23, 27), Rng.seeded(5), UidSource.counter(3_000_000), Millis(0), muster = f)
      val heart  = BotOrder.Hold(SiegeRules.PalaceHeart, watch(40))
      city.enlistBots(Banner.Attack, Vector(SiegeSquad(0, Vector(GearTier.Woma -> Job.Warrior), Cell(633, 278), BotOrder.March(Nil, SiegeRules.PalaceMap, watch(SiegeRules.MarchReach), heart))))
      val awake = city.awake && !city.hasPlayers
      val leaving = (0 until 200).iterator.map { _ =>
        city.tick(city.now + 50)
        city.flush().botsLeaving
      }.find(_.nonEmpty).getOrElse(Vector.empty)
      leaving.foreach(palace.admitBot)
      val landed = bots(palace)
      assertTrue(
        awake, leaving.size == 1, bots(city).isEmpty, landed.size == 1, landed.head.banner.contains(Banner.Attack),
        palace.census == Map(Banner.Attack -> 1), city.census.isEmpty
      )
    },
    test("守岗的人机挨打一起记仇（#1593，同卧龙山庄）：警戒圈外放冷箭的，身边的人机都追打他") {
      val f = Flags()
      val w = world(f)
      w.monsters.foreach(w.remove)
      val post = Cell(60, 60)
      w.enlistBots(Banner.Defend, Vector(SiegeSquad(0, Vector(GearTier.Zuma -> Job.Warrior, GearTier.Zuma -> Job.Wizard, GearTier.Zuma -> Job.Taoist), post, BotOrder.Hold(post, watch(SiegeRules.PostLeash)))))
      val sniper = join(w, "冷箭", Cell(60 + SiegeRules.PostLeash + 4, 60))
      f.of = Map("冷箭" -> Banner.Attack)
      run(w, 500)
      val calm = bots(w).forall(focus(w, _).isEmpty)
      val wiz  = bots(w).find(_.job == Job.Wizard).get
      w.vitals.strike(Some(sniper), wiz, Blow(Defence.Pierce, 1)): Unit
      run(w, 1000)
      assertTrue(calm, bots(w).forall(focus(w, _).contains(sniper.id)))
    },
    test("往皇宫冲的人机（#1593）：路上身边 marchReach 格内有对面的人就停下打，离路远的不理；人走了接着沿路点冲") {
      val f = Flags()
      val w = world(f)
      w.monsters.foreach(w.remove)
      val heart = BotOrder.Hold(SiegeRules.PalaceHeart, watch(40))
      // 路点隔 15 格（真战场的路点隔十几到二十几格）
      val route = List(Cell(35, 60), Cell(50, 60), Cell(65, 60), Cell(80, 60), Cell(95, 60))
      w.enlistBots(Banner.Attack, Vector(SiegeSquad(0, Vector(GearTier.Woma -> Job.Warrior), Cell(20, 60),
        BotOrder.March(route, SiegeRules.PalaceMap, watch(SiegeRules.MarchReach), heart))))
      val b       = bots(w).head
      val foe     = join(w, "守军", Cell(33, 61))
      val aside   = join(w, "旁观", Cell(30, 60 + SiegeRules.MarchReach + 10))
      f.of = Map("守军" -> Banner.Defend, "旁观" -> Banner.Defend)
      // 玩家自己回血快，看这段时间里最低的血
      val low = (0L until 10_000L by 50L).foldLeft(foe.hp) { (m, _) => run(w, 50); m min foe.hp }
      val fought = focus(w, b).contains(foe.id) && low < 100_000 && b.cell.chebyshev(foe.cell) <= 2
      w.grid.teleportActor(foe, Cell(33, 110))
      run(w, 20_000)
      assertTrue(fought, aside.hp == aside.maxHp, focus(w, b).isEmpty, b.cell.x > 45)
    },
    test("往皇宫冲的人机挨了打（#1593）：追打的人到开打处 marchReach + 施法距离，再远就放下，回到路上接着冲") {
      val f = Flags()
      val w = world(f)
      w.monsters.foreach(w.remove)
      val heart = BotOrder.Hold(SiegeRules.PalaceHeart, watch(40))
      val route = List(Cell(50, 60), Cell(65, 60), Cell(80, 60), Cell(95, 60))
      w.enlistBots(Banner.Attack, Vector(SiegeSquad(0, Vector(GearTier.Woma -> Job.Warrior), Cell(40, 60),
        BotOrder.March(route, SiegeRules.PalaceMap, watch(SiegeRules.MarchReach), heart))))
      val b   = bots(w).head
      val foe = join(w, "守军", b.cell.step(Dir.Down))
      f.of = Map("守军" -> Banner.Defend)
      run(w, 100) // 插上旗
      w.vitals.strike(Some(foe), b, Blow(Defence.Pierce, 1)): Unit
      run(w, 500)
      val ground = w.bots.minds(b.id).ground
      val chase  = Watch(SiegeRules.MarchReach, 0).chase
      // 拉到开打处警戒圈外、追打范围内：照追
      ground.foreach(g => w.grid.teleportActor(foe, Cell(g.x, g.y + chase - 2)))
      run(w, 1000)
      val kept = focus(w, b).contains(foe.id)
      // 拉出追打范围：放下，接着往路点冲
      ground.foreach(g => w.grid.teleportActor(foe, Cell(g.x, g.y + chase + 6)))
      run(w, 1000)
      val dropped = focus(w, b).isEmpty
      run(w, 8000)
      assertTrue(ground.isDefined, kept, dropped, ground.exists(g => b.cell.x > g.x + 10))
    },
    test("攻方进了皇宫：守外围的人机改成沿路回防") {
      val f    = Flags()
      val w    = world(f)
      val post = Cell(60, 60)
      val back = BotOrder.March(List(Cell(70, 70)), SiegeRules.PalaceMap, watch(SiegeRules.MarchReach), BotOrder.Hold(SiegeRules.PalaceHeart, watch(40)))
      w.enlistBots(Banner.Defend, Vector(SiegeSquad(0, Vector(GearTier.Woma -> Job.Warrior), post, BotOrder.Hold(post, watch(12), Some(back)))))
      val b = bots(w).head
      w.raiseAlarm()
      run(w, 3000)
      assertTrue(w.bots.squadOf(b).exists(_.order.isInstanceOf[BotOrder.March]), b.cell.chebyshev(Cell(70, 70)) < post.chebyshev(Cell(70, 70)))
    },
    test("参战时诱惑宝宝寄存、出局放回；参战时放不了诱惑之光；召唤的照常跟着") {
      val f      = Flags()
      val w      = world(f)
      val tamed  = PetData(MonsterName("骷髅"), 100, mir.rules.PetBody(100, Span(1, 2), Span(0, 0), Span(0, 0)), 1)
      val shinsu = PetData(MonsterName("神兽"), 100, mir.rules.PetBody(100, Span(1, 2), Span(0, 0), Span(0, 0)), 1, Some(mir.rules.Summoning(1, 10)))
      val d  = CharacterData.newbie(catalog, "法师", Job.Wizard, Sex.Male, UidSource.counter(9000))
      val p  = w.player(w.join(d.copy(place = Place(w.mapId, Cell(20, 20)), pets = List(tamed, shinsu)))).get
      def onMap = p.pets.flatMap(w.actor).collect { case m: Monster => m.defn.name.value }.toList.sorted
      val before = onMap
      f.of = Map("法师" -> Banner.Attack)
      run(w, 100)
      val during = onMap
      val saved  = w.snapshot(p.id).get.pets.map(_.kind.value).sorted
      p.skills += LearnedSkill(mir.model.Skill.Tame.id, 3, 0, None)
      val hen  = w.spawner.spawnMonster(catalog.monster(MonsterName("鸡")).get, None, Cell(22, 20), 0).get
      val tame = Combat.cast(w, p, mir.model.Skill.Tame.id, SpellTarget(hen.cell, Some(hen)))
      f.of = Map.empty
      run(w, 100)
      assertTrue(
        before == List("神兽", "骷髅"), during == List("神兽"), saved == List("神兽", "骷髅"),
        tame.isInstanceOf[Outcome.Refused], onMap == List("神兽", "骷髅"), p.parkedPets.isEmpty
      )
    },
    test("参战时战死：红名也不掉东西、不算 PK") {
      val f = Flags()
      val w = world(f)
      val p = join(w, "红名", Cell(30, 30), hp = 10)
      p.pkPoints = 300
      f.of = Map("红名" -> Banner.Attack)
      run(w, 100)
      val bag = p.bag.count(_.isDefined)
      w.vitals.damage(p, p.hp, None)
      val log = w.flush().chronicle.collect { case c: Chronicle.PlayerSlain => c }
      assertTrue(p.dead, log.map(_.verdict) == Vector(DeathVerdict.Siege), log.forall(_.lost.isEmpty), p.bag.count(_.isDefined) == bag)
    }
  )
