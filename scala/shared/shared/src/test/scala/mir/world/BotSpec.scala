package mir.world

import mir.core.*
import mir.data.*
import mir.model.*
import mir.rules.DeathDrops.wornDrops
import mir.rules.{BotSquads, Pk, Rng, Ward}
import mir.model.DeathDrop
import mir.model.Skill
import mir.protocol.GameCmd
import mir.terrain.Terrain
import mir.testkit.TestFiles
import zio.test.*

/** 人机（#1440）：一组三人主动打人、只盯人不打宝宝、杀它给经验掉身上装备不算 PK、不补齐的组死了不重刷（大厅人机 #1536、攻沙巴克 #1626 删了；站点见 ManorSpec，试炼房见 TrialSpec）。 */
object BotSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  private val other = MapDef(MapId("T"), "T", "测试", Set.empty, 100, 100)

  private def world(map: MapDef = other, seed: Long = 7): World =
    World(catalog, map, Terrain.open(map.width, map.height), Rng.seeded(seed), UidSource.counter(1_000_000), Millis(0))

  /** 测试用的警戒：守着的地方 10 格内的人都打，身边 15 格内的人机挨打一起记仇（#1593 前的 aggroRange、helpRange） */
  private val Guard = 10
  private val testWatch = Watch(Guard, help = 15)

  /** 原 bots.tsv 各档的等级（#1626 前测试用的攻沙巴克人机档）：测试用试炼房对手那几档的装备和这些等级 */
  private val OldLevel = Map(GearTier.Woma -> 35, GearTier.Zuma -> 40, GearTier.Redmoon -> 44, GearTier.Thunder -> 48, GearTier.Ultimate -> 52)

  /** 在 at 附近放一组 rank 档的人机（档表「一组」的职业，守着 at，不补齐），返回这一组 */
  private def crew(w: World, rank: String, at: Cell, level: Option[Int] = None, jobs: Option[List[Job]] = None): Vector[Player] =
    val before = bots(w).map(_.id).toSet
    w.bots.muster(rank, at, testWatch, level, jobs)
    bots(w).filterNot(b => before(b.id))

  /** 在 at 附近放穿 tier 档装备的人机（试炼房对手那几档、原 bots.tsv 的等级，战法道各一，各成一组） */
  private def squad(w: World, tier: GearTier, at: Cell): Vector[Player] =
    Job.values.toVector.flatMap(j => crew(w, s"试炼${tier.label}", at, OldLevel.get(tier), Some(List(j))))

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
    p

  private def bots(w: World): Vector[Player] = w.characters.collect { case b: Bot => b }

  /** 玩家 p 照真人的走法死追 b：贴身就砍，不贴身就朝它跑；推进 ms 毫秒，返回 p 挨了几下打（掉血的次数） */
  private def chase(w: World, p: Player, b: Player, ms: Long, each: () => Unit = () => ()): Int =
    (0L until ms by 50L).foldLeft((0, p.hp)) { case ((n, last), _) =>
      each()
      if w.now >= p.busyUntil && !b.dead then
        val d = p.cell.chebyshev(b.cell)
        if d <= 1 then Combat.attack(w, p, p.cell.dirTo(b.cell)): Unit
        else
          val dir = p.cell.dirTo(b.cell)
          w.grid.move(p, dir, run = d > 2 && w.walkableFor(p)(p.cell.step(dir, 2))) || w.grid.move(p, dir, run = false): Unit
      run(w, 50)
      (if p.hp < last then n + 1 else n, p.hp)
    }._1

  /** 推进 ms 毫秒，返回 p 掉血的次数 */
  private def hitsTaken(w: World, p: Player, ms: Long): Int =
    (0L until ms by 50L).foldLeft((0, p.hp)) { case ((n, last), _) =>
      run(w, 50)
      (if p.hp < last then n + 1 else n, p.hp)
    }._1

  /** 推进 ms 毫秒，返回这期间 p 最低的血（玩家自己回血快，只看结尾看不出挨没挨打） */
  private def lowest(w: World, p: Player, ms: Long): Int =
    (0L until ms by 50L).foldLeft(p.hp) { (low, _) =>
      run(w, 50)
      low min p.hp
    }

  /** 把除了 keep 以外的人机挪到地图另一角，测试只和 keep 打交道 */
  private def isolate(w: World, keep: Player): Unit =
    bots(w).filterNot(_ eq keep).zipWithIndex.foreach((b, i) => w.grid.teleportActor(b, Cell(2 + i % 30, 95 - i / 30)))

  /** 一组守着 at 的 tier 档人机里 job 那个，挪到 at 上，其余同组的挪到地图另一角 */
  private def lone(w: World, tier: GearTier, job: Job, at: Cell = Cell(80, 20)): Player = loneOf(w, squad(w, tier, at), job, at)

  /** 一组里 job 那个挪到 at 上，其余同组的挪到地图另一角 */
  private def loneOf(w: World, group: Vector[Player], job: Job, at: Cell = Cell(80, 20)): Player =
    val b = group.find(_.job == job).get
    isolate(w, b)
    w.grid.teleportActor(b, at)
    b

  /** 人机正在打谁 */
  private def focus(w: World, b: Player): Option[ActorId] = w.bots.minds.get(b.id).flatMap(_.focus)

  private def clearMonsters(w: World): Unit =
    w.monsters.filter(_.master.isEmpty).foreach(w.remove)

  /**
   * 推人的场面（#1652）：70 级 job（学会 3 级冲撞、抗拒火环，蓝管够）站 (50,50)；20 级试炼祖玛档的战士人机在 (51,50)（同组别的挪走）；
   * 一只钉住的蛤蟆在 (49,50)。返回（图、施法的人、人机、蛤蟆）。
   */
  private def shoveScene(job: Job): (World, Player, Player, Monster) =
    val w = world()
    clearMonsters(w)
    val b = loneOf(w, crew(w, "试炼祖玛", Cell(51, 50), Some(20), Some(List(Job.Warrior))), Job.Warrior, Cell(51, 50))
    val d = CharacterData.newbie(catalog, "推手", job, Sex.Male, UidSource.counter(4242))
    val p = w.player(w.join(d.copy(place = Place(w.mapId, Cell(50, 50)), level = 70))).get
    p.skills ++= List(Skill.Rush, Skill.Repel, Skill.LionRoar).map(s => LearnedSkill(s.id, 3, 0, None))
    p.stats = p.stats.copy(maxHp = 100_000, maxMp = 100_000)
    p.hp = 100_000
    p.mp = 100_000
    p.arrivedAt = Millis(-Pk.ArrivalGraceMs)
    val m = w.spawner.spawnMonster(catalog.monster(MonsterName("蛤蟆")).get, None, Cell(49, 50), 0).get
    m.statuses.put(Status.Seized, Millis(Long.MaxValue / 2))
    (w, p, b, m)

  /** p 对着 t 放技能 s */
  private def cast(w: World, p: Player, s: Skill, t: Actor): Unit =
    w.handle(p.id, GameCmd.Cast(s.id, Some(t.id), t.cell))
    w.flush(): Unit

  /** 内置表把试炼祖玛档改成「推不动」 */
  private lazy val unpushableTrial: mir.tuning.Tables =
    val f   = mir.tuning.BotRankTable.File
    val lines = mir.tuning.Builtin.files(f).split("\n", -1)
    val col   = lines.find(l => !l.startsWith("#") && l.trim.nonEmpty).get.split("\t", -1).indexOf("推不动")
    val txt = lines.map { l =>
      if l.startsWith("试炼祖玛\t") then l.split("\t", -1).updated(col, "是").mkString("\t") else l
    }.mkString("\n")
    mir.tuning.Tables.decode(mir.tuning.Builtin.files.updated(f, txt)).fold(e => throw new AssertionError(e.mkString("；")), identity)

  def spec = suite("人机（#1440）")(
    test("装备表里的东西都在数据表里，且穿在对的位置上") {
      val ranks = mir.tuning.Tuning.current.botRanks.rows.toList
      val wrong = for
        rk   <- ranks
        job  <- rk.jobs
        sex  <- Sex.values.toList
        (slot, name) <- BotSquads.outfit(rk, job, sex).toList
        bad = catalog.item(name) match
          case None    => Some(s"$name 不在数据表")
          case Some(d) => Option.when(!mir.data.ItemKind.slots(d.kind).contains(slot))(s"$name 不能穿在 $slot")
        if bad.isDefined
      yield bad.get
      val supplies = ranks.flatMap(rk => Job.values.toList.flatMap(BotSquads.supplies(rk, _))).map(_._1).distinct.filter(catalog.item(_).isEmpty)
      assertTrue(wrong.isEmpty, supplies.isEmpty)
    },
    test("没站点的图不刷人机；放一组是档表「一组」的几个人，名字照档表模板、穿那一档的套装、满血，不算真人玩家") {
      val empty = world()
      val w  = world()
      val bs = crew(w, "护卫", Cell(50, 50)) ++ crew(w, "庄主", Cell(50, 50)) ++ squad(w, GearTier.Woma, Cell(50, 50))
      assertTrue(
        bots(empty).isEmpty,
        bs.map(_.charName) == Vector("卧龙护卫【战】", "卧龙护卫【法】", "卧龙护卫【道】", "卧龙庄主【战】", "卧龙庄主【法】", "卧龙庄主【道】", "沃玛战士·1", "沃玛法师·1", "沃玛道士·1"),
        bs.take(3).forall(_.level == 45), bs.slice(3, 6).forall(_.level == 80), bs.drop(6).forall(_.level == 35),
        bs.forall(b => b.worn.contains(EquipSlot.Weapon) && b.worn.contains(EquipSlot.Dress) && b.hp == b.maxHp),
        w.players.isEmpty, !w.hasPlayers
      )
    },
    test("玩家走近，人机组一起来打他：打出血，不算 PK、不变灰") {
      val w = world()
      clearMonsters(w)
      val p = join(w, "勇士", Cell(50, 50))
      val group = squad(w, GearTier.Woma, Cell(56, 50))
      run(w, 8000)
      val focus = group.flatMap(this.focus(w, _)).distinct
      assertTrue(p.hp < 100_000, focus == Vector(p.id), p.pkPoints == 0, !p.brawler)
    },
    test("打死人机：归属者拿到这档经验，不涨 PK 值；不补齐的组尸体清掉后不重刷") {
      val w = world()
      clearMonsters(w)
      val p = join(w, "勇士", Cell(70, 70))
      val b = loneOf(w, crew(w, "护卫", Cell(80, 20)), Job.Warrior)
      val name = b.charName
      w.grid.teleportActor(b, Cell(71, 70))
      val before = p.exp.value + 0L
      val lv     = p.level
      w.vitals.strike(Some(p), b, Blow(Defence.Pierce, 10)): Unit
      w.vitals.damage(b, b.hp, Some(p.id))
      val gained = p.level > lv || p.exp.value > before
      run(w, 11_000)
      val gone = !w.characters.exists(_.charName == name)
      run(w, 60_000)
      val back = w.characters.exists(_.charName == name)
      assertTrue(b.dead, gained, p.pkPoints == 0, !p.brawler, gone, !back)
    },
    test("人机掉装备的概率：护卫每件 5%") {
      given Rng = Rng.seeded(3)
      val t = BotSquads.rank("护卫").get
      val n = 20_000
      val hits = (1 to n).count(_ => BotSquads.deathDrop(t).wornDrops)
      assertTrue(math.abs(hits.toDouble / n - 0.05) < 0.01)
    },
    test("人机死了和玩家被杀走同一条撒装备（#1543）：包裹不掉、身上掉了的从身上拿走、带归属者的保护") {
      val w = world()
      clearMonsters(w)
      val b    = lone(w, GearTier.Woma, Job.Warrior)
      val worn = b.worn.size
      val bag  = b.bag.count(_.isDefined)
      val ward = Some(Ward("勇士", w.now + mir.rules.Rates.lootWardMs))
      val lost = w.vitals.shed(b, DeathDrop(bagPerTenThousand = 0, wornPerTenThousand = 10_000), Some("勇士"))
      val ground = w.groundItems.filter(_.loot.isInstanceOf[Loot.Item])
      assertTrue(
        BotSquads.deathDrop(BotSquads.rank("护卫").get).bagPerTenThousand == 0,
        worn > 0, bag > 0, lost.size == worn, b.worn.isEmpty, b.bag.count(_.isDefined) == bag,
        ground.size == worn, ground.forall(_.ward == ward)
      )
    },
    test("人机身上的装备照打怪爆装备的规则掷极品（#1689）：约两成件数是极品，属性算上极品，死了掉下来带着极品") {
      val w  = world()
      clearMonsters(w)
      val bs = (1 to 30).toVector.flatMap(i => crew(w, "护卫", Cell(10 + i * 2, 50)))
      val upgradable = bs.flatMap(_.worn.values).filter(it => catalog.item(it.name).exists(d => mir.tuning.UpgradePart.ofMode(d.mode).isDefined))
      val share      = upgradable.count(_.bonus.isDefined).toDouble / upgradable.size
      // 属性算上了极品：把极品去掉重算，属性变了
      val b       = bs.find(_.worn.values.exists(_.bonus.exists(bo => bo.dc + bo.ac + bo.mac + bo.mc + bo.sc > 0))).get
      val withIt  = b.stats
      val special = b.worn.values.filter(_.bonus.isDefined).toSet
      b.worn.mapValuesInPlace((_, it) => it.copy(bonus = None))
      w.vitals.recalc(b)
      val without = b.stats
      // 掉下来的就是身上那几件（含极品）
      val c     = bs.filterNot(_ eq b).find(_.worn.values.exists(_.bonus.isDefined)).get
      val worn  = c.worn.values.toSet
      val lost  = w.vitals.shed(c, DeathDrop(bagPerTenThousand = 0, wornPerTenThousand = 10_000), None)
      assertTrue(upgradable.size > 300, share > 0.12, share < 0.28, withIt != without, special.nonEmpty, lost.toSet == worn, lost.exists(_.bonus.isDefined))
    },
    test("被人机杀是普通死亡：不涨谁的 PK 值，日志写人机；掉东西查死亡掉落表「人机」那行（#1573）") {
      // 「人机」那行改成 100%、其余 0：被人机杀死的东西全掉
      val text = s"地图\t图名\t凶手\t包裹%\t身上%\n*\t\t*\t0\t0\n*\t\t${KillerKind.Bot.label}\t100\t100\n"
      val t    = mir.tuning.Tables.decode(mir.tuning.Builtin.files.updated(mir.tuning.DeathDropTable.File, text)).toOption.get
      mir.tuning.Tuning.withTables(t) {
        val w = world()
        clearMonsters(w)
        val p = join(w, "勇士", Cell(70, 70), hp = 50)
        p.bag(0) = w.newItem(ItemName("金创药(中量)"))
        val worn = p.worn.size
        val b = lone(w, GearTier.Ultimate, Job.Warrior)
        w.grid.teleportActor(b, Cell(71, 70))
        p.hp = 1
        w.vitals.strike(Some(b), p, Blow(Defence.Pierce, 10)): Unit
        val log = w.flush().chronicle.collect { case c: Chronicle.PlayerSlain => c }
        assertTrue(
          p.dead, b.pkPoints == 0, log.map(_.verdict) == Vector(DeathVerdict.Ordinary), log.map(_.by) == Vector(Slayer.Bot(b.charName)),
          worn > 0, p.worn.isEmpty, (p.bag ++ p.belt).forall(_.isEmpty), log.map(_.lost.size).sum >= worn + 1
        )
      }
    },
    test("宝宝打人机：先还手打身边的宝宝（用户 12-09 16:08 #1851）；主人在追打范围里也算能打的（宝宝打掉的血算主人的威胁）") {
      val w = world()
      clearMonsters(w)
      val p = join(w, "道长", Cell(70, 70), Job.Taoist)
      // 主人在警戒圈外、追打范围内
      val b = lone(w, GearTier.Woma, Job.Warrior, Cell(70 + Guard + 3, 70))
      val pet = w.spawner.spawnMonster(catalog.monster(MonsterName("神兽")).get, None, b.cell.step(Dir.Left), 0).get
      pet.adopt(p)
      p.followers += pet.id
      w.vitals.strike(Some(pet), b, Blow(Defence.Pierce, 5)): Unit
      run(w, 1000)
      assertTrue(focus(w, b).contains(pet.id))
    },
    test("给人机下红毒（不掉血）也算挨打：人机去打下毒的人（#1513）") {
      val w = world()
      clearMonsters(w)
      val p = join(w, "道长", Cell(70, 70), Job.Taoist)
      // 下毒的人在警戒圈外、追打范围内：只有记了仇才会去打他
      val b = lone(w, GearTier.Woma, Job.Warrior, Cell(70 + Guard + 3, 70))
      w.conditions.poison(b, PoisonKind.Red, 60_000, 25, p.id)
      run(w, 1000)
      assertTrue(focus(w, b).contains(p.id))
    },
    test("一组人机会放技能配合：法师开魔法盾、道士召神兽加防，战士贴上来砍") {
      val w = world()
      clearMonsters(w)
      val p = join(w, "勇士", Cell(50, 50))
      val squad = this.squad(w, GearTier.Redmoon, Cell(57, 52))
      // 战士贴上来砍过（战士冲撞会把人推开、推出警戒圈就放下，所以看整场里贴近过，不看最后一刻）
      val war0 = squad.find(_.job == Job.Warrior).get
      val closest = (1 to 30).map { _ =>
        run(w, 500)
        war0.cell.chebyshev(p.cell)
      }.min
      val wiz = squad.find(_.job == Job.Wizard).get
      val tao = squad.find(_.job == Job.Taoist).get
      assertTrue(
        squad.size == 3, wiz.statuses.has(StatusKind.Shield), tao.followers.nonEmpty,
        squad.exists(_.statuses.has(StatusKind.ArmorUp)), closest <= 1, p.hp < 100_000 - 2000
      )
    },
    test("锁定一个人后，别人来打也不换目标") {
      val w = world()
      clearMonsters(w)
      val a = join(w, "甲", Cell(50, 50))
      val b = lone(w, GearTier.Zuma, Job.Warrior, Cell(52, 50))
      run(w, 1000)
      val first = focus(w, b)
      val c = join(w, "乙", Cell(53, 51))
      (1 to 10).foreach { _ =>
        w.vitals.strike(Some(c), b, Blow(Defence.Pierce, 1)): Unit
        run(w, 300)
      }
      assertTrue(first.contains(a.id), focus(w, b).contains(a.id))
    },
    test("挨打后 30 秒内都记着（#1542）：人机丢了目标，30 秒内还会找回打过它的人；过了 30 秒就不认了") {
      val w   = world()
      clearMonsters(w)
      val p   = join(w, "道长", Cell(70, 70), Job.Taoist)
      p.settings = p.settings.copy(autoHunt = false)
      val far = Guard + 3 // 警戒圈外、追打范围内：只有记了仇才会去打他
      val b   = lone(w, GearTier.Woma, Job.Warrior, Cell(70 + far, 70))
      def focus = this.focus(w, b)
      // 让人机忘掉目标、两人放回原处、同组的再挪回地图另一角（追人时它们也跟来了），看它下一次挑目标挑不挑得回来
      def forget() =
        w.bots.minds.get(b.id).foreach(_.forget())
        isolate(w, b)
        w.grid.teleportActor(b, Cell(70 + far, 70))
        w.grid.teleportActor(p, Cell(70, 70))
      w.grid.teleportActor(b, Cell(70 + far, 70))
      w.vitals.damage(b, 1, Some(p.id))
      run(w, 1000)
      forget()
      run(w, 1000)
      val back = focus
      // #1865 起仇按家记、任一方向：人机自己打他也算结仇，所以这 30 秒让他躲远（两边都没再动手）
      w.bots.minds.get(b.id).foreach(_.forget())
      w.grid.teleportActor(p, Cell(10, 10))
      run(w, Grudge.Ms)
      forget()
      run(w, 1000)
      assertTrue(back.contains(p.id), focus.isEmpty)
    },
    test("守着的人机追出警戒圈、放下目标时瞬移回站点，不慢慢走回去挨圈外的人白打（用户 12-03 #1593）") {
      val w = world()
      clearMonsters(w)
      val post = Cell(50, 50)
      val p = join(w, "法师", Cell(50 + testWatch.chase - 1, 50), Job.Wizard)
      p.settings = p.settings.copy(autoHunt = false)
      val b = lone(w, GearTier.Woma, Job.Warrior, post)
      w.vitals.strike(Some(p), b, Blow(Defence.Pierce, 1)): Unit
      run(w, 8000)
      val chased = focus(w, b).contains(p.id) && b.cell.chebyshev(post) > Guard
      w.grid.teleportActor(p, Cell(50 + testWatch.chase + 3, 50))
      run(w, 600)
      assertTrue(chased, focus(w, b).isEmpty, b.cell.chebyshev(post) <= mir.tuning.Tuning.current.botRules(mir.tuning.BotRuleParams.spawnSpread))
    },
    test("宝宝打人机、主人躲在追打范围外：还手打宝宝，不追主人（用户 12-09 16:08 #1851「道士躲在宝宝后面，人机不追出警戒范围」，代替 #1593 主人躲多远都追）") {
      val w = world()
      clearMonsters(w)
      val post = Cell(30, 50)
      val p = join(w, "道长", Cell(30 + testWatch.chase + 10, 50), Job.Taoist)
      p.settings = p.settings.copy(autoHunt = false)
      val b = lone(w, GearTier.Woma, Job.Warrior, post)
      val pet = w.spawner.spawnMonster(catalog.monster(MonsterName("神兽")).get, None, b.cell.step(Dir.Right), 0).get
      pet.adopt(p)
      p.followers += pet.id
      w.vitals.strike(Some(pet), b, Blow(Defence.Pierce, 5)): Unit
      run(w, 1000)
      assertTrue(!focus(w, b).contains(p.id), pet.dead || focus(w, b).contains(pet.id))
    },
    test("隐身骗不了人机（用户 12-02 #1561）：在人机身边隐身，人机照样盯着打；隐身打了它跑远也照样追") {
      val w = world()
      clearMonsters(w)
      val p = join(w, "道长", Cell(70, 70), Job.Taoist)
      p.settings = p.settings.copy(autoHunt = false)
      val b = lone(w, GearTier.Woma, Job.Warrior, Cell(73, 70))
      w.conditions.addStatus(p, Status.Invisible, 60_000)
      run(w, 3000)
      val hp = p.hp
      assertTrue(p.statuses.has(StatusKind.Invisible), focus(w, b).contains(p.id), hp < p.maxHp)
    },
    suite("推不动（用户 12-04 #1652）")(
      test("内置表：卧龙山庄各档推不动，试炼房的对手照等级规则") {
        val t = mir.tuning.Tuning.current.botRanks
        assertTrue(
          List("护卫", "将军", "护法", "长老", "庄主").forall(k => t(k).exists(_.unpushable)),
          mir.rules.TrialRules.offered.forall((g, _) => Job.values.forall(j => t(s"试炼${g.label}").exists(!_.unpushable)))
        )
      },
      test("空着的档照等级规则：70 级战士冲撞推得动 20 级人机；法师抗拒火环推得开") {
        val (w, p, b, _) = shoveScene(Job.Warrior)
        cast(w, p, Skill.Rush, b)
        val rushed = (b.cell != Cell(51, 50), p.cell != Cell(50, 50))
        val (w2, q, b2, m2) = shoveScene(Job.Wizard)
        cast(w2, q, Skill.Repel, b2)
        assertTrue(rushed == (true, true), b2.cell != Cell(51, 50), m2.cell != Cell(49, 50))
      },
      test("表里写「是」后（不重刷人机，换表即生效）：冲撞撞上就停、人机不挨打；抗拒火环跳过人机，旁边的怪照推；人机的宝宝照推") {
        val (w, p, b, _)  = shoveScene(Job.Warrior)
        val (w2, q, b2, m2) = shoveScene(Job.Wizard)
        val pet = w2.spawner.spawnMonster(catalog.monster(MonsterName("蛤蟆")).get, None, Cell(50, 51), 0).get
        pet.adopt(b2)
        val hp0 = b.hp
        mir.tuning.Tuning.withTables(unpushableTrial) {
          cast(w, p, Skill.Rush, b)
          cast(w2, q, Skill.Repel, b2)
        }
        assertTrue(
          b.cell == Cell(51, 50), b.hp == hp0, p.cell == Cell(50, 50),
          b2.cell == Cell(51, 50), m2.cell != Cell(49, 50), pet.cell != Cell(50, 51)
        )
      }
    ),
    suite("狮子吼（用户 12-08 #1775 定）")(
      test("「推不动」的档吓不住，旁边的怪照吓；空着的档照吓") {
        val (w, p, b, m)    = shoveScene(Job.Warrior)
        val (w2, q, b2, m2) = shoveScene(Job.Warrior)
        mir.tuning.Tuning.withTables(unpushableTrial)(cast(w, p, Skill.LionRoar, b))
        cast(w2, q, Skill.LionRoar, b2)
        def scared(a: Actor) = a.statuses.has(StatusKind.Paralyzed)
        assertTrue(!scared(b), scared(m), scared(b2), scared(m2))
      }
    ),
    suite("打法（用户 12-01 #1519、12-02 #1562 简化）")(
      test("药喝完了也不逃：两成血以下的法师人机照样放招打人") {
        val w = world(other)
        val p = join(w, "勇士", Cell(50, 50))
        p.settings = p.settings.copy(autoHunt = false)
        w.bots.challenge("试炼祖玛", Job.Wizard, 40, Cell(53, 50))
        val b = bots(w).head
        b.bag.indices.foreach(b.bag(_) = None)
        b.hp = b.maxHp / 10
        assertTrue(!b.dead, lowest(w, p, 6000) < 100_000)
      },
      test("法师人机贴身也不退、不放抗拒火环：站在原地放冰咆哮砸人（用户 12-02 #1562）") {
        val w = world(other)
        val p = join(w, "勇士", Cell(50, 50))
        p.settings = p.settings.copy(autoHunt = false)
        p.level = 20
        w.bots.challenge("试炼祖玛", Job.Wizard, 40, Cell(51, 50))
        val b = bots(w).head
        w.grid.teleportActor(b, Cell(51, 50))
        val (cells, low) = (0L until 6000L by 50L).foldLeft((Set.empty[Cell], p.hp)) { case ((seen, low), _) =>
          run(w, 50)
          (seen + b.cell, low min p.hp)
        }
        assertTrue(cells == Set(Cell(51, 50)), p.cell == Cell(50, 50), low < 100_000, BotSquads.skills(Job.Wizard) == List(Skill.IceStorm, Skill.MagicShield, Skill.Thunder, Skill.FireWall)) // 雷电：雇佣兵法师打怪用（#1711）；火墙 #1772；没有抗拒火环
      },
      test("法师、道士人机够不着（超出施法距离）就走过去打（用户 12-02 #1562）") {
        val got = List(Job.Wizard, Job.Taoist).map { job =>
          val w = world(other)
          val p = join(w, "勇士", Cell(50, 50))
          p.settings = p.settings.copy(autoHunt = false)
          w.bots.challenge("试炼祖玛", job, 40, Cell(59, 50))
          val b = bots(w).head
          w.grid.teleportActor(b, Cell(59, 50))
          val low = lowest(w, p, 6000)
          job -> (b.cell.chebyshev(p.cell) <= mir.rules.SpellRules.CastRange, low < 100_000)
        }.toMap
        assertTrue(got == Map(Job.Wizard -> (true, true), Job.Taoist -> (true, true)))
      },
      test("道士人机开局就带满宝宝（用户 12-02 #1562）：骷髅（48 级起白虎）和神兽各满，不扣符不扣蓝") {
        def fresh(level: Int): (World, Player) =
          val w = world(other)
          w.bots.challenge("试炼祖玛", Job.Taoist, level, Cell(50, 50))
          (w, bots(w).head)
        val (w40, b40) = fresh(40)
        val (w48, b48) = fresh(48)
        val each  = mir.rules.SpellRules.SummonsEach
        val slots = List.fill(each)(mir.rules.SpellRules.SkeletonPet) ++ List.fill(each)(mir.rules.SpellRules.ShinsuPet)
        def kinds(w: World, b: Player) = b.followers.flatMap(w.actor).collect { case m: Monster => m.defn.name.value }.toList.sorted
        def talismans(b: Player) = b.bag.flatten.find(_.name.value == "护身符(大)").map(_.count)
        assertTrue(
          w40.roster.summoned(b40).map(_.value).sorted == slots.map(_.value).sorted, w48.roster.summoned(b48).map(_.value).sorted == slots.map(_.value).sorted,
          kinds(w40, b40) == (List.fill(each)("变异骷髅") ++ List.fill(each)("神兽")).sorted,
          kinds(w48, b48) == (List.fill(each)("白虎") ++ List.fill(each)("神兽")).sorted,
          b40.mp == b40.stats.maxMp, talismans(b40).contains(600)
        )
      },
      test("道士人机没满血就给自己加血、补上神圣战甲术和幽灵盾（用户 12-02 #1562）") {
        val w = world(other)
        clearMonsters(w)
        // 有真人在图上世界才走；放在警戒圈（trial-room.tsv foeGuard）外，人机没目标
        join(w, "路人", Cell(90, 90)): Unit
        w.bots.challenge("试炼祖玛", Job.Taoist, 40, Cell(50, 50))
        val b = bots(w).head
        b.hp = b.maxHp * 6 / 10
        val mended = (0L until 4000L by 50L).exists { _ =>
          run(w, 50)
          (b.mendingLeft > 0)
        }
        run(w, 4000)
        assertTrue(mended, b.statuses.has(StatusKind.ArmorUp), b.statuses.has(StatusKind.MagicArmorUp))
      },
      test("道士人机被人一直打：辅助和攻击轮流，不连放两次辅助、一直加血不还手（用户 12-03 #1604）") {
        val w = world(other)
        val p = join(w, "勇士", Cell(50, 50), hp = 10_000_000)
        p.settings = p.settings.copy(autoHunt = false)
        p.level = 40
        w.bots.challenge("试炼祖玛", Job.Taoist, 40, Cell(52, 50))
        val b = bots(w).head
        val support = Set(Skill.Healing, Skill.HolyArmor, Skill.SoulShield, Skill.SummonSkeleton, Skill.SummonShinsu)
        val attack  = Set(Skill.Poisoning, Skill.SoulFireBall)
        val byEffect = (support ++ attack).flatMap(s => catalog.skill(s.id).map(_.effect -> s)).toMap
        // 每一下施法动作（开始时刻不同的算一下）对应的技能；血一直压在六成（被人一直打着，一次治愈回不满）
        val casts = scala.collection.mutable.LinkedHashMap.empty[Long, Skill]
        chase(w, p, b, 15_000, () => {
          if b.hp > b.maxHp * 6 / 10 then b.hp = b.maxHp * 6 / 10
          val a = b.action
          if a.kind == ActKind.Spell then a.spellEffect.flatMap(byEffect.get).foreach(s => casts(a.startedAt.value) = s)
        }): Unit
        val seq = casts.values.toList
        val twice = seq.zip(seq.drop(1)).count((a, b) => support(a) && support(b))
        assertTrue(
          byEffect.size == (support ++ attack).size, seq.count(_ == Skill.Healing) >= 2, seq.count(attack) >= 2, twice == 0
        )
      },
      test("被战士一直追着贴身砍：法师、道士人机不会只顾着退，照样还手（玩家抓不到「只退不打」的死循环）") {
        val hits = List(Job.Wizard, Job.Taoist).map { job =>
          val w = world(other)
          val p = join(w, "勇士", Cell(50, 50), hp = 10_000_000)
          p.settings = p.settings.copy(autoHunt = false)
          p.level = 40
          w.bots.challenge("试炼祖玛", job, 40, Cell(52, 50))
          val b = bots(w).head
          job -> chase(w, p, b, 20_000)
        }.toMap
        // 20 秒里挨的打（道士只算本人和宝宝一起打的总伤害，宝宝也会帮着打）
        assertTrue(hits(Job.Wizard) >= 10, hits(Job.Taoist) >= 10)
      },
      test("法师人机没蓝了：不发呆，走上去用手砍") {
        val w = world(other)
        val p = join(w, "勇士", Cell(50, 50), hp = 10_000_000)
        p.settings = p.settings.copy(autoHunt = false)
        p.level = 40
        w.bots.challenge("试炼祖玛", Job.Wizard, 40, Cell(52, 50))
        val b = bots(w).head
        // 发呆是 0 下；走上去砍 20 秒约 8～16 下（随种子和人机身上掷出的极品变，#1689），只要求确实在砍
        assertTrue(chase(w, p, b, 20_000, () => b.mp = 0) >= 5)
      },
      test("玩家拿自己的火墙把身边一圈围起来：战士人机照样站在火里砍他，不会挪开又走回来") {
        val w = world(other)
        val p = join(w, "法师", Cell(50, 50), Job.Wizard, hp = 10_000_000)
        p.settings = p.settings.copy(autoHunt = false)
        w.bots.challenge("试炼祖玛", Job.Warrior, 40, Cell(54, 50))
        val b = bots(w).head
        Dir.values.foreach(d => w.conditions.addField(p.cell.step(d), FieldEffect.Fire(p.id, 1), 60_000): Unit)
        assertTrue(hitsTaken(w, p, 15_000) >= 10)
      },
      test("站在敌人的火墙上也不挪开（用户 12-02 #1562：三职业都不躲火墙）") {
        val w = world(other)
        val p = join(w, "法师", Cell(50, 50), Job.Wizard)
        p.settings = p.settings.copy(autoHunt = false)
        w.bots.challenge("试炼祖玛", Job.Wizard, 40, Cell(55, 50))
        val b = bots(w).head
        run(w, 2500) // 先开好魔法盾、锁定玩家
        val under = b.cell
        w.conditions.addField(under, FieldEffect.Fire(p.id, 1), 20_000): Unit
        run(w, 1000)
        assertTrue(b.cell == under)
      },
      test("战士人机挨刀、中毒都不挪格子，贴着一直砍（用户 12-02 #1561）") {
        val w = world(other)
        val p = join(w, "勇士", Cell(50, 50))
        p.settings = p.settings.copy(autoHunt = false)
        w.bots.challenge("试炼祖玛", Job.Warrior, 40, Cell(51, 50))
        val b = bots(w).head
        w.grid.teleportActor(b, Cell(51, 50))
        run(w, 2500)
        w.conditions.addStatus(b, Status.Poisoned(PoisonKind.Green, 5, w.now, Some(p.id)), 20_000): Unit
        // 贴着一直砍看挨了几下（掉血次数）：只比首尾血量会被玩家 10 万血的自然回复盖掉（#1689 起人机身上掷极品，随机数一变就比不出）
        val (spots, hits) = (1 to 20).foldLeft((Vector.empty[Cell], 0)) { case ((cs, n), _) =>
          w.vitals.strike(Some(p), b, Blow(Defence.Pierce, 1)): Unit
          val got = hitsTaken(w, p, 500)
          (cs :+ b.cell, n + got)
        }
        assertTrue(spots.forall(_ == Cell(51, 50)), hits >= 5)
      }
    )
  )
