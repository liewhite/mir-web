package mir.world

import mir.core.*
import mir.data.*
import mir.model.*
import mir.protocol.*
import mir.rules.{DeathDrops, Pk, PkStanding, Rng, SafeZone}
import mir.model.DeathDrop
import mir.model.Skill
import mir.terrain.Terrain
import mir.testkit.TestFiles
import zio.json.*
import zio.json.ast.Json
import zio.test.*

/** PK（#1225）：安全区、灰名、PK 值涨落、死了掉东西（#1474、#1573）、守卫砍红名、宝宝护主、范围技能误伤、攻击模式（#1438）。 */
object PkSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  /** 不在数据表里的空地（没有安全区、刷怪、守卫） */
  private val open  = MapDef(MapId("T"), "T", "测试", Set.empty, 60, 60)
  /** 竞技地图（和竞技场同编号；别的带 FIGHT 的室内图整张算安全区） */
  private val arena = MapDef(MapId("0137"), "0137", "竞技测试", Set(MapFlag.Fight), 60, 60)
  /** 城里的店（数据表带 FIGHT） */
  private val shop  = MapDef(MapId("0108"), "0108", "药店测试", Set(MapFlag.Fight), 60, 60)
  /** 和比奇省同编号：出生点 (330, 266) 横竖 10 格内是安全区 */
  private val bichi = MapDef(MapId("0"), "0", "比奇测试", Set.empty, 700, 700)

  private final class Sim(val w: World):
    /** 推进 ms 毫秒，返回期间每人收到的提示 */
    def run(ms: Long): Map[ActorId, Vector[String]] =
      (0L until ms by 50L).foldLeft(Map.empty[ActorId, Vector[String]]) { (acc, _) =>
        w.tick(w.now + 50)
        merge(acc, notices())
      }

    def notices(): Map[ActorId, Vector[String]] =
      w.flush().messages.map((id, ms) => id -> ms.collect { case ServerMsg.Notice(t, _) => t })

    private def merge(a: Map[ActorId, Vector[String]], b: Map[ActorId, Vector[String]]) =
      (a.keySet ++ b.keySet).map(k => k -> (a.getOrElse(k, Vector.empty) ++ b.getOrElse(k, Vector.empty))).toMap

  private def sim(map: MapDef = open, company: Company = Company.Alone): Sim =
    Sim(World(catalog, map, Terrain.open(map.width, map.height), Rng.seeded(7), UidSource.counter(1_000_000), Millis(0), company))

  /** 只有一队的组队 */
  private def party(names: String*): Company = n => if names.contains(n) then names.toVector else Vector.empty

  private def join(w: World, name: String, at: Cell): Player =
    val d  = CharacterData.newbie(catalog, name, Job.Warrior, Sex.Male, UidSource.counter(name.hashCode.abs.toLong * 1000))
    val p  = w.player(w.join(d.copy(place = Place(w.mapId, at)))).get
    p.stats = p.stats.copy(maxHp = 100_000)
    p.hp = 100_000
    p.arrivedAt = Millis(-Pk.ArrivalGraceMs) // 过了进图保护（另有一项专测它）
    p.attackMode = AttackMode.All // 全体攻击：只看安全区、灰名这些规则（攻击模式另有几项专测）
    p

  private def put(w: World, name: String, at: Cell): Monster =
    w.spawner.spawnMonster(catalog.monster(MonsterName(name)).getOrElse(throw new AssertionError(name)), None, at, 0).get

  /** 必中、不扣防的一下 */
  private def hit(w: World, by: Actor, t: Actor, n: Int = 10): StrikeResult = w.vitals.strike(Some(by), t, Blow(Defence.Pierce, n))

  private def kill(w: World, by: Actor, t: Player): Unit =
    t.hp = 1
    hit(w, by, t): Unit

  private def standing(p: Player): PkStanding = p.look match
    case h: Look.Human => h.pk
    case _             => throw new AssertionError("不是玩家")

  def spec = suite("PK（#1225）")(
    test("死着进图：上线补报死亡经过，换图过来（如试炼打赢后在房里死了被送出）不补报（#1968）") {
      def told(entry: Entry): Vector[String] =
        val s = sim()
        val d = CharacterData.newbie(catalog, "补报", Job.Warrior, Sex.Male, UidSource.counter(19681L))
        val id = s.w.join(d.copy(place = Place(s.w.mapId, Cell(30, 30)), hp = Hp(0)), entry = entry)
        s.notices().getOrElse(id, Vector.empty)
      assertTrue(told(Entry.Login).contains(DeathNote.unrecorded), !told(Entry.Travel).contains(DeathNote.unrecorded))
    },
    test("安全区（出生点横竖 10 格）里打不了人、也挨不了人打；两人都在区外才能打") {
      val s  = sim(bichi)
      val a  = join(s.w, "甲", Cell(330, 270))
      val b  = join(s.w, "乙", Cell(331, 270))
      val inside = !s.w.canAttack(a, b) && !s.w.harms(a, b) && hit(s.w, a, b) == StrikeResult.Ignored
      s.w.grid.teleportActor(a, Cell(340, 266)) // 区内边上
      s.w.grid.teleportActor(b, Cell(341, 266)) // 区外
      val edge = !s.w.canAttack(a, b) && !s.w.canAttack(b, a)
      s.w.grid.teleportActor(a, Cell(342, 266))
      val pet = put(s.w, "蛤蟆", Cell(343, 266))
      pet.adopt(a)
      a.followers += pet.id
      s.w.grid.teleportActor(b, Cell(338, 266)) // 回到区内
      val petSafe = !s.w.harms(b, pet) && !s.w.canAttack(b, pet)
      s.w.grid.teleportActor(b, Cell(341, 266))
      assertTrue(
        SafeZone.covers(bichi.id, Cell(340, 276)), !SafeZone.covers(bichi.id, Cell(341, 266)),
        inside, edge,
        s.w.canAttack(a, b), s.w.harms(a, b), !s.w.isEnemy(a, b), (hit(s.w, a, b) match { case StrikeResult.Wounded(d, _) => d; case _ => -1 }) == (mir.tuning.Percent.of(10, mir.tuning.Tables.builtin.damageVs.percent(mir.tuning.Party.Player, mir.tuning.Party.Player))), // 伤害系数表：玩家打玩家按表打折（#1918）
        s.w.harms(b, pet), petSafe
      )
    },
    test("先动手打清白的人名字变灰 60 秒；被打的人还手不变灰；旁人看得到名字颜色") {
      val s = sim()
      val a = join(s.w, "甲", Cell(30, 30))
      val b = join(s.w, "乙", Cell(31, 30))
      s.run(100)
      hit(s.w, a, b)
      val seen = s.w.flush().messages.getOrElse(b.id, Vector.empty).collect { case ServerMsg.LookChanged(id, h: Look.Human) if id == a.id => h.pk }
      hit(s.w, b, a)
      val grayA = standing(a) == PkStanding.Brawler
      val cleanB = standing(b) == PkStanding.Clean
      s.run(Pk.FlagMs + 100)
      assertTrue(seen == Vector(PkStanding.Brawler), grayA, cleanB, standing(a) == PkStanding.Clean)
    },
    test("杀清白的人 PK 值 +100（黄名）、再杀一个红名；杀先动手的灰名是正当防卫、杀红名的都不加") {
      val s  = sim()
      val a  = join(s.w, "甲", Cell(30, 30))
      // 灰名先动手，被杀算正当防卫，还手的人也不变灰
      val v3 = join(s.w, "丁", Cell(30, 31))
      hit(s.w, v3, a)
      kill(s.w, a, v3)
      val n3     = s.notices()
      val lawful = a.pkPoints == 0 && !a.brawler
      val v1 = join(s.w, "乙", Cell(31, 30))
      kill(s.w, a, v1)
      val n1     = s.notices()
      val after1 = a.pkPoints
      val v2 = join(s.w, "丙", Cell(29, 30))
      kill(s.w, a, v2)
      val red = standing(a) == PkStanding.Red && a.pkPoints == 200
      // 红名被杀不算
      val v4 = join(s.w, "戊", Cell(30, 29))
      v4.pkPoints = 250
      kill(s.w, a, v4)
      assertTrue(
        v1.dead, after1 == 100, n1.getOrElse(a.id, Vector.empty).exists(_.contains("谋杀")),
        n1.getOrElse(v1.id, Vector.empty).exists(_.contains("甲")),
        red, v3.dead, lawful, n3.getOrElse(a.id, Vector.empty).exists(_.contains("正当")), v4.dead, a.pkPoints == 200
      )
    },
    test("宝宝打人算主人的：主人正打着谁、谁打了主人，宝宝就打谁；宝宝杀的 PK 值记在主人头上，宝宝打人不让主人变灰") {
      val s   = sim()
      val a   = join(s.w, "甲", Cell(30, 30))
      val b   = join(s.w, "乙", Cell(34, 30))
      val pet = put(s.w, "蛤蟆", Cell(31, 30))
      pet.adopt(a)
      a.followers += pet.id
      val calm = !s.w.isEnemy(pet, b)
      hit(s.w, b, a)
      val defends = s.w.isEnemy(pet, b)
      b.pkPoints = 0
      b.statuses.remove(StatusKind.Brawler) // 乙不算灰名，这样宝宝杀他算谋杀
      kill(s.w, pet, b)
      assertTrue(calm, defends, b.dead, a.pkPoints == Pk.KillPoints, !a.brawler)
    },
    test("宝宝护主两条（#1542）：同主人的另一只宝宝挨了谁的打也算，30 秒后不算；对方只把主人选成目标、没打中，宝宝不动手") {
      val s    = sim()
      val a    = join(s.w, "甲", Cell(30, 30))
      val b    = join(s.w, "乙", Cell(34, 30))
      val c    = join(s.w, "丙", Cell(30, 34))
      val pet1 = put(s.w, "蛤蟆", Cell(31, 30))
      val pet2 = put(s.w, "蛤蟆", Cell(29, 30))
      List(pet1, pet2).foreach { m =>
        m.adopt(a)
        a.followers += m.id
      }
      // 丙按住攻击对着甲、还没打中：以前宝宝就先动手，现在不
      c.engaged = Some(Engaged(a.id, s.w.now))
      val aimOnly = s.w.isEnemy(pet1, c)
      hit(s.w, b, pet2)
      val sibling = s.w.isEnemy(pet1, b)
      s.run(Grudge.Ms + 1000)
      val forgot = !s.w.isEnemy(pet1, b)
      assertTrue(!aimOnly, sibling, forgot)
    },
    test("主人「正打着谁」只认够得着的目标（#1484 审查）：朝空处挥刀报远处的人，宝宝不去打他；贴身出手才算") {
      val s   = sim()
      val a   = join(s.w, "甲", Cell(30, 30))
      val far = join(s.w, "远", Cell(45, 30))
      val near = join(s.w, "近", Cell(31, 30))
      val pet = put(s.w, "蛤蟆", Cell(30, 31))
      pet.adopt(a)
      a.followers += pet.id
      PlayerOps.handle(s.w, a, GameCmd.Attack(Dir.Left, Some(far.id)))
      val forged = s.w.isEnemy(pet, far)
      s.run(1500)
      PlayerOps.handle(s.w, a, GameCmd.Attack(Dir.Right, Some(near.id)))
      assertTrue(!forged, s.w.isEnemy(pet, near))
    },
    test("PK 值在线每 2 分钟降 1；存档带着 PK 值，旧存档没有这个字段算 0") {
      val s = sim()
      val a = join(s.w, "甲", Cell(30, 30))
      a.pkPoints = 201
      s.run(Pk.DecayMs + 100)
      val decayed = a.pkPoints == 200
      val saved   = s.w.leave(a.id).get
      val json    = saved.toJson.fromJson[Json].toOption.get
      val legacy  = json match
        case Json.Obj(fields) => Json.Obj(fields.filterNot(_._1 == "pkPoints")).toJson.fromJson[CharacterData]
        case _                => Left("不是对象")
      assertTrue(decayed, saved.pkPoints == 200, legacy.map(_.pkPoints) == Right(0))
    },
    test("死亡掉落表（#1573、#1578）：内置表普通图上凶手五类都是包裹每件 2%、身上每件 1%（用户 12-02 定不管被谁打死都掉，12-03 #1627 改 2%/1%）") {
      assertTrue(
        KillerKind.values.toList.map(DeathDrops.slainBy(MapId("0"), _)).distinct == List(DeathDrop(bagPerTenThousand = 200, wornPerTenThousand = 100)),
        List(500, 250, 5, 0).map(DeathDrop.percentText) == List("5", "2.5", "0.05", "0")
      )
    },
    test("被玩家、怪、守卫杀死、自己害死（#1474、#1573）：包裹每件约 2%、身上每件约 1% 掉在地上（#1627），红名白名一样") {
      val s   = sim()
      val k   = join(s.w, "凶手", Cell(2, 2))
      val mob = put(s.w, "鸡", Cell(2, 5))
      val g   = put(s.w, "卫士", Cell(2, 8))
      def item(name: String) = s.w.newItem(ItemName(name)).getOrElse(throw new AssertionError(name))
      // 四类凶手轮着来：玩家、怪、守卫、没有来源（人机在 BotSpec）
      val killers = Vector(Some(k.id), Some(mob.id), Some(g.id), None)
      val victims = (0 until 400).map { i =>
        val v = join(s.w, s"死$i", Cell(5 + i % 50, 10 + i / 50 * 3))
        v.pkPoints = if i / 4 % 2 == 0 then 300 else 0
        for i <- v.bag.indices do v.bag(i) = Some(item("金创药(中量)"))
        for i <- v.belt.indices do v.belt(i) = Some(item("金创药(中量)"))
        EquipSlot.values.foreach(slot => v.worn(slot) = item("木剑"))
        s.w.vitals.damage(v, 1_000_000, killers(i % killers.size))
        v
      }
      val bagSlots = victims.head.bag.length + victims.head.belt.length
      def bagLost(v: Player)  = (v.bag ++ v.belt).count(_.isEmpty)
      def wornLost(v: Player) = EquipSlot.values.length - v.worn.size
      val bagTotal  = victims.map(bagLost).sum
      val wornTotal = victims.map(wornLost).sum
      val byKiller  = victims.zipWithIndex.groupMap(_._2 % killers.size)(_._1).values.toList
      val (red, white) = victims.partition(_.pkPoints >= 300)
      val ground = s.w.groundItems.count { case GroundItem(_, _, Loot.Item(_), _, _) => true; case _ => false }
      assertTrue(
        victims.forall(_.dead), bagSlots == 46,
        bagTotal >= 300, bagTotal <= 440,  // 18400 件 × 2% = 368
        wornTotal >= 22, wornTotal <= 70,  // 4400 件 × 1% = 44
        byKiller.forall(_.map(bagLost).sum >= 60), // 每类 4600 件 × 2% = 92
        red.map(bagLost).sum > 0, white.map(bagLost).sum > 0,
        ground == bagTotal + wornTotal
      )
    },
    test("死亡掉落表按凶手类别查（#1573）：别的玩家和他的宝宝算「玩家」，野怪「怪」，守卫「守卫」，自己的宝宝和没有来源算「自己」") {
      // 只让一类掉（包裹、身上 100%），其余都不掉：看每种死法查的是哪一行
      def onlyKind(k: KillerKind): mir.tuning.Tables =
        val text = s"地图\t图名\t凶手\t包裹%\t身上%\n*\t\t*\t0\t0\n*\t\t${k.label}\t100\t100\n"
        mir.tuning.Tables.decode(mir.tuning.Builtin.files.updated(mir.tuning.DeathDropTable.File, text)).toOption.get
      /** 各种死法：名字 → 凶手类别、怎么死 */
      def deaths(s: Sim): List[(KillerKind, Player)] =
        val a   = join(s.w, "甲", Cell(30, 30))
        val pet = put(s.w, "蛤蟆", Cell(31, 31))
        pet.adopt(a)
        a.followers += pet.id
        val mob = put(s.w, "鸡", Cell(2, 5))
        val g   = put(s.w, "卫士", Cell(2, 8))
        val setups = List[(KillerKind, Option[ActorId])](
          KillerKind.Person -> Some(a.id), KillerKind.Person -> Some(pet.id), KillerKind.Monster -> Some(mob.id),
          KillerKind.Guard -> Some(g.id), KillerKind.Oneself -> None
        )
        def stuffed(v: Player) =
          v.bag(0) = s.w.newItem(ItemName("金创药(中量)"))
          v
        val byPlayer = setups.zipWithIndex.map { case ((kind, by), i) =>
          val v = stuffed(join(s.w, s"死$i", Cell(10 + i * 3, 20)))
          s.w.vitals.damage(v, 1_000_000, by)
          kind -> v
        }
        // 自己的宝宝打死主人
        val b    = stuffed(join(s.w, "乙", Cell(40, 40)))
        val own  = put(s.w, "蛤蟆", Cell(41, 41))
        own.adopt(b)
        b.followers += own.id
        s.w.vitals.damage(b, 1_000_000, Some(own.id))
        byPlayer :+ (KillerKind.Oneself -> b)
      def emptied(v: Player) = v.worn.isEmpty && (v.bag ++ v.belt).forall(_.isEmpty)
      def untouched(v: Player) = v.worn.nonEmpty && (v.bag ++ v.belt).exists(_.isDefined)
      val results = KillerKind.values.toList.filterNot(_ == KillerKind.Bot).map { k =>
        mir.tuning.Tuning.withTables(onlyKind(k)) {
          val s = sim()
          k -> deaths(s).map((kind, v) => (kind, v.dead, if kind == k then emptied(v) else untouched(v)))
        }
      }
      assertTrue(results.forall((_, rs) => rs.size == 6 && rs.forall((_, dead, ok) => dead && ok)))
    },
    test("守卫见了红名就砍，黄名不砍") {
      val s      = sim()
      val red    = join(s.w, "甲", Cell(33, 30))
      val yellow = join(s.w, "乙", Cell(30, 33))
      red.pkPoints = 200
      yellow.pkPoints = 150
      val g = put(s.w, "卫士", Cell(30, 30))
      s.run(5000)
      assertTrue(s.w.isEnemy(g, red), !s.w.isEnemy(g, yellow), red.hp < 100_000, yellow.hp == 100_000)
    },
    test("全体攻击模式下半月弯刀打怪时把旁边的玩家也砍到") {
      val s = sim()
      val a = join(s.w, "甲", Cell(30, 30))
      val b = join(s.w, "乙", Cell(31, 31))
      val m = put(s.w, "鸡", Cell(31, 30))
      a.skills += LearnedSkill(Skill.WideHit.id, 3, 0, None)
      a.wideHitOn = true
      a.mp = 1000
      a.stats = a.stats.copy(dc = mir.data.Span(50, 50), hit = 200)
      s.w.vitals.setMaxHp(m, 100_000) // 鸡不死：打死了会升级、重算属性，把上面改的准确冲掉
      Combat.attack(s.w, a, Dir.Right)
      assertTrue(m.hp < m.maxHp, b.hp < 100_000, a.brawler)
    },
    test("攻击模式（#1438）：全体都打（含队友、自己的宝宝）；和平只打怪；编组不打队友；善恶白名只打红名、红名只打白名") {
      val s    = sim(company = party("甲", "乙"))
      val a    = join(s.w, "甲", Cell(30, 30))
      val b    = join(s.w, "乙", Cell(31, 30)) // 队友
      val c    = join(s.w, "丙", Cell(29, 30))
      val d    = join(s.w, "丁", Cell(30, 31)) // 红名
      d.pkPoints = 200
      def pet(owner: Player, at: Cell) =
        val m = put(s.w, "蛤蟆", at)
        m.adopt(owner)
        owner.followers += m.id
        m
      val petA = pet(a, Cell(29, 29))
      val petB = pet(b, Cell(31, 29))
      val petC = pet(c, Cell(28, 30))
      val petD = pet(d, Cell(30, 32))
      val chick = put(s.w, "鸡", Cell(30, 29))
      def can(mode: AttackMode) =
        a.attackMode = mode
        List(b, petB, c, petC, d, petD, petA).map(s.w.canAttack(a, _)) :+ s.w.canAttack(a, chick)
      val all   = can(AttackMode.All)
      val peace = can(AttackMode.Peace)
      val group = can(AttackMode.Group)
      val good  = can(AttackMode.RedWhite)
      a.pkPoints = 200
      val evil  = can(AttackMode.RedWhite)
      //               队友   队友宝宝 丙     丙宝宝  红名丁 丁宝宝  自己宝宝 鸡
      assertTrue(
        all   == List(true,  true,  true,  true,  true,  true,  true,  true),
        peace == List(false, false, false, false, false, false, false, true),
        group == List(false, false, true,  true,  true,  true,  false, true),
        good  == List(false, false, false, false, true,  true,  false, true),
        evil  == List(true,  true,  true,  true,  false, false, false, true),
        s.w.allied(a, b), s.w.allied(petA, b)
      )
    },
    test("攻击模式管范围技能和宝宝（#1438）：编组模式半月不误伤队友、宝宝不咬队友；全体模式都伤得到；主人和平模式时宝宝不护主打人") {
      val s    = sim(company = party("甲", "乙"))
      val a    = join(s.w, "甲", Cell(30, 30))
      val b    = join(s.w, "乙", Cell(31, 31))
      val c    = join(s.w, "丙", Cell(40, 40)) // 离得远，半月砍不到
      val petA = put(s.w, "蛤蟆", Cell(29, 31))
      petA.adopt(a)
      a.followers += petA.id
      val petB = put(s.w, "蛤蟆", Cell(30, 31))
      petB.adopt(b)
      b.followers += petB.id
      val m = put(s.w, "鸡", Cell(31, 30))
      s.w.vitals.setMaxHp(m, 100_000)
      a.skills += LearnedSkill(Skill.WideHit.id, 3, 0, None)
      a.wideHitOn = true
      a.mp = 1000
      a.stats = a.stats.copy(dc = mir.data.Span(50, 50), hit = 200)
      a.attackMode = AttackMode.Group
      b.attackMode = AttackMode.Group
      val strikes = hit(s.w, a, b) == StrikeResult.Ignored && hit(s.w, petA, petB) == StrikeResult.Ignored
      Combat.attack(s.w, a, Dir.Right)
      val spared = b.hp == 100_000 && petB.hp == petB.maxHp && m.hp < m.maxHp && !a.brawler
      // 丙打了甲：编组模式宝宝照咬丙；队友乙打了甲，编组模式宝宝不咬乙，全体模式咬
      hit(s.w, c, a)
      val bitesC = s.w.isEnemy(petA, c)
      b.attackMode = AttackMode.All // 乙全体模式才打得到队友甲
      hit(s.w, b, a)
      val groupPet = bitesC && !s.w.isEnemy(petA, b)
      a.attackMode = AttackMode.All
      val allPet = s.w.isEnemy(petA, b) && !s.w.isEnemy(petA, a)
      a.attackMode = AttackMode.Peace
      val peacePet = !s.w.isEnemy(petA, b)
      a.attackMode = AttackMode.All
      a.busyUntil = s.w.now
      val before = (b.hp, petB.hp)
      Combat.attack(s.w, a, Dir.Right)
      assertTrue(strikes, spared, groupPet, allPet, peacePet, b.hp < before._1, petB.hp < before._2)
    },
    test("Ctrl+H 按 全体→和平→编组→行会→善恶→全体 循环、提示原版文案；存档带着，旧存档和新角色是和平（#1438、#1603）") {
      val s = sim()
      val a = join(s.w, "甲", Cell(30, 30))
      s.w.flush(): Unit
      val seen = (1 to 5).toList.map { _ =>
        s.w.handle(a.id, GameCmd.CycleAttackMode)
        val msgs = s.w.flush().messages.getOrElse(a.id, Vector.empty)
        (a.attackMode, msgs.collect { case ServerMsg.Notice(t, _) => t }, msgs.collect { case ServerMsg.AttackMode(m) => m })
      }
      val saved  = s.w.leave(a.id).get
      val json   = saved.toJson.fromJson[Json].toOption.get
      val legacy = json match
        case Json.Obj(fields) => Json.Obj(fields.filterNot(_._1 == "attackMode")).toJson.fromJson[CharacterData]
        case _                => Left("不是对象")
      val fresh = CharacterData.newbie(catalog, "乙", Job.Warrior, Sex.Male, UidSource.counter(1))
      assertTrue(
        seen.map(_._1) == List(AttackMode.Peace, AttackMode.Group, AttackMode.Guild, AttackMode.RedWhite, AttackMode.All),
        seen.map(_._2) == List(List("[攻击模式: 和平攻击]"), List("[攻击模式: 编组攻击]"), List("[攻击模式: 行会攻击]"), List("[攻击模式: 善恶攻击]"), List("[攻击模式: 全体攻击]")),
        seen.map(_._3) == seen.map(x => List(x._1)),
        saved.attackMode == AttackMode.All, legacy.map(_.attackMode) == Right(AttackMode.Peace), fresh.attackMode == AttackMode.Peace
      )
    },
    test("刚进图、传送的 3 秒内不能打人也不挨人打") {
      val s = sim()
      val a = join(s.w, "甲", Cell(30, 30))
      val b = join(s.w, "乙", Cell(31, 30))
      s.run(1000)
      b.arrivedAt = s.w.now
      val fresh = !s.w.canAttack(a, b) && !s.w.canAttack(b, a)
      s.run(Pk.ArrivalGraceMs)
      assertTrue(fresh, s.w.canAttack(a, b), s.w.canAttack(b, a))
    },
    test("城里的店铺房屋（带 FIGHT、不是竞技场）整张算安全区（#1230，#1544 起写在地图表）；数据表里只有竞技场还能打") {
      val s = sim(shop)
      val a = join(s.w, "甲", Cell(30, 30))
      val b = join(s.w, "乙", Cell(31, 30))
      s.run(Pk.ArrivalGraceMs + 100)
      val fightMaps = catalog.data.maps.filter(_.has(MapFlag.Fight))
      val whole     = (m: MapDef) => mir.tuning.Tables.builtin.maps.safeArea(m.id).contains(mir.tuning.SafeArea.Whole)
      assertTrue(
        !s.w.canAttack(a, b), hit(s.w, a, b) == StrikeResult.Ignored, b.hp == b.maxHp,
        fightMaps.size == 78, fightMaps.filterNot(whole).map(_.id) == List(MapId("0137")),
        !catalog.data.maps.filterNot(_.has(MapFlag.Fight)).exists(whole)
      )
    },
    test("玩家死了报一条 PlayerSlain 给服务端记日志（#1338）：谁、几级、哪格、被谁杀、PK 怎么算、死了掉了什么") {
      val s   = sim()
      val a   = join(s.w, "甲", Cell(30, 30))
      val b   = join(s.w, "乙", Cell(31, 30))
      s.w.flush(): Unit
      def slain() = s.w.flush().chronicle.collect { case e: Chronicle.PlayerSlain => e }
      kill(s.w, a, b)
      val murder = slain()
      val c   = join(s.w, "丙", Cell(40, 40))
      c.pkPoints = 250
      s.w.vitals.damage(c, 1_000_000, None)
      val red = slain()
      val d   = join(s.w, "丁", Cell(20, 20))
      val pet = put(s.w, "蛤蟆", Cell(21, 20))
      pet.adopt(a)
      a.followers += pet.id
      hit(s.w, d, a)                          // 丁先打主人，宝宝才去打他
      d.statuses.remove(StatusKind.Brawler)   // 丁不算灰名，宝宝杀他算谋杀
      kill(s.w, pet, d)
      val byPet = slain()
      val e   = join(s.w, "戊", Cell(50, 50))
      val mob = put(s.w, "鸡", Cell(51, 50))
      kill(s.w, mob, e)
      val byMob = slain()
      assertTrue(
        murder.map(_.copy(lost = Vector.empty)) == Vector(Chronicle.PlayerSlain("乙", b.level, Cell(31, 30), Slayer.Human("甲"), DeathVerdict.Murder, 0, Vector.empty)),
        red.map(r => (r.victim, r.by, r.verdict, r.pkPoints)) == Vector(("丙", Slayer.Unknown, DeathVerdict.Ordinary, 250)),
        byPet.map(r => (r.by, r.verdict)) == Vector((Slayer.Pet(MonsterName("蛤蟆"), Some("甲")), DeathVerdict.Murder)),
        byMob.map(r => (r.victim, r.at, r.by, r.verdict)) == Vector(("戊", Cell(50, 50), Slayer.Mob(MonsterName("鸡")), DeathVerdict.Ordinary))
      )
    },
    test("玩家死了告诉本人死在哪、被谁杀、掉了什么（没掉也说），死着时存档带上这次经过、活着不带（#1915）") {
      // 被怪杀身上全掉、包裹不掉，别的死法都不掉
      val text   = "地图\t图名\t凶手\t包裹%\t身上%\n*\t\t*\t0\t0\n*\t\t怪\t0\t100\n"
      val tables = mir.tuning.Tables.decode(mir.tuning.Builtin.files.updated(mir.tuning.DeathDropTable.File, text)).toOption.get
      mir.tuning.Tuning.withTables(tables) {
        val s = sim()
        def victim(name: String, at: Cell): Player =
          val v = join(s.w, name, at)
          v.worn.clear()
          v.worn(EquipSlot.Weapon) = s.w.newItem(ItemName("木剑")).get
          v
        def notes(v: Player, by: Option[ActorId]): Vector[String] =
          s.w.flush(): Unit
          s.w.vitals.damage(v, 1_000_000, by)
          s.notices().getOrElse(v.id, Vector.empty)
        val a   = victim("甲", Cell(50, 50))
        val mob = put(s.w, "鸡", Cell(51, 50))
        val byMob = notes(a, Some(mob.id))
        val saved = s.w.snapshot(a.id).flatMap(_.death)
        val b     = victim("乙", Cell(20, 20))
        val byNone = notes(b, None)
        val c   = victim("丙", Cell(40, 40))
        val own = put(s.w, "蛤蟆", Cell(41, 40))
        own.adopt(c)
        c.followers += own.id
        val byOwn = notes(c, Some(own.id))
        // 复活后（活着）存档不带
        b.dead = false
        b.hp = 1
        val alive = s.w.snapshot(b.id).map(_.death)
        assertTrue(
          byMob == Vector("你在 T (50,50) 被 鸡 杀死，掉了：木剑。点「回城复活」回到城里。"),
          saved == Some(DeathNote(Place(MapId("T"), Cell(50, 50)), Some("鸡"), List("木剑"))),
          byNone == Vector("你在 T (20,20) 死了，没掉东西。点「回城复活」回到城里。"),
          byOwn.headOption == Some("你在 T (40,40) 被 你的宝宝 蛤蟆 杀死，没掉东西。点「回城复活」回到城里。"), // 接着是宝宝跟着主人死了那句
          alive == Some(None)
        )
      }
    },
    test("宝宝死了告诉主人被谁打死的，并报一条 PetSlain 给服务端记日志（#1400）") {
      val s = sim()
      val a = join(s.w, "甲", Cell(30, 30))
      val b = join(s.w, "乙", Cell(40, 40))
      def tame(name: String, at: Cell) =
        val m = put(s.w, name, at)
        m.adopt(a)
        m.petLevel = 2
        a.followers += m.id
        m
      val p1  = tame("蛤蟆", Cell(31, 30))
      val p2  = tame("蛤蟆", Cell(32, 30))
      val p3  = tame("鸡", Cell(33, 30))
      val p4  = tame("鸡", Cell(34, 30))
      val mob = put(s.w, "鸡", Cell(31, 31))
      s.w.flush(): Unit
      def die(pet: Monster, by: Option[Actor]) =
        s.w.vitals.damage(pet, 1_000_000, by.map(_.id))
        val out = s.w.flush()
        (out.messages.getOrElse(a.id, Vector.empty).collect { case ServerMsg.Notice(t, _) => t }, out.chronicle.collect { case e: Chronicle.PetSlain => e })
      val (byMob, logMob) = die(p1, Some(mob))
      val (byMate, _)     = die(p2, Some(p3))
      val (byOther, _)    = die(p3, Some(b))
      val (bySelf, _)     = die(p4, Some(a))
      assertTrue(
        byMob == Vector("你的宝宝 蛤蟆 被 鸡 打死了"),
        logMob == Vector(Chronicle.PetSlain("甲", MonsterName("蛤蟆"), 2, Cell(31, 30), Slayer.Mob(MonsterName("鸡")))),
        byMate == Vector("你的宝宝 蛤蟆 被 你的另一只宝宝 鸡 打死了"),
        byOther == Vector("你的宝宝 鸡 被 玩家 乙 打死了"),
        bySelf == Vector("你的宝宝 鸡 被 你自己 打死了"),
        a.followers.isEmpty
      )
    },
    test("竞技地图里打人杀人都不算：不变灰、不涨 PK 值，被人杀了也不掉东西") {
      val s = sim(arena)
      val a = join(s.w, "甲", Cell(30, 30))
      val b = join(s.w, "乙", Cell(31, 30))
      val c = join(s.w, "丙", Cell(29, 30))
      c.pkPoints = 300
      hit(s.w, a, b)
      kill(s.w, a, b)
      s.w.vitals.damage(c, 1_000_000, None)
      assertTrue(b.dead, !a.brawler, a.pkPoints == 0, c.dead, (c.bag ++ c.belt).flatten.nonEmpty)
    }
  )
