package mir.world

import mir.core.*
import mir.data.*
import mir.model.*
import mir.protocol.*
import mir.rules.{ManorRules, Rng}
import mir.terrain.Terrain
import mir.testkit.TestFiles
import mir.tuning.{Builtin, Tables, Tuning}
import zio.test.*

/**
 * 火龙神殿（#1759，用户 12-08 定照官服 1.90 做）：火龙将军收门票（manor.tsv 的「火龙神殿」列，和卧龙山庄同一套）、
 * 龙魂换龙炎之刃（barter.tsv）、火龙神（全屏火雷 + 红毒，毒不了、不吃麻痹）、火龙守护兽（远程魔法只打一个）、恶魔蝙蝠（防御魔防极高，只有不扣防的打得动）。
 */
object FireDragonSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  private val town   = MapId("3")
  private val temple = MapId("D2083")

  private def open(id: MapId, seed: Long = 1): World =
    val md = catalog.map(id).get
    World(catalog, md, Terrain.open(md.width, md.height), Rng.seeded(seed), UidSource.counter(1_000_000), Millis(0))

  private def join(w: World, name: String, at: Cell, level: Int = 55, account: Option[String] = None): Player =
    val d = CharacterData.newbie(catalog, name, Job.Warrior, Sex.Male, UidSource.counter(name.hashCode.abs.toLong * 1000))
    val p = w.player(w.join(d.copy(place = Place(w.mapId, at), level = level), Carried(), account)).get
    p.stats = p.stats.copy(maxHp = 10_000_000)
    p.hp = 10_000_000
    p.arrivedAt = Millis(-mir.rules.Pk.ArrivalGraceMs)
    p

  private def put(w: World, name: String, at: Cell): Monster =
    w.spawner.spawnMonster(catalog.monster(MonsterName(name)).getOrElse(throw new AssertionError(name)), None, at, 0).get

  /** 推进 ms 毫秒，返回这期间挨过打（收到伤害飘字）的对象 */
  private def run(w: World, ms: Long, step: Long = 50): Set[ActorId] = (0L until ms by step).foldLeft(Set.empty[ActorId]) { (hit, _) =>
    w.tick(w.now + step)
    hit ++ w.flush().messages.values.flatten.collect { case ServerMsg.Damage(id, n, _) if n > 0 => id }
  }

  private def general(w: World): Npc = w.actorsNow.collectFirst { case n: Npc if n.defn.name == "火龙将军" => n }.get

  private def refusals(w: World, p: Player): Vector[String] =
    w.flush().messages.getOrElse(p.id, Vector.empty).collect { case ServerMsg.Refused(why, _) => why }

  /**
   * 内置表去掉神殿的刷怪点（测试自己放怪，免得开图刷出来的蝙蝠、火龙神搅局），monster-ai.tsv 再改几个键（如红毒必中）。
   * 神殿的爆率行随刷怪点一起去掉（爆率表要和刷怪表对得上）。
   */
  private def tables(ai: (String, String)*): Tables = tablesWith(None, ai*)

  /** 同 tables，另把火龙神的「出招」格换成 strike（分开测两种出手） */
  private def tablesWith(strike: Option[String], ai: (String, String)*): Tables =
    val text = ai.foldLeft(Builtin.files("monster-ai.tsv")) { case (t, (k, v)) =>
      t.split("\n").map(l => if l.startsWith(s"$k\t") then (k :: v :: l.split("\t").toList.drop(2)).mkString("\t") else l).mkString("\n")
    }
    def drop(f: String) = Builtin.files(f).split("\n", -1).filterNot(l => l.startsWith("D2083\t") || l.contains("\tD2083\t")).mkString("\n")
    val mons = strike.fold(Builtin.files("monsters.tsv"))(s =>
      Builtin.files("monsters.tsv").split("\n", -1).map(l => if l.startsWith("火龙神\t") then l.replace("\t范围 13 红毒 偶尔3/10 远程魔法 13 溅2 威力120%\t", s"\t$s\t") else l).mkString("\n"))
    val files = Builtin.files.updated("monster-ai.tsv", text).updated("spawns.tsv", drop("spawns.tsv")).updated("drops.tsv", drop("drops.tsv"))
      .updated("monsters.tsv", mons)
    Tables.decode(files).fold(e => throw new AssertionError(e.mkString("；")), identity)

  /** 神殿里没有刷怪点的表 */
  private lazy val quiet = tables()

  def spec = suite("火龙神殿（#1759）")(
    test("游戏数据和表：神殿图、盟重火龙将军、门票一列、怪的出招和免疫、图库") {
      val venue = ManorRules.venues.find(_.name == "火龙神殿").get
      val dragon = catalog.monster(MonsterName("火龙神")).get
      val statue = catalog.monster(MonsterName("火龙守护兽")).get
      assertTrue(
        Tables.check(Tables.builtin, catalog).isEmpty,
        catalog.map(temple).exists(_.width == 200),
        catalog.merchants.exists(m => m.name == "火龙将军" && m.map == town && m.service == MerchantService.Manor),
        venue.npc == "火龙将军", venue.map == temple, ManorRules.venueOf("卧龙笔记").map(_.name).contains("卧龙山庄"),
        ManorRules.venueOn(temple).map(_.name).contains("火龙神殿"),
        dragon.behavior.strike == Strike.Mix(Strike.Area(13, Some(Venom.Red), None), Strike.Bolt(13, None, 2, 1.2), 3, 10),
        dragon.wards == Set(Ward.Poison, Ward.Paralysis), statue.wards.isEmpty,
        statue.behavior.strike == Strike.Bolt(10, Behavior.Marks.get("龙火"), 0, 1.0),
        dragon.lib == "dragon", statue.lib == "dragon", dragon.offset == 0, statue.offset == 300,
        catalog.monster(MonsterName("火龙守护兽1")).exists(m => m.offset == 320 && m.display == MonsterName("火龙守护兽")),
        MonsterLook.of(dragon).fixedDir, catalog.actions(dragon).exists(t => t.attack == ActionInfo(40, 20, 0, 150, 0)),
        catalog.actions(statue).exists(_.stand.frames == 1), MonsterLook.of(statue).attackFx.map(_.base).contains(310),
        catalog.monster(MonsterName("火龙守护兽1")).flatMap(m => MonsterLook.of(m).attackFx).map(_.base).contains(330)
      )
    },
    test("火龙将军：够等级、交门票传到神殿入口；卧龙笔记照旧进卧龙山庄") {
      val w   = open(town)
      val npc = general(w)
      val venue = ManorRules.venueOn(temple).get
      val low = join(w, "小号", npc.cell.step(Dir.Left), level = venue.minLevel - 1)
      low.gold = venue.fee
      w.handle(low.id, GameCmd.EnterManor(npc.id))
      val r1 = refusals(w, low)
      val me = join(w, "我", npc.cell.step(Dir.Down))
      me.gold = Gold(venue.fee.value + 5)
      w.handle(me.id, GameCmd.EnterManor(npc.id))
      val out = w.flush()
      assertTrue(
        r1.exists(_.contains(s"${venue.minLevel} 级才能进火龙神殿")),
        out.departures.exists(d => d.player == me.id && d.to == Place(temple, venue.entry)), me.gold == Gold(5)
      )
    },
    test("龙魂换龙炎之刃：7 颗换一把，6 颗不收；龙魂叠成一格，换时按叠里的个数扣（#2011）") {
      val w   = open(town)
      val npc = general(w)
      val p   = join(w, "攒魂的", npc.cell.step(Dir.Down))
      val soul = catalog.item(ItemName("龙魂")).get
      def give(n: Int): Unit = (1 to n).foreach(_ => PlayerOps.addToBag(w, p, ItemInstance.fresh(w.newUid(), soul)): Unit) // 一颗一颗捡
      def held(n: String) = p.bag.toVector.flatten.filter(_.name == ItemName(n)).map(_.count).sum
      def cells(n: String) = p.bag.toVector.flatten.count(_.name == ItemName(n))
      give(6)
      val piled = cells("龙魂")
      w.handle(p.id, GameCmd.Barter(npc.id, ItemName("龙魂"), ItemName("龙炎之刃")))
      val r1 = refusals(w, p)
      give(3)
      w.handle(p.id, GameCmd.Barter(npc.id, ItemName("龙魂"), ItemName("龙炎之刃")))
      val r2 = refusals(w, p)
      w.handle(p.id, GameCmd.Barter(npc.id, ItemName("龙魂"), ItemName("炎龙刃")))
      val r3 = refusals(w, p)
      assertTrue(
        piled == 1, r1.exists(_.contains("只有 6 个")), r2.isEmpty, held("龙魂") == 2, cells("龙魂") == 1, held("龙炎之刃") == 1,
        r3.exists(_.contains("换不了"))
      )
    },
    test("包裹满了、交出去的龙魂腾得出格子就照换（#1775）") {
      val w    = open(town)
      val npc  = general(w)
      val p    = join(w, "包满的", npc.cell.step(Dir.Down))
      val soul = catalog.item(ItemName("龙魂")).get
      val junk = catalog.item(ItemName("木剑")).get
      (1 to 7).foreach(_ => PlayerOps.addToBag(w, p, ItemInstance.fresh(w.newUid(), soul)): Unit)
      while PlayerOps.addToBag(w, p, ItemInstance.fresh(w.newUid(), junk)) do ()
      w.flush(): Unit
      w.handle(p.id, GameCmd.Barter(npc.id, ItemName("龙魂"), ItemName("龙炎之刃")))
      val r = refusals(w, p)
      assertTrue(r.isEmpty, p.bag.toVector.flatten.exists(_.name == ItemName("龙炎之刃")), !p.bag.toVector.flatten.exists(_.name == ItemName("龙魂")))
    },
    test("施毒术对火龙神：回「毒不了」，不扣药粉、不耗蓝；人机/自动施毒不挑它（#1775）") { Tuning.withTables(quiet) {
      val w      = open(temple)
      val dragon = put(w, "火龙神", Cell(82, 44))
      val bat    = put(w, "恶魔蝙蝠", Cell(78, 48))
      val d      = CharacterData.newbie(catalog, "道士", Job.Taoist, Sex.Male, UidSource.counter(424242))
      val p      = w.player(w.join(d.copy(place = Place(w.mapId, Cell(80, 46)), level = 50))).get
      p.arrivedAt = Millis(-mir.rules.Pk.ArrivalGraceMs)
      p.skills += LearnedSkill(Skill.Poisoning.id, Skill.MaxLevel, 0, None)
      p.mp = 500
      val powder = catalog.item(ItemName("灰色药粉(少量)")).get
      p.worn(EquipSlot.BraceletL) = mir.rules.Charges.fresh(w.newUid(), powder)
      val charges0 = p.worn(EquipSlot.BraceletL).count
      w.flush(): Unit
      w.handle(p.id, GameCmd.Cast(Skill.Poisoning.id, Some(dragon.id), dragon.cell))
      val r = refusals(w, p)
      assertTrue(
        r.exists(_.contains("毒不了")), p.mp == 500, p.worn(EquipSlot.BraceletL).count == charges0,
        !mir.world.skills.Amulets.canAddPoison(w, p, dragon), mir.world.skills.Amulets.canAddPoison(w, p, bat)
      )
    } },
    test("火龙神毒不了、不吃麻痹；别的怪照旧") { Tuning.withTables(quiet) {
      val w      = open(temple)
      val dragon = put(w, "火龙神", Cell(82, 44))
      val bat    = put(w, "恶魔蝙蝠", Cell(50, 78))
      val p      = join(w, "道士", Cell(60, 60))
      assertTrue(
        !w.conditions.poison(dragon, PoisonKind.Green, 10_000, 5, p.id), !w.conditions.poison(dragon, PoisonKind.Red, 10_000, 5, p.id),
        !w.conditions.paralyze(dragon, 5_000), !dragon.statuses.has(StatusKind.Paralyzed),
        w.conditions.poison(bat, PoisonKind.Green, 10_000, 5, p.id), w.conditions.paralyze(bat, 5_000)
      )
    } },
    test("火龙神喷火球：打最近的人和他身边 2 格的人，远一点的不挨；转身成喷火的姿势") {
      Tuning.withTables(tablesWith(Some("远程魔法 16 溅2 威力120%"))) {
        val w      = open(temple)
        val dragon = put(w, "火龙神", Cell(82, 44))
        val a      = join(w, "甲", Cell(80, 50))
        val n      = join(w, "挨着的", Cell(81, 51))
        val b      = join(w, "乙", Cell(75, 55))
        val (hit, poses) = (0 until 120).foldLeft((Set.empty[ActorId], Set.empty[(ActKind, Dir)])) { case ((h, ps), _) =>
          w.tick(w.now + 50)
          (h ++ w.flush().messages.values.flatten.collect { case ServerMsg.Damage(id, d, _) if d > 0 => id }, ps + (dragon.action.kind -> dragon.dir))
        }
        assertTrue(hit(a.id), hit(n.id), !hit(b.id), poses.contains(ActKind.Spell -> Dir.UpRight))
      }
    },
    test("火龙神全屏：16 格内的人都挨火、上红毒；火龙守护兽只打一个") {
      Tuning.withTables(tablesWith(Some("范围 16 红毒"), "areaRedPoisonOdds" -> "1")) {
        val w      = open(temple)
        val dragon = put(w, "火龙神", Cell(82, 44))
        val a      = join(w, "甲", Cell(80, 50))
        val b      = join(w, "乙", Cell(75, 55))
        val far    = join(w, "远处的", Cell(50, 80))
        val hitByDragon = run(w, 6_000)
        def red(p: Player) = p.statuses.find { case s: Status.Poisoned if s.poison == PoisonKind.Red => s }.isDefined
        val w2     = open(temple)
        val statue = put(w2, "火龙守护兽", Cell(61, 56))
        val x      = join(w2, "丙", Cell(63, 60))
        val y      = join(w2, "丁", Cell(64, 60))
        val hitByStatue = run(w2, 8_000)
        assertTrue(
          hitByDragon(a.id), hitByDragon(b.id), red(a), red(b), !hitByDragon(far.id), !red(far), dragon.target.isDefined,
          List(x, y).count(p => hitByStatue(p.id)) == 1
        )
      }
    },
    test("恶魔蝙蝠：扣防御、扣魔防的打不动，刺杀隔一格那下（不扣防）打得动") { Tuning.withTables(quiet) {
      val w   = open(temple)
      val bat = put(w, "恶魔蝙蝠", Cell(50, 78))
      val p   = join(w, "战士", Cell(52, 78))
      val hp0 = bat.hp
      w.vitals.strike(Some(p), bat, Blow(Defence.Armor, 300)): Unit
      w.vitals.strike(Some(p), bat, Blow(Defence.MagicArmor, 300)): Unit
      val after = bat.hp
      w.vitals.strike(Some(p), bat, Blow(Defence.Pierce, 60)): Unit
      assertTrue(after == hp0, bat.hp == hp0 - 60)
    } }
  )
