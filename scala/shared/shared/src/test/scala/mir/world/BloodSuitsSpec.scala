package mir.world

import mir.core.*
import mir.data.*
import mir.model.*
import mir.rules.{BloodSuits, EquipPowers, Rng}
import mir.terrain.Terrain
import mir.testkit.TestFiles
import zio.test.*

/**
 * 魔血套、虹魔套（#2091，原版 ObjBase.pas RecalcAbilitys / AttackSuccess）：
 * 魔血每件挪 25 点魔法上限到血上限、三件齐再挪 50（不超过魔法上限 − 1）；虹魔每件近身吸血 5%（不足 2 点不回）、三件齐准确 +2。
 */
object BloodSuitsSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  private val testMap = MapDef(MapId("T"), "T", "测试", Set.empty, 40, 40)

  private val ManaSuit = List("魔血项链", "魔血戒指", "魔血手镯")
  private val SuckSuit = List("虹魔项链", "虹魔戒指", "虹魔手镯")
  /** 装备位：项链、左戒指、左手镯；多戴的放右戒指、右手镯 */
  private val Slots = List(EquipSlot.Necklace, EquipSlot.RingL, EquipSlot.BraceletL)

  private def world(seed: Long = 3): World =
    World(catalog, testMap, Terrain.open(40, 40), Rng.seeded(seed), UidSource.counter(1_000_000), Millis(0))

  private def player(w: World, job: Job, level: Int): Player =
    val d = CharacterData.newbie(catalog, "甲", job, Sex.Male, UidSource.counter(1000))
    val p = w.player(w.join(d.copy(place = Place(w.mapId, Cell(20, 20)), level = level))).get
    p.worn.clear()
    w.vitals.recalc(p)
    p

  private var uid = 100L
  private def item(name: String, dura: Int = 4000): ItemInstance =
    uid += 1
    ItemInstance(ItemUid(uid), ItemName(name), dura, 4000)

  /** 戴上 (装备位, 物品名, 持久) 后的属性 */
  private def wearing(w: World, p: Player, gear: List[(EquipSlot, String, Int)]): mir.rules.Stats =
    p.worn.clear()
    gear.foreach((s, n, dura) => p.worn(s) = item(n, dura))
    w.vitals.recalc(p)
    p.stats

  private def full(names: List[String]): List[(EquipSlot, String, Int)] = Slots.zip(names).map((s, n) => (s, n, 4000))

  /** 战士在 (20,20) 朝右砍一刀钉住的 100 万血半兽人，戴着 gear；返回 (打掉的血, 自己回了的血) */
  private def swing(gear: List[(EquipSlot, String, Int)]): (Int, Int) =
    val w = world()
    val p = player(w, Job.Warrior, 40)
    gear.foreach((s, n, dura) => p.worn(s) = item(n, dura))
    w.vitals.recalc(p)
    p.stats = p.stats.copy(dc = Span(200, 200), hit = 1000, maxHp = 100_000)
    p.hp = 50_000
    p.lastRegen = Millis(Long.MaxValue / 2)
    p.bag.indices.foreach(p.bag(_) = None)
    p.belt.indices.foreach(p.belt(_) = None)
    val m = w.spawner.spawnMonster(catalog.monster(MonsterName("半兽人")).get, None, Cell(21, 20), 0).get
    m.statuses.put(Status.Seized, Millis(Long.MaxValue / 2))
    m.maxHpNow = 1_000_000
    m.hp = 1_000_000
    Combat.attack(w, p, Dir.Right): Unit
    (1_000_000 - m.hp, p.hp - 50_000)

  def spec = suite("魔血套、虹魔套（#2091）")(
    test("物品表里三件魔血带「魔血」、三件虹魔带「虹魔」本领，数照原版") {
      assertTrue(
        ManaSuit.forall(n => catalog.item(ItemName(n)).exists(EquipPowers.of(_)(EquipPower.ManaToHealth))),
        SuckSuit.forall(n => catalog.item(ItemName(n)).exists(EquipPowers.of(_)(EquipPower.SuckHealth))),
        BloodSuits.manaPiece == 25, BloodSuits.manaSet == 50,
        BloodSuits.suckPct == 5, BloodSuits.suckMin == 2, BloodSuits.suckSetHit == 2
      )
    },
    test("魔血：一件挪 25，三件齐挪 125，两戒两镯加项链挪 175；持久用完的不算、也凑不成套") {
      val w = world()
      val p = player(w, Job.Wizard, 40)
      val bare = wearing(w, p, Nil)
      def moved(gear: List[(EquipSlot, String, Int)]) =
        val s = wearing(w, p, gear)
        (s.maxHp - bare.maxHp, bare.maxMp - s.maxMp)
      val five = full(ManaSuit) ++ List((EquipSlot.RingR, "魔血戒指", 4000), (EquipSlot.BraceletR, "魔血手镯", 4000))
      assertTrue(
        bare.maxMp > 200,
        moved(List((EquipSlot.RingL, "魔血戒指", 4000))) == (25, 25),
        moved(List((EquipSlot.BraceletL, "魔血手镯", 4000))) == (25, 25),
        moved(full(ManaSuit)) == (125, 125),
        moved(five) == (175, 175),
        moved(full(ManaSuit).updated(2, (EquipSlot.BraceletL, "魔血手镯", 0))) == (50, 50)
      )
    },
    test("魔血：魔法上限不够挪时只挪到剩 1 点") {
      val w = world()
      val p = player(w, Job.Warrior, 1)
      val bare = wearing(w, p, Nil)
      val s = wearing(w, p, full(ManaSuit))
      assertTrue(bare.maxMp < 125, s.maxMp == 1, s.maxHp == bare.maxHp + bare.maxMp - 1)
    },
    test("虹魔：三件齐准确 +2，两件不加；魔血不加准确") {
      val w = world()
      val p = player(w, Job.Warrior, 40)
      val bare = wearing(w, p, Nil).hit
      assertTrue(
        wearing(w, p, full(SuckSuit)).hit == bare + 2,
        wearing(w, p, full(SuckSuit).take(2)).hit == bare,
        wearing(w, p, full(ManaSuit)).hit == bare
      )
    },
    test("虹魔吸血：伤害 × 合计%，取整，不足 2 点不回") {
      assertTrue(
        BloodSuits.suck(100, 15) == 15, BloodSuits.suck(14, 15) == 2, BloodSuits.suck(13, 15) == 0,
        BloodSuits.suck(1000, 0) == 0
      )
    },
    test("虹魔：近身砍中按打掉的血回血，不戴不回") {
      val (dmg, healed) = swing(full(SuckSuit))
      val (dmg0, healed0) = swing(Nil)
      assertTrue(dmg > 100, healed == dmg * 15 / 100, dmg0 > 0, healed0 == 0)
    },
    test("虹魔吸血按过了魔法盾后的数：盾挡掉的不算，红毒加深的不算，刺杀隔格不进盾照全数（#2088 审查，原版 AttackSuccess 的 nPower）") {
      val w = world()
      val t = player(w, Job.Wizard, 40)
      def hit(blow: Blow) =
        t.stats = t.stats.copy(ac = Span(0, 0), maxHp = 100_000)
        t.hp = 100_000
        w.vitals.strike(None, t, blow)
      val bare = hit(Blow(Defence.Armor, 300))
      w.conditions.addStatus(t, Status.Shielded(0), 60_000) // 0 级：挡 40%，共 200
      val shielded = hit(Blow(Defence.Armor, 300))
      val pierced  = hit(Blow(Defence.Pierce, 300))
      t.statuses.remove(StatusKind.Shield)
      w.conditions.addStatus(t, Status.Poisoned(PoisonKind.Red, 20, Millis(Long.MaxValue / 2), None), 60_000)
      val poisoned = hit(Blow(Defence.Armor, 300))
      w.conditions.addStatus(t, Status.Shielded(0), 60_000) // 红毒 + 魔法盾同在：过盾后按比例去掉红毒那部分（#2104）
      val both = hit(Blow(Defence.Armor, 300))
      assertTrue(
        both == StrikeResult.Wounded(300, 180),
        bare == StrikeResult.Wounded(300, 300),
        shielded == StrikeResult.Wounded(300, 180),
        pierced == StrikeResult.Wounded(300, 300),
        poisoned == StrikeResult.Wounded(300, 300)
      )
    }
  )
