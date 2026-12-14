package mir.world

import mir.core.*
import mir.data.*
import mir.model.*
import mir.protocol.*
import mir.rules.{AutoRules, Pk, Rng, SkillCost, SpellRules}
import mir.terrain.Terrain
import mir.testkit.TestFiles
import mir.tuning.Percent
import zio.test.*

/** 官服新技能·道士（#1766）：气功波、无极真气、噬血术，照 GxxM2 服务端（MagPushArround、AbilityUp、MagAbsorbBlood）。 */
object TaoistNewSkillsSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  private val testMap = MapDef(MapId("T"), "T", "测试", Set.empty, 60, 60)

  private final class Sim(val w: World):
    var effects = Vector.empty[(String, Int)]
    var sounds  = Vector.empty[Int]
    var notices = Vector.empty[String]
    var me: Option[ActorId] = None
    def flush(): Unit =
      val out = w.flush()
      me.foreach { id =>
        val got = out.messages.getOrElse(id, Vector.empty)
        effects ++= got.collect { case ServerMsg.Effect(e) => (e.lib, e.start) }
        sounds ++= got.collect { case ServerMsg.Sound(n, _) => n }
        notices ++= got.collect { case ServerMsg.Notice(t, _) => t; case ServerMsg.Refused(t, _) => t }
      }
    def run(ms: Int): Unit = (0 until ms by 50).foreach { _ =>
      w.tick(w.now + 50)
      flush()
    }
    def cast(p: Player, skill: Skill, target: Option[Actor], cell: Cell = Cell(30, 30)): Unit =
      w.handle(p.id, GameCmd.Cast(skill.id, target.map(_.id), target.fold(cell)(_.cell)))
      flush()

  private def sim(seed: Long = 1): Sim =
    Sim(World(catalog, testMap, Terrain.open(testMap.width, testMap.height), Rng.seeded(seed), UidSource.counter(1_000_000), Millis(0), Company.Alone))

  /** 按次叠的护身符（数量就是剩余次数） */
  private def charges(uid: Long, n: Int): ItemInstance =
    ItemInstance(ItemUid(uid), ItemName("护身符"), mir.rules.Durability.PerUse, mir.rules.Durability.PerUse, count = n)

  /** 学会这些技能（3 级）的道士；属性是真算出来的（无极真气放了会重算属性，不能手改道术） */
  private def taoist(s: Sim, skills: List[Skill], at: Cell = Cell(30, 30), level: Int = 50, charm: Boolean = false, name: String = "甲"): Player =
    val d  = CharacterData.newbie(catalog, name, Job.Taoist, Sex.Male, UidSource.counter(name.hashCode.abs.toLong * 1000))
    val id = s.w.join(d.copy(place = Place(s.w.mapId, at), level = level))
    val p  = s.w.player(id).get
    p.skills ++= skills.map(k => LearnedSkill(k.id, Skill.MaxLevel, 0, None))
    if charm then p.worn(EquipSlot.BraceletL) = charges(77L, 1000)
    p.worn(EquipSlot.Weapon) = ItemInstance(ItemUid(78L), ItemName("龙纹剑"), 22000, 22000) // 有道术
    s.w.vitals.recalc(p)
    p.mp = p.stats.maxMp
    p.arrivedAt = Millis(-Pk.ArrivalGraceMs)
    if s.me.isEmpty then s.me = Some(id)
    s.flush()
    p

  /** 打不死、不还手的鸡（魔防 0，等级 5） */
  private def chicken(s: Sim, at: Cell): Monster =
    val m = s.w.spawner.spawnMonster(catalog.monster(MonsterName("鸡")).get, None, at, 0).get
    s.w.vitals.setMaxHp(m, 1_000_000)
    m.hp = 1_000_000
    m.busyUntil = Millis(600_000) // 别自己走动
    m

  private def lost(m: Monster): Int = 1_000_000 - m.hp

  private def skill(k: Skill): SkillDef = catalog.skill(k.id).get

  def spec = suite("道士新技能（#1766）")(
    test("表里的数：无极真气 40/60/80/100%、持续 3/3/6/9 秒、冷却 20 秒；噬血术 300 毫秒打中、1 秒回威力一半的血、冷却 3 秒；声音照 GxxM2 借号") {
      assertTrue(
        (0 to 3).map(SpellRules.ultEnhancerPct) == Vector(40, 60, 80, 100),
        (0 to 3).map(SpellRules.ultEnhancerMs) == Vector(3000, 3000, 6000, 9000),
        SkillCost.cooldownMs(Skill.UltEnhancer, skill(Skill.UltEnhancer), 0) == Some(20_000),
        SkillCost.cooldownMs(Skill.BloodBite, skill(Skill.BloodBite), 0) == Some(3000),
        SpellRules.BloodBiteDelayMs == 300, SpellRules.BloodBiteHealMs == 1000, SpellRules.BloodBiteHealPct == 50, SpellRules.BloodBiteScMul == 2,
        Sounds.magic(Skill.BloodBite.id, Sounds.SpellPhase.Start) == 10480, Sounds.magic(Skill.BloodBite.id, Sounds.SpellPhase.Burst) == 10482,
        Sounds.magic(Skill.EnergyWave.id, Sounds.SpellPhase.Start) == 10370, Sounds.magic(Skill.UltEnhancer.id, Sounds.SpellPhase.Start) == 10360
      )
    },
    test("只有噬血术要护身符、进持续施法；气功波、无极真气不要符、不进") {
      assertTrue(
        Skill.BloodBite.reagent.contains(Reagent.Amulet), Skill.EnergyWave.reagent.isEmpty, Skill.UltEnhancer.reagent.isEmpty,
        AutoRules.Sustained(Skill.BloodBite), !AutoRules.Sustained(Skill.EnergyWave), !AutoRules.Sustained(Skill.UltEnhancer)
      )
    },
    suite("气功波")(
      test("推开身边比自己等级低的（同抗拒火环的推法），同级的玩家推不动；起手特效 magic2 190；不要护身符") {
        val moved = (1 to 20).map { seed =>
          val s = sim(seed.toLong)
          val p = taoist(s, List(Skill.EnergyWave))
          val m = chicken(s, Cell(31, 30))
          s.cast(p, Skill.EnergyWave, None)
          s.run(100)
          (m.cell, s.effects.contains("magic2" -> 190))
        }
        val s2 = sim()
        val p2 = taoist(s2, List(Skill.EnergyWave))
        p2.attackMode = AttackMode.All
        val q  = taoist(s2, Nil, at = Cell(31, 30), name = "乙")
        s2.cast(p2, Skill.EnergyWave, None)
        s2.run(100)
        assertTrue(
          moved.exists(_._1.x > 31), moved.forall((c, _) => c.y == 30 && c.x >= 31), moved.forall(_._2),
          q.cell == Cell(31, 30), p2.mp < p2.stats.maxMp
        )
      }
    ),
    suite("无极真气")(
      test("只加自己道术上限：加 道术下限～上限里一个数 ×100%（3 级），9 秒后回落并提示；不要护身符、起手特效 magic2 160") {
        val s    = sim()
        val p    = taoist(s, List(Skill.UltEnhancer))
        val base = p.stats.sc
        s.cast(p, Skill.UltEnhancer, None)
        val up = p.stats.sc
        s.run(SpellRules.ultEnhancerMs(3) - 200)
        val still = p.stats.sc
        s.run(400)
        assertTrue(
          base.hi > base.lo, up.lo == base.lo, up.hi - base.hi >= base.lo, up.hi - base.hi <= base.hi,
          still == up, p.stats.sc == base, !p.statuses.has(StatusKind.ScUp),
          s.notices.exists(_.startsWith(s"道术上限 +${up.hi - base.hi}")), s.notices.contains("道术回复正常"),
          s.effects.contains("magic2" -> 160),
          p.cooldown.get(Skill.UltEnhancer.id).exists(_ >= Millis(19_000))
        )
      },
      test("开之前召的宝宝不变；开着时召的按加过的道术、到期也不变；诱惑来的不变（#1827）") {
        val s = sim()
        val p = taoist(s, List(Skill.UltEnhancer, Skill.SummonSkeleton), charm = true)
        s.cast(p, Skill.SummonSkeleton, None)
        s.run(3000)
        def pets = p.followers.flatMap(s.w.actor).collect { case m: Monster => m }.toList
        val pet = pets.head
        val cat = s.w.spawner.spawnMonster(catalog.monster(MonsterName("多钩猫")).get, None, Cell(34, 30), 0).get
        cat.adopt(p)
        p.followers += cat.id
        val before    = pet.body
        val catBefore = cat.body
        s.cast(p, Skill.UltEnhancer, None)
        val boostedSc = p.stats.sc.hi
        val petMid    = pet.body
        val catMid    = cat.body
        p.cooldown.clear()
        s.run(1000)
        s.cast(p, Skill.SummonSkeleton, None)
        s.run(1000)
        val second = pets.find(m => m.id != pet.id && m.id != cat.id)
        val want   = SpellRules.summonedBody(pet.defn, 3, boostedSc)
        val secondMid = second.map(_.body)
        s.run(SpellRules.ultEnhancerMs(3) + 200)
        assertTrue(
          boostedSc > p.stats.sc.hi,
          petMid == before, pet.body == before,
          secondMid.contains(want), want.dc.hi > before.dc.hi, want.hp > before.hp,
          second.map(_.body).contains(want),
          catMid == catBefore, cat.body == catBefore
        )
      },
      test("2 级加 80%、持续 6 秒；再放（冷却过后）按没加时的道术重算，不叠加") {
        val s    = sim(3)
        val p    = taoist(s, List(Skill.UltEnhancer))
        p.skills.mapInPlace(k => if k.id == Skill.UltEnhancer.id then k.copy(level = 2) else k)
        val base = p.stats.sc
        s.cast(p, Skill.UltEnhancer, None)
        val add = p.stats.sc.hi - base.hi
        val until = p.statuses.until(StatusKind.ScUp)
        // 冷却好了马上再放（表里冷却比持续长，这里直接清冷却模拟「还开着时再放」）
        p.cooldown.clear()
        s.run(1000)
        s.cast(p, Skill.UltEnhancer, None)
        val add2 = p.stats.sc.hi - base.hi
        assertTrue(
          add >= base.lo * 80 / Percent.Whole, add <= base.hi * 80 / Percent.Whole,
          until.contains(Millis(6000)),
          add2 >= base.lo * 80 / Percent.Whole, add2 <= base.hi * 80 / Percent.Whole
        )
      }
    ),
    suite("噬血术")(
      test("用 1 张护身符打一个目标：300 毫秒打中，1 秒时给自己回 实际打掉的血的一半（#1968）；特效 1040 起手、1060 打中、1090 吸血") {
        val s = sim()
        val p = taoist(s, List(Skill.BloodBite), charm = true)
        p.lastRegen = Millis(Long.MaxValue / 2)
        p.hp = 10
        val m = chicken(s, Cell(34, 30))
        s.cast(p, Skill.BloodBite, Some(m))
        s.run(200)
        val early = lost(m)
        s.run(200)
        val hit   = lost(m)
        val mid   = p.hp
        s.run(700)
        assertTrue(
          early == 0, hit > 0, mid == 10, p.hp - 10 == Percent.of(hit, SpellRules.BloodBiteHealPct),
          p.worn.get(EquipSlot.BraceletL).map(_.count).contains(999),
          s.effects.contains("magic2" -> 1040), s.effects.contains("magic2" -> 1060), s.effects.contains("magic2" -> 1090),
          p.cooldown.get(Skill.BloodBite.id).exists(_ >= Millis(2900))
        )
      },
      test("打玩家（#1968 用户 12-14 定）：回的血按实际打掉的算——扣了魔防、乘了伤害系数表（PK 打人）之后的那份的一半") {
        val s = sim()
        val p = taoist(s, List(Skill.BloodBite), charm = true)
        p.lastRegen = Millis(Long.MaxValue / 2)
        p.hp = 10
        p.attackMode = AttackMode.All
        val q = taoist(s, Nil, at = Cell(34, 30), name = "乙")
        q.stats = q.stats.copy(maxHp = 100_000)
        q.hp = 100_000
        q.lastRegen = Millis(Long.MaxValue / 2)
        s.cast(p, Skill.BloodBite, Some(q))
        s.run(1100)
        val hit = 100_000 - q.hp
        assertTrue(hit > 0, p.hp - 10 == Percent.of(hit, SpellRules.BloodBiteHealPct))
      },
      test("威力 = GetPower(技能威力) + 道术下限×2 起，上下限之差×2 的随机；没有护身符放不出") {
        val s   = sim()
        val p   = taoist(s, List(Skill.BloodBite))
        val m   = chicken(s, Cell(34, 30))
        val d   = skill(Skill.BloodBite)
        val sc  = p.stats.sc
        val lo  = SpellRules.bloodBiteDamage(d, 3, sc, 0)(using Rng.lowest)
        val hi  = SpellRules.bloodBiteDamage(d, 3, sc, 0)(using Rng.highest)
        s.cast(p, Skill.BloodBite, Some(m))
        s.run(500)
        assertTrue(lo >= sc.lo * 2, hi >= lo + (sc.hi - sc.lo) * 2, lost(m) == 0, p.cooldown.get(Skill.BloodBite.id).isEmpty)
      }
    )
  )
