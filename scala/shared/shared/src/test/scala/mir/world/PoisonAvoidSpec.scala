package mir.world

import mir.core.*
import mir.data.*
import mir.model.*
import mir.rules.{Rng, Rules}
import mir.terrain.Terrain
import mir.testkit.TestFiles
import zio.test.*

/** 毒物躲避（#1688）：被上毒、麻痹的概率 = 0.9^点数（同魔法躲避），躲开就这次不上；怪没有这项。 */
object PoisonAvoidSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  private val testMap = MapDef(MapId("T"), "T", "测试", Set.empty, 60, 60)

  private final class Sim:
    val w = World(catalog, testMap, Terrain.open(60, 60), Rng.seeded(7), UidSource.counter(1_000_000), Millis(0))

    def join(name: String, at: Cell): Player =
      val d = CharacterData.newbie(catalog, name, Job.Warrior, Sex.Male, UidSource.counter(name.hashCode.abs.toLong * 1000))
      w.player(w.join(d.copy(place = Place(w.mapId, at)))).get

  private def avoiding(p: Player, avoid: Int): Unit =
    p.stats = p.stats.copy(poisonAvoid = avoid)

  /** 上 n 次绿毒，数中了几次（每次先清掉，返回值和身上状态要对得上） */
  private def poisoned(s: Sim, p: Player, by: Player, n: Int): Int =
    (1 to n).count { _ =>
      p.statuses.expire(Millis(Long.MaxValue)): Unit
      val landed = s.w.conditions.poison(p, PoisonKind.Green, 60_000, 1, by.id)
      Predef.assert(landed == p.statuses.has(StatusKind.poison(PoisonKind.Green)))
      landed
    }

  /** 麻痹 n 次，数中了几次 */
  private def paralyzed(s: Sim, p: Player, n: Int): Int =
    (1 to n).count { _ =>
      p.statuses.expire(Millis(Long.MaxValue)): Unit
      val landed = s.w.conditions.paralyze(p, 5_000)
      Predef.assert(landed == p.statuses.has(StatusKind.Paralyzed))
      landed
    }

  def spec = suite("毒物躲避（#1688）")(
    test("没有毒物躲避：毒和麻痹每次都上") {
      val s = Sim(); val p = s.join("甲", Cell(30, 30)); val q = s.join("乙", Cell(31, 30))
      assertTrue(p.poisonAvoid == 0, poisoned(s, p, q, 300) == 300, paralyzed(s, p, 300) == 300)
    },
    test("1 点约 90%、10 点约 35% 中（不会全躲），中毒和麻痹都判") {
      val n = 4000
      def rates(avoid: Int): (Double, Double) =
        val s = Sim(); val p = s.join("甲", Cell(30, 30)); val q = s.join("乙", Cell(31, 30)); avoiding(p, avoid)
        (poisoned(s, p, q, n).toDouble / n, paralyzed(s, p, n).toDouble / n)
      val (p1, z1)   = rates(1)
      val (p10, z10) = rates(10)
      assertTrue(
        math.abs(p1 - 0.9) < 0.03, math.abs(z1 - 0.9) < 0.03,
        math.abs(p10 - 0.3487) < 0.03, math.abs(z10 - 0.3487) < 0.03, rates(30)._1 > 0.0
      )
    },
    test("说明用的概率：0 点 100%、1 点 90%、5 点约 59%、10 点约 34.9%") {
      assertTrue(
        Rules.poisonHitChance(0) == 1.0, math.abs(Rules.poisonHitChance(1) - 0.9) < 1e-9,
        math.abs(Rules.poisonHitChance(5) - 0.59049) < 1e-9, math.abs(Rules.poisonHitChance(10) - 0.3487) < 1e-4
      )
    },
    test("躲开的毒也算对他动手（记下谁下的毒）") {
      val s = Sim(); val p = s.join("甲", Cell(30, 30)); val q = s.join("乙", Cell(31, 30)); avoiding(p, 200)
      val landed = s.w.conditions.poison(p, PoisonKind.Green, 60_000, 1, q.id)
      assertTrue(!landed, !p.statuses.has(StatusKind.poison(PoisonKind.Green)), p.recentHitter(s.w.now).contains(q.id))
    },
    test("魔法躲避不挡毒，毒物躲避不挡魔法") {
      val s = Sim(); val p = s.join("甲", Cell(30, 30)); val q = s.join("乙", Cell(31, 30))
      p.stats = p.stats.copy(magicAvoid = 200, poisonAvoid = 0, mac = Span.zero, maxHp = 1_000_000); p.hp = 1_000_000
      val poisonedAll = poisoned(s, p, q, 100) == 100
      p.stats = p.stats.copy(magicAvoid = 0, poisonAvoid = 200)
      val hitAll = (1 to 100).forall(_ => s.w.vitals.strike(None, p, Blow(Defence.MagicArmor, 10)) != StrikeResult.Dodged)
      assertTrue(poisonedAll, hitAll)
    }
  )
