package mir.world

import mir.core.*
import mir.data.*
import mir.model.*
import mir.rules.{Rng, Rules}
import mir.terrain.Terrain
import mir.testkit.TestFiles
import zio.test.*

/** 魔法躲避（#1608）：被魔法（扣魔防的）打中前按点数整下躲开，每点 1/10、10 点全躲；物理攻击不受影响。 */
object MagicAvoidSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  private val testMap = MapDef(MapId("T"), "T", "测试", Set.empty, 60, 60)

  private final class Sim:
    val w = World(catalog, testMap, Terrain.open(60, 60), Rng.seeded(7), UidSource.counter(1_000_000), Millis(0))

    def join(name: String, at: Cell): Player =
      val d = CharacterData.newbie(catalog, name, Job.Warrior, Sex.Male, UidSource.counter(name.hashCode.abs.toLong * 1000))
      w.player(w.join(d.copy(place = Place(w.mapId, at)))).get

  /** 让玩家有 n 点魔法躲避、血够挨很多下，魔防清零 */
  private def tough(p: Player, avoid: Int): Unit =
    p.stats = p.stats.copy(magicAvoid = avoid, mac = Span.zero, ac = Span.zero, maxHp = 1_000_000)
    p.hp = 1_000_000

  /** 挨 n 下威力 10 的某种攻击，返回躲开（Dodged）了几下 */
  private def dodges(s: Sim, p: Player, defence: Defence, n: Int): Int =
    (1 to n).count(_ => s.w.vitals.strike(None, p, Blow(defence, 10)) == StrikeResult.Dodged)

  def spec = suite("魔法躲避（#1608）")(
    test("没有魔法躲避：魔法每下都吃（本服不加原版人人自带的 1 点）") {
      val s = Sim(); val p = s.join("甲", Cell(30, 30)); tough(p, 0)
      assertTrue(p.magicAvoid == 0, dodges(s, p, Defence.MagicArmor, 300) == 0)
    },
    test("10 点及以上：魔法全躲，不掉血") {
      val s = Sim(); val p = s.join("甲", Cell(30, 30)); tough(p, 12)
      val before = p.hp
      assertTrue(dodges(s, p, Defence.MagicArmor, 300) == 300, p.hp == before)
    },
    test("3 点：约 30% 躲开，躲开的那下不掉血") {
      val s = Sim(); val p = s.join("甲", Cell(30, 30)); tough(p, 3)
      val n = 2000
      val before = p.hp
      val d = dodges(s, p, Defence.MagicArmor, n)
      assertTrue(d > n * 25 / 100, d < n * 35 / 100, before - p.hp == (n - d) * 10)
    },
    test("物理攻击、刺杀、自爆不看魔法躲避") {
      val s = Sim(); val p = s.join("甲", Cell(30, 30)); tough(p, 10)
      assertTrue(
        dodges(s, p, Defence.Armor, 100) == 0,
        dodges(s, p, Defence.Pierce, 100) == 0,
        dodges(s, p, Defence.Blast, 100) == 0
      )
    },
    test("穿装备算进玩家属性（真魂项链 2 点 = 20%），超过 10 点按 100% 算") {
      val s = Sim(); val p = s.join("甲", Cell(30, 30))
      p.worn(EquipSlot.Necklace) = s.w.newItem(ItemName("真魂项链")).get
      s.w.vitals.recalc(p)
      assertTrue(p.magicAvoid == 2, Rules.magicEvadeChance(2) == 0.2, Rules.magicEvadeChance(15) == 1.0)
    }
  )
