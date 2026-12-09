package mir.world

import mir.core.*
import mir.data.*
import mir.model.*
import mir.rules.Rng
import mir.terrain.Terrain
import mir.testkit.TestFiles
import mir.tuning.{BotRankTable, Builtin, CampTable, Tables, Tuning}
import zio.test.*

/**
 * 换表改了档的阵营（#1747）：站点之外的在场人机（试炼对手、赏金猎人、临时放的）阵营按现在的档重设，它带着的宝宝跟着认；
 * 原来只有站点上的组会整组重刷，别的一直带着旧阵营名。
 */
object BotRecampSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog = Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)
  private val field = MapDef(MapId("T"), "T", "测试", Set.empty, 100, 100)

  /** 阵营表加一行「山贼」，试炼赤月那档改站山贼 */
  private lazy val bandits: Tables =
    val f     = Builtin.files
    val camps = f(CampTable.File).stripSuffix("\n") + "\n山贼\t敌对\t互不相干\t互不相干\t不进\t\n"
    val ranks = f(BotRankTable.File).split("\n", -1).map { l =>
      if l.startsWith("试炼赤月\t") then l.replace("\t人机\t", "\t山贼\t") else l
    }.mkString("\n")
    Tables.load(f.updated(CampTable.File, camps).updated(BotRankTable.File, ranks), catalog).fold(e => throw new AssertionError(e.mkString("；")), identity)

  def spec = suite("换表改人机阵营（#1747）")(
    test("临时放的道士人机：换表后阵营按现在的档、宝宝跟着认；档没改的不动") {
      val w = World(catalog, field, Terrain.open(100, 100), Rng.seeded(5), UidSource.counter(1_000_000), Millis(0))
      w.monsters.filter(_.master.isEmpty).foreach(w.remove)
      w.bots.muster("试炼赤月", Cell(50, 50), Watch(12, 15), Some(45), jobs = Some(List(Job.Taoist)))
      w.bots.muster("护卫", Cell(20, 20), Watch(12, 15), jobs = Some(List(Job.Warrior)))
      val bots = w.characters.collect { case b: Bot => b }
      val foe  = bots.find(_.rank.contains("试炼赤月")).get
      val other = bots.find(_.rank.contains("护卫")).get
      val before = (foe.camp, w.retinue.petsOf(foe).map(_.bond.map(_.camp)).toSet)
      val after = Tuning.withTables(bandits) {
        w.retune()
        (foe.camp, w.retinue.petsOf(foe).map(_.bond.map(_.camp)).toSet, other.camp)
      }
      assertTrue(
        w.retinue.petsOf(foe).nonEmpty,
        before == (Camp.Bots("人机"), Set(Some(Camp.Bots("人机")))),
        after == (Camp.Bots("山贼"), Set(Some(Camp.Bots("山贼"))), Camp.Bots("人机"))
      )
    }
  )
