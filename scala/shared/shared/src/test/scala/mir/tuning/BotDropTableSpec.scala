package mir.tuning

import mir.core.ItemName
import mir.data.Catalog
import mir.model.GearTier
import mir.testkit.TestFiles
import zio.test.*

/** 人机爆率表 bot-drops.tsv（#1625）：内置表的掉法和搬家前（manor-ranks.tsv 的火龙珠两列）逐档一样；写错的整份不要。 */
object BotDropTableSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  private val good = Builtin.files
  private val Orb  = ItemName("火龙珠")

  /** 加一行数据（表尾），返回整份文件 */
  private def withRow(cells: String*): Map[String, String] =
    good.updated(BotDropTable.File, good(BotDropTable.File).stripSuffix("\n") + "\n" + cells.mkString("\t") + "\n")

  private def problems(files: Map[String, String]): List[String] =
    Tables.decode(files).fold(identity, t => Tables.check(t, catalog))

  /**
   * 搬家前（12-03 #1611 的 manor-ranks.tsv）各档：火龙珠掉率（万分之几，每死一个掷一次掉一颗）、火龙珠必掉几颗。
   * 原写法 ManorRules.orbs = 必掉 + (DeathDrops.hits(掉率) ? 1 : 0)。
   */
  private val before = Map(
    "护卫" -> (100, 0), "将军" -> (100, 0), "护法" -> (100, 0), "长老" -> (100, 0), "庄主" -> (100, 1), "星王长老" -> (100, 0)
  )

  def spec = suite("人机爆率表（#1625）")(
    test("内置表：卧龙山庄各档掉火龙珠的掉法和搬家前一样（必掉几颗 + 一次 1/100 掉一颗），攻沙巴克各档不另掉") {
      val t = Tables.builtin.botDrops
      val perRank = before.map { case (rank, (perTenThousand, sure)) =>
        val lines           = t.on(BotKin.Manor(rank))
        val (always, maybe) = lines.partition(_.odds == DropOdds.Always)
        rank -> (
          lines.forall(_.item == Orb) &&
            always.map(l => l.amount * l.rolls).sum == sure &&
            maybe.map(l => (l.odds.chance, l.amount, l.rolls)) == List((perTenThousand / 10_000.0, 1, 1))
        )
      }
      assertTrue(
        Tables.builtin(ManorRankTable).rows.map(_.key).toSet == before.keySet,
        perRank.values.forall(identity),
        GearTier.values.forall(g => t.on(BotKin.Siege(g)).isEmpty),
        t.rows.keySet == before.keySet.map(BotKin.Manor(_)),
        Tables.check(Tables.builtin, catalog).isEmpty
      )
    },
    test("攻沙巴克写档位：认得的进表") {
      val t = Tables.decode(withRow("攻沙巴克", "赤月", "金币", "1/2", "1000", "2")).toOption.get
      assertTrue(t.botDrops.on(BotKin.Siege(GearTier.Redmoon)) == List(DropLine(ItemName("金币"), DropOdds(1, 2), 1000, 2)))
    },
    test("写错整份不要：场合、攻沙巴克档位、山庄名号、物品、掉率") {
      def has(files: Map[String, String], word: String) = problems(files).exists(e => e.contains(BotDropTable.File) && e.contains(word))
      assertTrue(
        has(withRow("沙巴克", "护卫", "火龙珠", "1", "1", "1"), "场合"),
        has(withRow("攻沙巴克", "护卫", "火龙珠", "1", "1", "1"), "档位"),
        has(withRow("卧龙山庄", "门卫", "火龙珠", "1", "1", "1"), "门卫"),
        has(withRow("卧龙山庄", "护卫", "火龙蛋", "1", "1", "1"), "火龙蛋"),
        has(withRow("卧龙山庄", "护卫", "火龙珠", "2/1", "1", "1"), "掉率"),
        has(withRow("卧龙山庄", "", "火龙珠", "1", "1", "1"), "人机")
      )
    }
  )
