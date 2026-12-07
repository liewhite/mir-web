package mir.tuning

import mir.core.ItemName
import mir.data.Catalog
import mir.model.Job
import mir.testkit.TestFiles
import zio.test.*

/** 人机爆率表 bot-drops.tsv（#1625；#1626 去掉「场合」列）：内置表的掉法和搬家前（manor-ranks.tsv 的火龙珠两列）逐档一样；写错的整份不要。 */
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
    "护卫" -> (100, 0), "将军" -> (100, 0), "护法" -> (100, 0), "长老" -> (100, 0), "庄主" -> (100, 1)
  )

  def spec = suite("人机爆率表（#1625）")(
    test("内置表：卧龙山庄各档掉火龙珠的掉法和搬家前一样（必掉几颗 + 一次 1/100 掉一颗）；另外各档 1/5 掉祝福油、庄主（三个，含原星王长老）必掉超级祝福油（#1627），别的档不另掉") {
      val t = Tables.builtin.botDrops
      val Oil      = ItemName("祝福油")
      val SuperOil = ItemName("超级祝福油")
      val perRank = before.map { case (rank, (perTenThousand, sure)) =>
        val lines           = t.on(rank, Job.Warrior).filter(_.item == Orb)
        val (always, maybe) = lines.partition(_.odds == DropOdds.Always)
        val others          = t.on(rank, Job.Warrior).filterNot(_.item == Orb).map(l => (l.item, l.odds, l.amount, l.rolls))
        val superOil        = if rank == "庄主" then List((SuperOil, DropOdds.Always, 1, 1)) else Nil
        rank -> (
          others == (Oil, DropOdds(1, 5), 1, 1) :: superOil &&
            always.map(l => l.amount * l.rolls).sum == sure &&
            maybe.map(l => (l.odds.chance, l.amount, l.rolls)) == List((perTenThousand / 10_000.0, 1, 1))
        )
      }
      assertTrue(
        perRank.values.forall(identity),
        t.rows.keySet.filterNot(_.startsWith("试炼")) == before.keySet, // 试炼房的对手 #1658 起也走这张表，在 TrialSpec 查
        Tables.check(Tables.builtin, catalog).isEmpty
      )
    },
    test("按名号、职业认（#1743）：写了职业的只给那个职业掷，空着的都掷") {
      val t    = Tables.decode(withRow("试炼赤月", "战士", "金币", "1/2", "1000", "2")).toOption.get
      val gold = DropLine(ItemName("金币"), DropOdds(1, 2), 1000, 2)
      val oil  = ItemName("祝福油")
      assertTrue(
        t.botDrops.on("试炼赤月", Job.Warrior).contains(gold), !t.botDrops.on("试炼赤月", Job.Wizard).contains(gold),
        Job.values.forall(j => t.botDrops.on("试炼赤月", j).headOption.exists(_.item == oil))
      )
    },
    test("写错整份不要：名号、职业、物品、掉率、空着") {
      def has(files: Map[String, String], word: String) = problems(files).exists(e => e.contains(BotDropTable.File) && e.contains(word))
      assertTrue(
        has(withRow("门卫", "", "火龙珠", "1", "1", "1"), "门卫"),
        has(withRow("护卫", "剑客", "火龙珠", "1", "1", "1"), "剑客"),
        problems(withRow("雷霆强盗", "战士", "火龙珠", "1", "1", "1")).isEmpty,
        has(withRow("护卫", "", "火龙蛋", "1", "1", "1"), "火龙蛋"),
        has(withRow("护卫", "", "火龙珠", "2/1", "1", "1"), "掉率"),
        has(withRow("", "", "火龙珠", "1", "1", "1"), "人机")
      )
    }
  )
