package mir.tuning

import mir.data.Catalog
import mir.rules.{Side, Stance}
import mir.testkit.TestFiles
import zio.test.*

/**
 * 人机阵营表 camps.tsv（#1743，原来写死在 Side.stance 和三处「不进安全区」）：内置「人机」阵营和搬表前的敌我一样；
 * 改表里的态度、安全区开关，敌我和安全区规矩马上跟着变；写错整份不要。
 */
object CampTableSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog = Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)
  private val good = Builtin.files
  private val Bot  = Side.Bots("人机")

  private def withCamps(rows: String*): Map[String, String] =
    val head = good(CampTable.File).split("\n").takeWhile(l => !l.startsWith("阵营\t")).mkString("\n")
    good.updated(CampTable.File, (head +: "阵营\t玩家\t野怪\t守卫\t安全区\t备注" +: rows).mkString("", "\n", "\n"))

  private def load(files: Map[String, String]): Either[List[String], Tables] = Tables.load(files, catalog)

  /** 搬表前写死的敌我（Side.stance 里人机那几条）：和玩家互为敌人，不和野怪、守卫打 */
  private val before = List(
    (Side.Players, Bot) -> Stance.Hostile, (Bot, Side.Players) -> Stance.Hostile,
    (Side.Wild, Bot) -> Stance.Peaceful, (Bot, Side.Wild) -> Stance.Peaceful,
    (Side.Guards, Bot) -> Stance.Peaceful, (Bot, Side.Guards) -> Stance.Peaceful,
    (Bot, Bot) -> Stance.Peaceful, (Side.Crazy, Bot) -> Stance.Hostile
  )

  def spec = suite("人机阵营表（#1743）")(
    test("内置：一个「人机」阵营，敌我、不进安全区、找目标只看玩家一边都和搬表前一样；各档都是这个阵营") {
      assertTrue(
        Tables.builtin.camps.rows.map(_.name) == Vector("人机"),
        before.forall { case ((a, b), s) => Side.stance(a, b) == s },
        Side.shunsSafeZone(Bot), !Side.shunsSafeZone(Side.Players),
        Side.huntsPlayersOnly(Side.Wild), Side.huntsPlayersOnly(Bot),
        Tables.builtin.botRanks.rows.forall(_.camp == "人机"),
        Tables.check(Tables.builtin, catalog).isEmpty
      )
    },
    test("改表马上生效：野怪敌对（只给没在站点、试炼房用的阵营，#1862）、守卫挨打还手、能进安全区；另加的阵营和别的人机阵营互不相干；查不到的阵营（不该有）和谁都互不相干、不进安全区（#1747：原来静默照第一行）") {
      val t = load(withCamps("人机\t敌对\t互不相干\t挨打还手\t进\t", "中立\t互不相干\t互不相干\t互不相干\t不进\t", "猎户\t敌对\t敌对\t互不相干\t不进\t")).toOption.get
      val Hunter = Side.Bots("猎户")
      // 断言是延后求值的：在换上的表里先把结果算成值
      val got = Tuning.withTables(t) {
        List(
          Side.stance(Side.Wild, Hunter) == Stance.Hostile, Side.stance(Hunter, Side.Wild) == Stance.Hostile,
          Side.stance(Side.Guards, Bot) == Stance.Provoked, Side.stance(Bot, Side.Guards) == Stance.Peaceful,
          !Side.shunsSafeZone(Bot), !Side.huntsPlayersOnly(Side.Wild), !Side.huntsPlayersOnly(Hunter), Side.huntsPlayersOnly(Bot),
          Side.stance(Side.Players, Side.Bots("中立")) == Stance.Peaceful, Side.shunsSafeZone(Side.Bots("中立")),
          Side.stance(Bot, Side.Bots("中立")) == Stance.Peaceful,
          Side.stance(Side.Players, Side.Bots("删掉的")) == Stance.Peaceful,
          Side.stance(Side.Bots("删掉的"), Side.Wild) == Stance.Peaceful, Side.shunsSafeZone(Side.Bots("删掉的"))
        )
      }
      assertTrue(got.size == 14, got.forall(identity))
    },
    test("站点人机、试炼对手用的阵营「野怪」只能写「互不相干」（#1862：它们不还手野怪，写别的会站着挨打）；只给别的档用的阵营不限") {
      def errs(files: Map[String, String]) = load(files).left.getOrElse(Nil)
      val hostile  = errs(withCamps("人机\t敌对\t敌对\t互不相干\t不进\t"))
      val provoked = errs(withCamps("人机\t敌对\t挨打还手\t互不相干\t不进\t"))
      // 只把赏金猎人那几档（不上站点、不当试炼对手）换到和野怪敌对的阵营：可以
      val held   = (Tables.builtin.botSpots.rows.map(_.rank) ++ Tables.builtin.trials.rows.values.map(_.foe)).toSet
      val loose  = Tables.builtin.botRanks.rows.map(_.key).filterNot(held)
      val ranks  = good(BotRankTable.File).split("\n", -1).map { l =>
        val c = l.split("\t", -1)
        if loose.contains(c.head) then c.map(x => if x == "人机" then "猎户" else x).mkString("\t") else l
      }.mkString("\n")
      val freeHunt = load(withCamps("人机\t敌对\t互不相干\t互不相干\t不进\t", "猎户\t敌对\t敌对\t互不相干\t不进\t").updated(BotRankTable.File, ranks))
      assertTrue(
        hostile.exists(e => e.contains("阵营「人机」的「野怪」只能写「互不相干」") && e.contains("bot-spots.tsv") && e.contains("trial.tsv")),
        provoked.exists(_.contains("写「挨打还手」")),
        loose.nonEmpty,
        freeHunt.isRight
      ) ?? s"${hostile.mkString("；")} | ${freeHunt.left.getOrElse(Nil).mkString("；")} | $loose"
    },
    test("线上换表不许删、改名已有的阵营（#1747：在场人机认名字）；加阵营、改态度可以") {
      val renamed = load(withCamps("山贼\t敌对\t互不相干\t互不相干\t不进\t")).left.getOrElse(Nil) // 档表还引用「人机」，整份就不要
      val added   = load(withCamps("人机\t敌对\t互不相干\t互不相干\t不进\t", "中立\t互不相干\t互不相干\t互不相干\t不进\t")).toOption.get
      val gone    = Tables.swapErrors(added, Tables.builtin)
      assertTrue(
        renamed.nonEmpty,
        Tables.swapErrors(Tables.builtin, added).isEmpty,
        gone.exists(_.contains("阵营「中立」")), gone.size == 1
      )
    },
    test("写错整份不要：态度、安全区写错，阵营重复、没有一行；档表写了没有的阵营") {
      def errs(files: Map[String, String]) = load(files).left.getOrElse(Nil)
      val ranks = good(BotRankTable.File)
      assertTrue(
        errs(withCamps("人机\t打\t互不相干\t互不相干\t不进\t")).exists(_.contains("「玩家」")),
        errs(withCamps("人机\t敌对\t互不相干\t互不相干\t可以\t")).exists(_.contains("「安全区」")),
        errs(withCamps("人机\t敌对\t互不相干\t互不相干\t不进\t", "人机\t敌对\t互不相干\t互不相干\t不进\t")).exists(_.contains("写了 2 行")),
        errs(withCamps()).exists(_.contains("至少要写一行")),
        errs(good.updated(BotRankTable.File, ranks.replace("\t卧龙山庄\t人机\t", "\t卧龙山庄\t山贼\t"))).exists(_.contains("阵营「山贼」"))
      )
    }
  )
