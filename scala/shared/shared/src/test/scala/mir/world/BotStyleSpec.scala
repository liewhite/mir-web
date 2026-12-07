package mir.world

import mir.core.*
import mir.data.*
import mir.model.*
import mir.rules.{BotTactics, Pk, Rng}
import mir.terrain.Terrain
import mir.testkit.TestFiles
import mir.tuning.{BotMove, BotParams, BotRankTable, Builtin, Tables, Tuning}
import zio.test.*

/**
 * 人机打法表一种风格一列（#1707）：表的读法和校验、每种风格 × 职业都不发呆（空场打木桩 T 秒内打出伤害）、看门狗、太阳水。
 * 标准风格搬表前后一举一动一样，是用固定种子把 63 个场面逐 250 毫秒的位置血蓝比对过的（#1707 评论），这里不另存对照值。
 */
object BotStyleSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog = Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)
  private val field = MapDef(MapId("T"), "T", "测试", Set.empty, 100, 100)
  private val good  = Builtin.files

  /** 在打法表「标准」右边加一列风格 name：cells 里的键写那个值，其余空着（照标准） */
  private def addStyle(files: Map[String, String], name: String, cells: (String, String)*): Map[String, String] =
    val m = cells.toMap
    files.updated(BotParams.File, files(BotParams.File).split("\n", -1).map { line =>
      val c = line.split("\t", -1)
      if line.startsWith("#") || line.trim.isEmpty then line
      else if c.head == "键" then (c.take(2) ++ Array(name) ++ c.drop(2)).mkString("\t")
      else (c.take(2) ++ Array(m.getOrElse(c.head, "")) ++ c.drop(2)).mkString("\t")
    }.mkString("\n"))

  /** 人机档表里 rank 那一行的 col 列改成 v */
  private def setRank(files: Map[String, String], rank: String, col: String, v: String): Map[String, String] =
    val lines = files(BotRankTable.File).split("\n", -1)
    val head  = lines.find(l => !l.startsWith("#") && l.trim.nonEmpty).get.split("\t", -1)
    val i     = head.indexOf(col)
    files.updated(BotRankTable.File, lines.map { l =>
      val c = l.split("\t", -1)
      if c.head == rank then c.updated(i, v).mkString("\t") else l
    }.mkString("\n"))

  private def load(files: Map[String, String]): Either[List[String], Tables] = Tables.load(files, catalog)
  private def tables(files: Map[String, String]): Tables = load(files).fold(e => throw new AssertionError(e.mkString("；")), identity)
  private def errs(files: Map[String, String]): List[String] = load(files).left.getOrElse(Nil)

  /** 测试用的几种风格：倒过来出招、只会辅助（靠兜底砍人）、只会一招 */
  private val styled: Map[String, String] =
    val a = addStyle(good, "倒序", "warriorMoves" -> "冲撞 砍 烈火", "wizardMoves" -> "冰咆哮 魔法盾", "taoistMoves" -> "火符 下毒 幽灵盾 神圣战甲 治愈 补召神兽 补召骷髅",
      "botThinkMs" -> "500", "targetOrder" -> "战士")
    val b = addStyle(a, "只辅助", "warriorMoves" -> "冲撞", "wizardMoves" -> "魔法盾", "taoistMoves" -> "治愈 神圣战甲 幽灵盾")
    addStyle(b, "一招", "warriorMoves" -> "烈火", "wizardMoves" -> "冰咆哮", "taoistMoves" -> "下毒")

  private def world(seed: Long, map: MapDef = field): World =
    val w = World(catalog, map, Terrain.open(100, 100), Rng.seeded(seed), UidSource.counter(1_000_000), Millis(0))
    w.monsters.filter(_.master.isEmpty).foreach(w.remove)
    w

  private def dummy(w: World, at: Cell): Player =
    val d = CharacterData.newbie(catalog, "木桩", Job.Warrior, Sex.Male, UidSource.counter(4242))
    val p = w.player(w.join(d.copy(place = Place(w.mapId, at), level = 45))).get
    p.stats = p.stats.copy(maxHp = 100_000)
    p.hp = 100_000
    p.arrivedAt = Millis(-Pk.ArrivalGraceMs)
    p

  private def bots(w: World): Vector[Bot] = w.characters.collect { case b: Bot => b }

  private def run(w: World, ms: Long): Vector[Chronicle] = (0L until ms by 50L).toVector.flatMap { _ =>
    w.tick(w.now + 50)
    w.flush().chronicle
  }

  /** 跑 ms 毫秒：返回（p 掉血的次数，期间的世界日志）；木桩自己回血，只看结尾看不出挨没挨打 */
  private def watchHits(w: World, p: Player, ms: Long): (Int, Vector[Chronicle]) =
    (0L until ms by 50L).foldLeft((0, Vector.empty[Chronicle])) { case ((n, logs), _) =>
      val last = p.hp
      w.tick(w.now + 50)
      val got = w.flush().chronicle
      (if p.hp < last then n + 1 else n, logs ++ got)
    }

  /** 赤月档 job 人机（风格 style）守在离木桩 6 格处：跑 ms 毫秒，返回（木桩掉血的次数，期间的发呆日志） */
  private def bout(t: Tables, style: String, job: Job, ms: Long): (Int, Vector[Chronicle]) =
    val rank = s"试炼赤月${job.label}"
    val tt   = tables(setRank(t.files, rank, "风格", style))
    Tuning.withTables(tt) {
      val w = world(7)
      val p = dummy(w, Cell(50, 50))
      w.bots.muster(rank, Cell(56, 50), Watch(12, 15), Some(45))
      val (hits, logs) = watchHits(w, p, ms)
      (hits, logs.collect { case e: Chronicle.BotStalled => e })
    }

  def spec = suite("人机打法风格（#1707）")(
    test("宽表：别的风格空格子照标准，写了的按它；档表按「风格」取那一列，空着是标准") {
      val t = tables(setRank(styled, "试炼赤月战士", "风格", "倒序"))
      val s = t.botTactics
      Tuning.withTables(t) {
        val std = BotTactics.standard
        val rev = mir.rules.BotSquads.tactics("试炼赤月战士")
        assertTrue(
          s.names == Vector("标准", "一招", "只辅助", "倒序", "卧龙山庄"), // addStyle 每次加在标准右边
          s("倒序").get(BotParams.botThinkMs) == 500, s("只辅助").get(BotParams.botThinkMs) == s.base(BotParams.botThinkMs),
          rev.moves(Job.Warrior) == Vector(BotMove.Rush, BotMove.Strike, BotMove.FireSword), rev.ThinkMs == 500,
          rev.SwitchNear == std.SwitchNear,
          std.moves(Job.Warrior) == Vector(BotMove.FireSword, BotMove.Strike, BotMove.Rush),
          mir.rules.BotSquads.tactics("试炼赤月法师").ThinkMs == std.ThinkMs
        )
      }
    },
    test("换表校验：别的职业的招、风格列里超范围和约束不对、档表写了没有的风格、太阳水写成别的药，都整份不要") {
      val wrongJob  = errs(addStyle(good, "乱", "warriorMoves" -> "砍 冰咆哮"))
      val rush      = errs(addStyle(good, "乱", "rushMinDist" -> "5"))
      val range     = errs(addStyle(good, "乱", "skillLevel" -> "9"))
      val noStyle   = errs(setRank(good, "护卫", "风格", "没有的"))
      val sunWrong  = errs(addStyle(good, "乱", "sunPotion" -> "强效金创药"))
      val firstCol  = errs(good.updated(BotParams.File, good(BotParams.File).replace("键\t标准", "键\t值")))
      assertTrue(
        wrongJob.exists(e => e.contains("「乱」") && e.contains("冰咆哮")),
        rush.contains("bot-tactics.tsv「乱」列：要 rushMinDist ≤ rushMaxDist（现在是 5、3）"),
        range.exists(e => e.contains("「乱」") && e.contains("超出允许范围")),
        noStyle.exists(e => e.contains("护卫") && e.contains("没有的")),
        sunWrong.exists(e => e.contains("「乱」列") && e.contains("sunPotion")),
        firstCol.exists(_.contains("标准")),
        errs(styled) == Nil
      )
    },
    test("每种风格 × 职业：空场打木桩 15 秒内都打出伤害、不报发呆（兜底：只会辅助也走上去砍）") {
      val t = tables(styled)
      val results = for
        style <- t.botTactics.names.toList
        job   <- Job.values.toList
      yield (style, job, bout(t, style, job, 15_000))
      val idle = results.filter((_, _, r) => r._1 <= 0 || r._2.nonEmpty).map((s, j, r) => s"$s$j 打中 ${r._1} 次 发呆 ${r._2.size}")
      assertTrue(results.size == 15, idle == Nil)
    },
    test("看门狗：有目标、施法距离内一直放不出招，到 botStallMs 报一条人机发呆并走向目标") {
      Tuning.withTables(Tables.builtin) {
        val w = world(3)
        val p = dummy(w, Cell(50, 50))
        w.bots.muster("试炼赤月法师", Cell(56, 50), Watch(12, 15), Some(45))
        val b = bots(w).head
        run(w, 1_000)
        val stallMs = BotTactics.standard.StallMs
        // 冷却卡死：一直在施法距离内等着放招
        b.spellUntil = w.now + 600_000
        val from = b.cell.chebyshev(p.cell)
        val logs = run(w, stallMs + 1_000).collect { case e: Chronicle.BotStalled => e }
        assertTrue(
          logs.size == 1, logs.head.rank == "试炼赤月法师", logs.head.why.contains("等着放招"),
          b.cell.chebyshev(p.cell) < from
        )
      }
    },
    test("人机喝不喝只看带没带（用户 12-07）：不许用药的图上，配了太阳水的人机照样带、照样喝；真人在那儿喝被拒") {
      val noDrug = MapDef(MapId("ND"), "ND", "禁药", Set(MapFlag.NoDrug), 100, 100)
      def sun(b: Player) = b.bag.iterator.flatten.filter(_.name == ItemName("太阳水")).map(_.count).sum
      Tuning.withTables(tables(setRank(good, "试炼赤月战士", "太阳水", "10"))) {
        val w = world(5, noDrug)
        val p = dummy(w, Cell(5, 5))
        w.bots.muster("试炼赤月战士", Cell(56, 50), Watch(12, 15), Some(45))
        val b = bots(w).head
        val carried = sun(b)
        b.hp = b.maxHp / 10
        run(w, 2_000)
        val it = w.newItem(ItemName("太阳水")).get
        p.bag(0) = Some(it)
        val refused = PlayerOps.useItem(w, p, it.uid)
        assertTrue(carried == 10, sun(b) == 9, refused.isLeft)
      }
    },
    test("喝药一条条看：急救药门槛到了没带就跳过，接着看下一条（太阳水）") {
      // 急救药门槛 80%、没带；太阳水门槛 50%：血 70% 不喝，血 40% 喝太阳水
      val files = setRank(addStyle(good, "急", "urgentHpPct" -> "80", "sunHpPct" -> "50"), "试炼赤月战士", "风格", "急")
      val t     = tables(setRank(files, "试炼赤月战士", "太阳水", "10"))
      def sun(b: Player) = b.bag.iterator.flatten.filter(_.name == ItemName("太阳水")).map(_.count).sum
      Tuning.withTables(t) {
        val w = world(5)
        dummy(w, Cell(5, 5))
        w.bots.muster("试炼赤月战士", Cell(56, 50), Watch(12, 15), Some(45))
        val b = bots(w).head
        b.hp = b.maxHp * 7 / 10
        run(w, 2_000)
        val at70 = sun(b)
        b.hp = b.maxHp * 4 / 10
        run(w, 2_000)
        assertTrue(at70 == 10, sun(b) == 9)
      }
    },
    test("太阳水：档表配了就带、血低于门槛就喝；没配不带") {
      def bag(b: Bot) = b.bag.iterator.flatten.filter(_.name == ItemName("太阳水")).map(_.count).sum
      def setup(count: String): (World, Bot) =
        val t = tables(setRank(good, "试炼赤月战士", "太阳水", count))
        Tuning.withTables(t) {
          val w = world(5)
          dummy(w, Cell(5, 5)) // 图上有人才动（离得远，不当目标）
          w.bots.muster("试炼赤月战士", Cell(56, 50), Watch(12, 15), Some(45))
          (w, bots(w).head)
        }
      val (w1, with1) = setup("10")
      val (_, without) = setup("0")
      val before = bag(with1)
      Tuning.withTables(tables(setRank(good, "试炼赤月战士", "太阳水", "10"))) {
        with1.hp = with1.maxHp / 10
        run(w1, 2_000) // 刷出后先过喝药间隔（botPotionGapMs）
      }
      assertTrue(before == 10, bag(with1) == 9, bag(without) == 0)
    }
  )
