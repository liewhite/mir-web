package mir.tuning

import mir.data.Catalog
import mir.rules.Rates
import mir.testkit.TestFiles
import zio.test.*

/** 本服数值表（#1452）：内置那份解得开、和迁移前的代码常量一模一样；坏表整份被拒；换表后规则立刻读新值。 */
object TuningSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  private val good = Builtin.files

  private def errs(files: Map[String, String]): List[String] = Tables.decode(files).left.getOrElse(Nil)
  private def rates(edit: String => String) = good.updated(GlobalRates.File, edit(good(GlobalRates.File)))
  /** 把全局倍率表里这些键的值改掉（不管表里现在是多少） */
  private def setRates(kv: (String, String)*) =
    rates(_.split("\n", -1).map { line =>
      val cells = line.split("\t", -1)
      kv.find((k, _) => cells.head == k).fold(line)((k, v) => (Array(k, v) ++ cells.drop(2)).mkString("\t"))
    }.mkString("\n"))
  private def setRate(k: String, v: String) = setRates(k -> v)
  private def spellVs(edit: String => String) = good.updated(SpellVsTable.File, edit(good(SpellVsTable.File)))

  def spec = suite("数值表（#1452）")(
    test("内置表解得开、和游戏数据对得上") {
      assertTrue(Tables.decode(good).isRight, Tables.check(Tables.builtin, catalog).isEmpty, Tables.load(good, catalog).isRight)
    },
    // 迁移时确认和原来的代码常量一样（行为零变化）；以后改表里的数，这里跟着改，算一次确认
    test("全局倍率是表里写的那些") {
      assertTrue(
        Tables.builtin.rates == GlobalRates(exp = 100, drop = 20, skillTrain = 100, tame = 5, maxDropsPerKill = 10, lootWardMs = 60_000L, petCatchUpMs = 300)
      )
    },
    test("技能伤害比例：雷电术、疾光电影打不死 150%，地狱雷光不死 100%、其余 10%，没写的 100%") {
      val t = Tables.builtin.spellVs
      assertTrue(
        t.pct == Map(
          "雷电术"   -> Map(Versus.Undead -> 150),
          "疾光电影" -> Map(Versus.Undead -> 150),
          "地狱雷光" -> Map(Versus.Common -> 10, Versus.Undead -> 100, Versus.Animal -> 10, Versus.Human -> 10)
        ),
        t.percent("火球术", Versus.Undead) == 100,
        t.specials("地狱雷光") == List(Versus.Common -> 10, Versus.Animal -> 10, Versus.Human -> 10)
      )
    },
    test("职业加成：战士攻防魔防 180%、白送 3 档攻速，法师攻击技能 150%，道士不加成") {
      import mir.model.Job
      val t = Tables.builtin.jobs
      assertTrue(
        t(Job.Warrior) == JobBonus(bodyPct = 180, spellPct = 100, hitSpeed = 3),
        t(Job.Wizard) == JobBonus(bodyPct = 100, spellPct = 150, hitSpeed = 0),
        t(Job.Taoist) == JobBonus.Plain
      )
    },
    test("百分比四舍五入和迁移前的 floor(v × 倍数 + 0.5) 一样") {
      val vs = (0 to 2000).toList
      assertTrue(
        vs.forall(v => Percent.of(v, 180) == math.floor(v * 1.8 + 0.5).toInt),
        vs.forall(v => Percent.of(v, 150) == math.floor(v * 1.5 + 0.5).toInt),
        vs.forall(v => Percent.of(v, 100) == v),
        Percent.of(-3, 150) == math.floor(-3 * 1.5 + 0.5).toInt
      )
    },
    test("职业加成表：不认识的职业、超范围、重复、列名不对都不要") {
      def jobs(edit: String => String) = errs(good.updated(JobTable.File, edit(good(JobTable.File))))
      assertTrue(
        jobs(_ + "刺客\t120\t\t\t\n").exists(_.contains("不认识的职业「刺客」")),
        jobs(_ + "道士\t\t\t20\t\n").exists(_.contains("职业 道士 写了 2 行")),
        jobs(t => t.split("\n").filterNot(_.startsWith("道士\t")).mkString("\n") + "\n道士\t\t\t20\t\n").exists(_.contains("超出允许范围 0～15")),
        jobs(_.replace("\t攻速档\t", "\t攻速\t")).exists(_.contains("列名要是"))
      )
    },
    test("说明行、空行、Windows 换行不影响") {
      val crlf = good.view.mapValues(_.replace("\n", "\r\n") + "\n\n# 末尾说明\n").toMap
      assertTrue(Tables.decode(crlf).map(_.rates) == Right(Tables.builtin.rates))
    },
    test("全局倍率表：缺键、多键、重复键、不是数、超范围都整份不要，错误一次列全") {
      val missing = errs(rates(_.linesIterator.filterNot(_.startsWith("exp\t")).mkString("\n")))
      val unknown = errs(rates(_ + "expp\t3\n"))
      val dup     = errs(rates(_ + "drop\t30\n"))
      val notNum  = errs(setRate("drop", "二十"))
      val tooBig  = errs(setRate("drop", "5000"))
      val both    = errs(setRates("drop" -> "x", "tame" -> "0"))
      assertTrue(
        missing.exists(_.contains("缺键 exp")),
        unknown.exists(_.contains("不认识的键「expp」")),
        dup.exists(_.contains("键 drop 写了 2 行")),
        notNum.exists(_.contains("不是整数")),
        tooBig.exists(_.contains("超出允许范围")),
        both.size == 2
      )
    },
    test("技能伤害比例表：列名不对、格子不是数、超范围、技能名不在游戏数据里都不要") {
      val badCol   = errs(spellVs(_.replace("\t动物\t", "\t野兽\t")))
      val notNum   = errs(spellVs(_ + "火球术\t\t一百五\n"))
      val negative = errs(spellVs(_ + "火球术\t\t-5\n"))
      val tooMany  = errs(spellVs(_ + "火球术\t1\t2\t3\t4\t备注\t多一格\n"))
      val typo     = Tables.load(spellVs(_ + "雷电数\t\t200\n"), catalog).left.getOrElse(Nil)
      assertTrue(
        badCol.exists(_.contains("列名要是")),
        notNum.exists(_.contains("不是整数")),
        negative.exists(_.contains("超出允许范围")),
        tooMany.exists(_.contains("有 7 格")),
        typo == List("spell-vs.tsv：游戏数据里没有技能「雷电数」")
      )
    },
    test("缺表、多出不认识的表都不要") {
      assertTrue(
        errs(good - SpellVsTable.File) == List("缺表 spell-vs.tsv"),
        errs(good.updated("rate.tsv", "")).exists(_.contains("不认识的表 rate.tsv"))
      )
    },
    test("换表后规则立刻读新值，换回来复原") {
      val before  = Rates.exp
      val doubled = Tables.decode(setRate("exp", (before * 2).toString)).toOption.get
      Tuning.install(doubled)
      val during = Rates.exp
      Tuning.install(Tables.builtin)
      assertTrue(during == before * 2, Rates.exp == before)
    }
  )
