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
  private def spellVs(edit: String => String) = good.updated(SpellVsTable.File, edit(good(SpellVsTable.File)))

  def spec = suite("数值表（#1452）")(
    test("内置表解得开、和游戏数据对得上") {
      assertTrue(Tables.decode(good).isRight, Tables.check(Tables.builtin, catalog).isEmpty, Tables.load(good, catalog).isRight)
    },
    test("全局倍率和迁移前的代码常量一样（行为零变化）") {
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
    test("说明行、空行、Windows 换行不影响") {
      val crlf = good.view.mapValues(_.replace("\n", "\r\n") + "\n\n# 末尾说明\n").toMap
      assertTrue(Tables.decode(crlf).map(_.rates) == Right(Tables.builtin.rates))
    },
    test("全局倍率表：缺键、多键、重复键、不是数、超范围都整份不要，错误一次列全") {
      val missing = errs(rates(_.linesIterator.filterNot(_.startsWith("exp\t")).mkString("\n")))
      val unknown = errs(rates(_ + "expp\t3\n"))
      val dup     = errs(rates(_ + "drop\t30\n"))
      val notNum  = errs(rates(_.replace("drop\t20", "drop\t二十")))
      val tooBig  = errs(rates(_.replace("drop\t20", "drop\t5000")))
      val both    = errs(rates(_.replace("drop\t20", "drop\tx").replace("tame\t5", "tame\t0")))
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
      val notNum   = errs(spellVs(_.replace("雷电术\t\t150", "雷电术\t\t一百五")))
      val negative = errs(spellVs(_.replace("雷电术\t\t150", "雷电术\t\t-5")))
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
      val doubled = Tables.decode(rates(_.replace("exp\t100", "exp\t200"))).toOption.get
      val before  = Rates.exp
      Tuning.install(doubled)
      val during = Rates.exp
      Tuning.install(Tables.builtin)
      assertTrue(before == 100, during == 200, Rates.exp == 100)
    }
  )
