package mir.tuning

import mir.core.SkillId
import mir.data.{Catalog, SkillTiers, Span}
import mir.model.Job
import mir.testkit.TestFiles
import zio.Chunk
import zio.json.*
import zio.json.ast.Json
import zio.test.*

/** 技能表 magic.tsv（#1763）：1.76 的 33 个和原来 game.json 里的逐项一样；坏表、技能书对不上、换表删改名都拒。 */
object SkillTableSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)
  private val good = Builtin.files

  private def edit(file: String)(f: String => String): Map[String, String] = good.updated(file, f(good(file)))
  private def errs(files: Map[String, String]): List[String] =
    Tables.load(files, catalog).left.getOrElse(Nil)

  def spec = suite("技能表（#1763）")(
    test("1.76 的 33 个技能和搬表前 game.json 里的逐项一样（对照值冻结在 testdata/skills-golden.json，#1775）；备注写了决定的行有意改过、跳过（#1779）") {
      val old = TestFiles.skillsGolden.fromJson[Json].toOption.flatMap(_.asArray).getOrElse(Chunk.empty)
      val rows    = good(SkillTable.File).split("\n").toList.filterNot(l => l.startsWith("#") || l.isBlank).map(_.split("\t", -1).toList)
      val noteCol = rows.head.indexOf("备注")
      val decided = rows.tail.filter(r => r.lift(noteCol).exists(_.trim.nonEmpty)).flatMap(_.headOption).flatMap(_.toIntOption).toSet
      def ints(j: Json, k: String): List[Int] = j.asObject.flatMap(_.get(k)).flatMap(_.asArray).toList.flatten.flatMap(_.asNumber).map(_.value.intValue)
      def int(j: Json, k: String): Int        = j.asObject.flatMap(_.get(k)).flatMap(_.asNumber).fold(-1)(_.value.intValue)
      val diffs = old.toList.filterNot(j => decided(int(j, "id"))).flatMap { j =>
        val id = SkillId(int(j, "id"))
        val want = Tables.builtin.skillDefs.skill(id)
        val got = for d <- want yield
          d.name == j.asObject.flatMap(_.get("name")).flatMap(_.asString).getOrElse("") &&
            d.job.code == int(j, "job") && d.effect == int(j, "effect") && d.spell == int(j, "spell") && d.defSpell == int(j, "defSpell") &&
            List(d.power.lo, d.power.hi) == ints(j, "power") && List(d.defPower.lo, d.defPower.hi) == ints(j, "defPower") &&
            List(d.needLevel.lv1, d.needLevel.lv2, d.needLevel.lv3) == ints(j, "needLevel") &&
            List(d.train.lv1, d.train.lv2, d.train.lv3) == ints(j, "train") && d.delay == int(j, "delay")
        Option.unless(got.contains(true))(s"${id.value}")
      }
      assertTrue(diffs.isEmpty, old.size == 33, noteCol > 0, Tables.builtin.skillDefs.all.take(33).map(_.id.value) == (1 to 33).toVector)
    },
    test("新技能 8 个：编号、职业、学习等级") {
      val t = Tables.builtin.skillDefs
      def at(n: String) = t.named(n).map(d => (d.id.value, d.job, d.needLevel))
      assertTrue(
        at("狮子吼").contains((41, Job.Warrior, SkillTiers(38, 41, 44))),
        at("逐日剑法").contains((56, Job.Warrior, SkillTiers(47, 50, 53))),
        at("寒冰掌").contains((44, Job.Wizard, SkillTiers(36, 39, 42))),
        at("灭天火").contains((45, Job.Wizard, SkillTiers(38, 41, 44))),
        at("流星火雨").contains((58, Job.Wizard, SkillTiers(47, 50, 53))),
        at("气功波").contains((48, Job.Taoist, SkillTiers(29, 31, 34))),
        at("无极真气").contains((50, Job.Taoist, SkillTiers(36, 39, 42))),
        at("噬血术").contains((57, Job.Taoist, SkillTiers(47, 50, 53))),
        t.named("灭天火").map(_.power).contains(Span(42, 60)),
        // 每个技能都有同名技能书（物品表），书上的等级 = 一级等级
        t.all.forall(d => catalog.item(mir.core.ItemName(d.name)).exists(_.kind == mir.data.ItemKind.Book(Some(d.job), d.needLevel.lv1)))
      )
    },
    test("坏表整份不要：列名、职业、等级顺序、威力格子、重名重号") {
      def row(f: String => String) = edit(SkillTable.File)(t => t.split("\n", -1).map(l => if l.startsWith("1\t火球术\t") then f(l) else l).mkString("\n"))
      assertTrue(
        errs(edit(SkillTable.File)(_.replace("一级等级", "等级1"))).exists(_.contains("列名要是")),
        errs(row(_.replace("\t法师\t", "\t术士\t"))).exists(_.contains("「职业」")),
        errs(row(_.replace("\t7\t11\t16\t", "\t17\t11\t16\t"))).exists(_.contains("从小到大")),
        errs(row(_.replace("\t8-8\t", "\t8\t"))).exists(_.contains("「威力」")),
        errs(edit(SkillTable.File)(_ + "1\t火球术2\t法师\t1\t4\t1\t8-8\t2-2\t7\t11\t16\t500\t1500\t3000\t600\n")).exists(_.contains("编号 1 写了 2 行"))
      )
    },
    test("技能书对不上技能：书名没有这个技能、职业不对、等级和一级等级不一样") {
      val noSkill = edit(ItemTable.File)(_.replace("\t灭天火\t技能书", "\t灭天火X\t技能书"))
      val wrongJob = edit(ItemTable.File)(_.replace("\t灭天火\t技能书 法师 38级", "\t灭天火\t技能书 道士 38级"))
      val wrongLv  = edit(ItemTable.File)(_.replace("\t灭天火\t技能书 法师 38级", "\t灭天火\t技能书 法师 40级"))
      assertTrue(
        errs(noSkill).contains("magic.tsv：物品表 items.tsv 里的技能书「灭天火X」这里没有同名技能"),
        errs(wrongJob).contains("magic.tsv：技能书「灭天火」写的是道士，技能是法师的"),
        errs(wrongLv).contains("magic.tsv：技能书「灭天火」写 40 级，技能的一级等级是 38"),
        errs(good).isEmpty
      )
    },
    test("线上换表不许删掉、改名已有技能；改数照换，规则马上读新值") {
      def swapped(f: String => String) = Tables.decode(edit(SkillTable.File)(f)).fold(e => throw AssertionError(e.mkString("；")), identity)
      val renamed = swapped(_.replace("\t灭天火\t", "\t天火\t"))
      val gone    = swapped(_.split("\n", -1).filterNot(_.startsWith("45\t")).mkString("\n"))
      val cheaper = swapped(_.replace("45\t灭天火\t法师\t34\t16\t", "45\t灭天火\t法师\t34\t8\t"))
      val rejobbed = swapped(_.replace("45\t灭天火\t法师\t", "45\t灭天火\t道士\t"))
      assertTrue(
        // #1775：改职业也拒（技能书对不上的那条 verify 另报）
        Tables.swapErrors(Tables.builtin, rejobbed) == List("magic.tsv：换表不能把技能「灭天火」从法师改成道士（已经学了的人会带着别的职业的技能）"),
        Tables.swapErrors(Tables.builtin, renamed) == List("magic.tsv：换表不能把技能 45「灭天火」改名成「天火」（技能书按名字找技能）"),
        Tables.swapErrors(Tables.builtin, gone).exists(_.contains("换表不能删掉已有的技能「灭天火」")),
        Tables.swapErrors(Tables.builtin, cheaper).isEmpty,
        Tuning.withTables(cheaper)(catalog.skill(SkillId(45)).map(_.spell)).contains(8),
        catalog.skill(SkillId(45)).map(_.spell).contains(16)
      )
    }
  )
