package mir.rules

import mir.core.*
import mir.data.*
import mir.model.*
import mir.testkit.TestFiles
import zio.json.*
import zio.json.ast.Json
import zio.test.*

/**
 * 规则对照值（testdata/rules-golden.json）：移植到 Scala 时，用早期 TypeScript 单机版的规则算出的一批结果，
 * 12-01 起单机版代码已删（#1521），这份数据冻结不再重算，当回归基线用。
 * 只比公式（等级属性、物品用途/加成/要求/是否高级装备、人物最终属性）；爆率行是用户常调的数据，不在这里比（公式见 RulesSpec 爆率用例）。
 * 冻结后新加的物品不在对照里；有意改了某件老物品的规则，就把 rules-golden.json 里那一条改成新值并在提交里写明。
 */
object RulesGoldenSpec extends ZIOSpecDefault:
  private given JsonDecoder[LevelAbility] = DeriveJsonDecoder.gen
  private given JsonDecoder[ItemEffects]  = DeriveJsonDecoder.gen

  private final case class GoldenPassive(oneSword: Int, spiritSword: Int, powerHit: Int):
    def toScala: PassiveSkills =
      def lv(n: Int) = Option.when(n >= 0)(n)
      PassiveSkills(lv(oneSword), lv(spiritSword), lv(powerHit))
  private given JsonDecoder[GoldenPassive] = DeriveJsonDecoder.gen

  private final case class StatsCase(job: Int, level: Int, items: List[ItemName], passive: GoldenPassive, stats: Stats)
  private given JsonDecoder[StatsCase] = DeriveJsonDecoder.gen

  private final case class ItemCase(name: ItemName, kind: Json, effects: ItemEffects, requirement: Json, highEquip: Boolean)
  private given JsonDecoder[ItemCase] = DeriveJsonDecoder.gen

  /** 算对照值时用的倍率（只取公式用得上的几项） */
  private final case class GoldenRates(highEquipLevel: Int, warriorBody: Double, warriorHitSpeed: Int, skillTrain: Int)
  private given JsonDecoder[GoldenRates] = DeriveJsonDecoder.gen

  private final case class Golden(
      rates: GoldenRates,
      levelAbility: List[List[LevelAbility]],
      items: List[ItemCase],
      stats: List[StatsCase]
  )
  private given JsonDecoder[Golden] = DeriveJsonDecoder.gen

  private lazy val golden: Golden =
    TestFiles.rulesGolden.fromJson[Golden].fold(e => throw new AssertionError(s"rules-golden.json：$e"), identity)
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  private def job(code: Int): Job = Job.values.find(_.code == code).get

  /** 单机版没有 1.80 才有的腰带、靴子位（#1311、#1312），也没有勋章格（#1332），这几类不比。 */
  private val scalaOnly = Set(EquipSlot.Belt, EquipSlot.Boots, EquipSlot.Medal)
  private def compared(d: ItemDef): Boolean = ItemKind.of(d) match
    case ItemKind.Equip(slots) => !slots.exists(scalaOnly)
    case _                     => true

  /** 把 ItemKind 写成对照值里的 JSON 形状，好直接比。 */
  private def goldenKind(k: ItemKind): Json =
    def obj(kind: String, fields: (String, Json)*) = Json.Obj(("kind" -> Json.Str(kind)) +: fields*)
    k match
      case ItemKind.Potion(hp, mp, instant) =>
        obj("potion", "hp" -> Json.Num(hp), "mp" -> Json.Num(mp), "instant" -> Json.Bool(instant))
      case ItemKind.Scroll(e) =>
        val name = e match
          case ScrollEffect.Escape => "escape"
          case ScrollEffect.Random => "random"
          case ScrollEffect.Town   => "town"
          case ScrollEffect.Other  => "other"
          case ScrollEffect.Bless  => "other" // 单机版没做祝福油（#1320）
          case ScrollEffect.SuperBless => "other" // 单机版没有超级祝福油（#1515）
          case ScrollEffect.WeaponRepair(_) => "other" // 单机版没做修复油、战神油（#1412）
        obj("scroll", "effect" -> Json.Str(name))
      case ItemKind.Book(j, level) => obj("book", "job" -> Json.Num(j.fold(-1)(_.code)), "level" -> Json.Num(level))
      case ItemKind.Bundle(of)     => obj("bundle", "of" -> Json.Num(of))
      case ItemKind.Equip(slots)   => obj("equip", "slots" -> Json.Arr(slots.map(s => Json.Str(s.key))*))
      case ItemKind.Amulet(p) =>
        obj("amulet", "poison" -> Json.Num(p.fold(0) { case PoisonKind.Green => 1; case PoisonKind.Red => 2 }))
      case ItemKind.Material => obj("material")
      case ItemKind.Other    => obj("other")

  private def goldenRequirement(r: Requirement): Json =
    val stat = r match
      case Requirement.Level(_) => "level"
      case Requirement.Dc(_)    => "dc"
      case Requirement.Mc(_)    => "mc"
      case Requirement.Sc(_)    => "sc"
    Json.Obj("stat" -> Json.Str(stat), "value" -> Json.Num(r.value))

  /** 算对照值时的全局倍率（公式对照用；本服现在的在数值表里，可以不同） */
  private lazy val goldenRates = mir.tuning.Tables.builtin.rates.copy(
    skillTrain = golden.rates.skillTrain, highEquipLevel = golden.rates.highEquipLevel)

  /** 算对照值时的职业倍率（只有战士的攻防魔防和攻速；本服现在的在 jobs.tsv） */
  private def goldenJob(j: Job): mir.tuning.JobBonus = j match
    case Job.Warrior => mir.tuning.JobBonus(math.round(golden.rates.warriorBody * 100).toInt, 100, golden.rates.warriorHitSpeed)
    case _           => mir.tuning.JobBonus.Plain

  def spec = suite("规则与冻结的对照值一致")(
    // 熟练度、战士加成、高级装备等级 #1452 起在数值表 tables/，可以和对照值算的时候不一样；
    // 公式对照（熟练度、人物属性、是否高级装备）喂当时的倍率算
    test("技能各级熟练度是原表的 1/skillTrain（向上取整、至少 1）") {
      val fire = catalog.data.skills.find(_.name == "火球术").get
      val bad  = for
        d <- catalog.data.skills
        l <- 0 to 2
        if Rates.trainNeed(d, l, goldenRates) != math.max(1, math.ceil(d.train(l).toDouble / golden.rates.skillTrain).toInt)
      yield (d.name, l)
      assertTrue((0 to 2).map(Rates.trainNeed(fire, _, goldenRates)) == Seq(5, 15, 30), bad.isEmpty)
    },
    test("等级基础属性：三职业 1–60 级") {
      val diffs = for
        (rows, j) <- golden.levelAbility.zipWithIndex
        (want, i) <- rows.zipWithIndex
        got = Rules.levelAbility(job(j), i + 1)
        if got != want
      yield (j, i + 1, got, want)
      assertTrue(golden.levelAbility.flatten.size == 180, diffs.isEmpty)
    },
    test("每件物品的用途、加成、穿戴要求、是否高级装备") {
      val diffs = golden.items.flatMap { c =>
        catalog.item(c.name) match
        case None                     => List(s"${c.name} 数据里没有了")
        case Some(d) if !compared(d)  => Nil
        case Some(d)                  => List(
          Option.when(goldenKind(ItemKind.of(d)) != c.kind)(s"${c.name} 用途"),
          Option.when(ItemEffects.of(d) != c.effects)(s"${c.name} 加成"),
          Option.when(goldenRequirement(Requirement.of(d)) != c.requirement)(s"${c.name} 要求"),
          Option.when(Rates.isHighEquip(d, goldenRates) != c.highEquip)(s"${c.name} 高级装备")
        ).flatten
      }
      assertTrue(golden.items.size == 327, diffs.isEmpty)
    },
    test("人物最终属性：装备两件 + 被动技能") {
      val diffs = golden.stats.filter { c =>
        val effects = c.items.map(n => ItemEffects.of(catalog.item(n).get))
        Rules.computeStats(job(c.job), c.level, effects, c.passive.toScala, goldenJob(job(c.job))) != c.stats
      }
      assertTrue(golden.stats.nonEmpty, diffs.isEmpty)
    }
  )
