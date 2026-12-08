package mir.tuning

import mir.data.Catalog

/** 技能打到的对象是哪一类（技能伤害比例表的横轴）：怪按怪物表的「类别」（Versus.of），玩家是 Human。 */
enum Versus(val label: String):
  /** 不属于下面几类的怪 */
  case Common extends Versus("普通")
  /** 怪物表类别「不死」 */
  case Undead extends Versus("不死")
  /** 怪物表类别「动物」 */
  case Animal extends Versus("动物")
  /** 玩家角色（PK） */
  case Human extends Versus("人物")

object Versus:
  /** 怪按类别归到哪一栏 */
  def of(k: mir.model.MonsterKind): Versus = k match
    case mir.model.MonsterKind.Common => Common
    case mir.model.MonsterKind.Undead => Undead
    case mir.model.MonsterKind.Animal => Animal

/**
 * 技能伤害比例表 spell-vs.tsv：纵轴技能名（game.json 里的名字），横轴打到的对象类别（Versus），格子是百分比，空格子 = 100%（照原版）。
 * 魔法打中一个对象时，威力（扣魔防前）乘这一格的百分比、四舍五入（SpellCtx.hitMagic）。
 */
final case class SpellVsTable(pct: Map[String, Map[Versus, Int]]):
  def percent(skill: String, vs: Versus): Int = pct.get(skill).flatMap(_.get(vs)).getOrElse(100)

  /** 威力乘比例，四舍五入；100% 原样 */
  def apply(skill: String, vs: Versus, power: Int): Int = Percent.of(power, percent(skill, vs))

  /** 这个技能不是 100% 的格子（说明里列出来），按横轴顺序 */
  def specials(skill: String): List[(Versus, Int)] =
    Versus.values.toList.flatMap(v => Option(percent(skill, v)).filter(_ != 100).map(v -> _))

object SpellVsTable extends TableOf[SpellVsTable]:
  val File = "spell-vs.tsv"

  override def verify(t: Tables, catalog: mir.data.Catalog): List[String] = check(t.spellVs, t.skillDefs)
  private val SkillCol = "技能"

  def decode(s: Sheet): Either[List[String], SpellVsTable] =
    val r        = Reader()
    val expected = SkillCol +: Versus.values.toVector.map(_.label)
    if s.dataColumns.toSet != expected.toSet || s.dataColumns.headOption.forall(_ != SkillCol) then
      r.fail(s"$File：列名要是「${expected.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    s.rows.groupBy(_(SkillCol)).collect { case (k, rows) if rows.size > 1 => r.fail(s"$File：技能 $k 写了 ${rows.size} 行（第 ${rows.map(_.line).mkString("、")} 行）") }
    val pct = s.rows.map { row =>
      if row(SkillCol).isEmpty then r.fail(s"$File 第 ${row.line} 行：技能名是空的")
      val cells = Versus.values.toList.flatMap { v =>
        Option.when(row(v.label).nonEmpty)(v -> r.take(Sheet.int(row, File, v.label, 0, 10_000), 100L).toInt)
      }
      row(SkillCol) -> cells.toMap
    }.toMap
    r.result(SpellVsTable(pct)) // 空行也留着：技能名写错了 check 要报

  def check(t: SpellVsTable, skills: SkillTable): List[String] =
    val names = skills.all.map(_.name).toSet
    // 只有这些技能打中时乘这张表（SpellCtx.hitMagic）；别的写进来不生效，直接拒（#1452 审查）
    val aware = SpellVsTable.Aware.flatMap(s => skills.skill(s.id)).map(_.name)
    t.pct.keys.toList.sorted.flatMap { n =>
      if !names(n) then Some(s"$File：技能表 ${SkillTable.File} 里没有技能「$n」")
      else Option.unless(aware(n))(s"$File：「$n」不认这张表（只有${aware.toList.sorted.mkString("、")}认，要让别的技能认得改代码）")
    }

  /** 打中时走 SpellCtx.hitMagic、认这张表的技能 */
  val Aware: Set[mir.model.Skill] =
    import mir.model.Skill.*
    Set(FireBall, GreatFireBall, Thunder, HellFire, Lightning, FireBang, IceStorm, ThunderStorm, SoulFireBall, FrostPalm, HeavenFire, MeteorRain, BloodBite)
