package mir.tuning

import mir.core.SkillId
import mir.data.{Catalog, ItemKind, SkillDef, SkillTiers, Span}
import mir.model.Job

/**
 * 技能表 magic.tsv：游戏里每一个技能一行（#1763 起是技能的唯一来源，游戏数据 game.json 里不再读技能；
 * 1.76 的 33 个照原版数据表原样搬来）。`Catalog.skill` 查的就是这里，写法见表头。
 */
final case class SkillTable(all: Vector[SkillDef]):
  private lazy val byId: Map[SkillId, SkillDef]   = all.map(d => d.id -> d).toMap
  private lazy val byName: Map[String, SkillDef]  = all.map(d => d.name -> d).toMap
  def skill(id: SkillId): Option[SkillDef]        = byId.get(id)
  def named(name: String): Option[SkillDef]       = byName.get(name)

object SkillTable extends TableOf[SkillTable]:
  val File = "magic.tsv"

  override def verify(t: Tables, catalog: Catalog): List[String] = books(t.skillDefs, t.items)
  override def swapErrors(current: Tables, next: Tables): List[String] = dropped(current.skillDefs, next.skillDefs)

  /** 一个整数列：列名、允许范围 */
  private enum Num(val column: String, val lo: Int, val hi: Int):
    case Id     extends Num("编号", 1, 10_000)
    case Effect extends Num("特效", 0, 10_000)
    case Spell  extends Num("耗蓝", 0, 10_000)
    case Def    extends Num("附加耗蓝", 0, 10_000)
    case Need1  extends Num("一级等级", 0, 1000)
    case Need2  extends Num("二级等级", 0, 1000)
    case Need3  extends Num("三级等级", 0, 1000)
    case Train1 extends Num("一级熟练度", 0, 10_000_000)
    case Train2 extends Num("二级熟练度", 0, 10_000_000)
    case Train3 extends Num("三级熟练度", 0, 10_000_000)
    case Delay  extends Num("间隔", 0, 600_000)

  private val NameCol  = "技能"
  private val JobCol   = "职业"
  private val PowerCol = "威力"
  private val DefCol   = "附加威力"

  val Columns: Vector[String] =
    Vector(Num.Id.column, NameCol, JobCol, Num.Effect.column, Num.Spell.column, Num.Def.column, PowerCol, DefCol,
      Num.Need1.column, Num.Need2.column, Num.Need3.column, Num.Train1.column, Num.Train2.column, Num.Train3.column, Num.Delay.column)

  private val Jobs: Map[String, Job] = Job.values.map(j => j.label -> j).toMap

  def decode(s: Sheet): Either[List[String], SkillTable] =
    val r = Reader()
    if s.dataColumns != Columns then
      r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    def dups(col: String) =
      s.rows.groupBy(_(col)).collect { case (k, rows) if rows.size > 1 => r.fail(s"$File：$col $k 写了 ${rows.size} 行（第 ${rows.map(_.line).mkString("、")} 行）") }
    dups(NameCol)
    dups(Num.Id.column)
    def num(row: Sheet.Row, n: Num): Int = r.take(Sheet.int(row, File, n.column, n.lo, n.hi), n.lo.toLong).toInt
    def span(row: Sheet.Row, col: String): Span =
      ItemTable.span(row(col)).filter(_ => row(col).nonEmpty).getOrElse {
        r.fail(s"$File 第 ${row.line} 行「$col」：要写「下限-上限」，现在是「${row(col)}」"); Span.zero
      }
    val skills = s.rows.map { row =>
      if row(NameCol).isEmpty then r.fail(s"$File 第 ${row.line} 行：技能名是空的")
      val job = Jobs.getOrElse(row(JobCol), {
        r.fail(s"$File 第 ${row.line} 行「$JobCol」：只能写${Jobs.keys.mkString("、")}，现在是「${row(JobCol)}」"); Job.Warrior
      })
      val need = SkillTiers(num(row, Num.Need1), num(row, Num.Need2), num(row, Num.Need3))
      if !(need.lv1 <= need.lv2 && need.lv2 <= need.lv3) then r.fail(s"$File 第 ${row.line} 行：一级、二级、三级等级要从小到大")
      SkillDef(
        id = SkillId(num(row, Num.Id)),
        name = row(NameCol),
        job = job,
        effect = num(row, Num.Effect),
        spell = num(row, Num.Spell),
        power = span(row, PowerCol),
        defSpell = num(row, Num.Def),
        defPower = span(row, DefCol),
        needLevel = need,
        train = SkillTiers(num(row, Num.Train1), num(row, Num.Train2), num(row, Num.Train3)),
        delay = num(row, Num.Delay)
      )
    }
    r.result(SkillTable(skills))

  /**
   * 物品表里每本技能书都对得上一个技能：书名就是技能名（学书时按名字找技能，PlayerOps），
   * 书上写的职业是这个技能的职业、「N级」是这个技能的一级等级。
   */
  def books(t: SkillTable, items: ItemTable): List[String] =
    items.all.toList.flatMap { it =>
      it.kind match
        case ItemKind.Book(job, lv) =>
          t.named(it.name.value) match
            case None => List(s"$File：物品表 ${ItemTable.File} 里的技能书「${it.name.value}」这里没有同名技能")
            case Some(d) =>
              job.filter(_ != d.job).map(j => s"$File：技能书「${it.name.value}」写的是${j.label}，技能是${d.job.label}的").toList ++
                Option.when(lv != d.needLevel.lv1)(s"$File：技能书「${it.name.value}」写 $lv 级，技能的一级等级是 ${d.needLevel.lv1}").toList
        case _ => Nil
    }

  /**
   * 线上换表时不能删掉已有的技能、不能改名（存档记编号、技能书按名字找技能），也不能改职业
   * （#1775：已经学了的人会带着别的职业的技能，技能书也对不上）。
   */
  def dropped(current: SkillTable, next: SkillTable): List[String] =
    current.all.toList.flatMap { d =>
      next.skill(d.id) match
        case None                       => Some(s"$File：换表不能删掉已有的技能「${d.name}」（编号 ${d.id.value}，玩家可能学了；要删先发版处理存档）")
        case Some(n) if n.name != d.name => Some(s"$File：换表不能把技能 ${d.id.value}「${d.name}」改名成「${n.name}」（技能书按名字找技能）")
        case Some(n) if n.job != d.job   => Some(s"$File：换表不能把技能「${d.name}」从${d.job.label}改成${n.job.label}（已经学了的人会带着别的职业的技能）")
        case _                          => None
    }
