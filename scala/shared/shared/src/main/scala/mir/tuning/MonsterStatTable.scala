package mir.tuning

import mir.core.MonsterName
import mir.data.{Catalog, MonsterDef, Span}

/**
 * 怪物属性表 monsters.tsv 能改的一项（#1533）：列名、允许范围、怎么从游戏数据的怪上读、怎么写回去。
 * 防、魔防在游戏数据里是上下限一样的一对（build_data.py 写 [AC, AC]），表里写一个数、上下限一起改。
 */
enum MonsterStat(val column: String, val lo: Int, val hi: Int, val get: MonsterDef => Int, val set: (MonsterDef, Int) => MonsterDef):
  case Level    extends MonsterStat("等级", 1, 1000, _.level, (d, v) => d.copy(level = v))
  case Exp      extends MonsterStat("经验", 0, 100_000_000, _.exp, (d, v) => d.copy(exp = v))
  case Hp       extends MonsterStat("血", 1, 100_000_000, _.hp, (d, v) => d.copy(hp = v))
  case Ac       extends MonsterStat("防", 0, 100_000, _.ac.hi, (d, v) => d.copy(ac = Span(v, v)))
  case Mac      extends MonsterStat("魔防", 0, 100_000, _.mac.hi, (d, v) => d.copy(mac = Span(v, v)))
  case DcLo     extends MonsterStat("攻下限", 0, 1_000_000, _.dc.lo, (d, v) => d.copy(dc = d.dc.copy(lo = v)))
  case DcHi     extends MonsterStat("攻上限", 0, 1_000_000, _.dc.hi, (d, v) => d.copy(dc = d.dc.copy(hi = v)))
  case Hit      extends MonsterStat("准确", 0, 10_000, _.hit, (d, v) => d.copy(hit = v))
  case Agility  extends MonsterStat("敏捷", 0, 10_000, _.speed, (d, v) => d.copy(speed = v))
  case AttackMs extends MonsterStat("出手间隔毫秒", 100, 60_000, _.attackSpeed, (d, v) => d.copy(attackSpeed = v))
  case WalkMs   extends MonsterStat("走路间隔毫秒", 0, 60_000, _.walkSpeed, (d, v) => d.copy(walkSpeed = v))

/** 一种怪在表里写了的那几项；没写（空格子）的照游戏数据。 */
final case class MonsterStats(values: Map[MonsterStat, Int]):
  def applyTo(d: MonsterDef): MonsterDef = MonsterStat.values.foldLeft(d)((acc, s) => values.get(s).fold(acc)(s.set(acc, _)))

/**
 * 怪物属性表 monsters.tsv（#1533）：怪名（game.json 里的名字）→ 本服的属性，盖掉游戏数据（game.json）里同名怪的那几项；
 * 没写的怪、空格子照游戏数据。`Catalog.monster` 查怪时套上它，所以刷怪、宝宝、图鉴、怪物信息都读同一份；
 * 换表后新刷出来的怪按新数，已经在地图上的不回改（Monster 出生时拿走一份 MonsterDef）。
 */
final case class MonsterStatTable(rows: Map[MonsterName, MonsterStats]):
  def apply(d: MonsterDef): MonsterDef = rows.get(d.name).fold(d)(_.applyTo(d))

object MonsterStatTable:
  val File = "monsters.tsv"
  private val NameCol = "怪名"
  val Columns: Vector[String] = NameCol +: MonsterStat.values.toVector.map(_.column)

  def decode(s: Sheet): Either[List[String], MonsterStatTable] =
    val r = Reader()
    if s.dataColumns != Columns then
      r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    s.rows.groupBy(_(NameCol)).collect { case (k, rows) if rows.size > 1 => r.fail(s"$File：怪 $k 写了 ${rows.size} 行（第 ${rows.map(_.line).mkString("、")} 行）") }
    val rows = s.rows.flatMap { row =>
      if row(NameCol).isEmpty then r.fail(s"$File 第 ${row.line} 行：怪名是空的")
      val values = MonsterStat.values.toList.flatMap { st =>
        Option.when(row(st.column).nonEmpty)(st -> r.take(Sheet.int(row, File, st.column, st.lo, st.hi), st.lo.toLong).toInt)
      }.toMap
      if values.isEmpty then r.fail(s"$File 第 ${row.line} 行：${row(NameCol)} 一项都没写（照游戏数据就删掉这行）")
      Some(MonsterName(row(NameCol)) -> MonsterStats(values))
    }.toMap
    r.result(MonsterStatTable(rows))

  /** 怪名在游戏数据里有；套上之后攻击下限不大于上限（只写了一头时和游戏数据的另一头比）。 */
  def check(t: MonsterStatTable, catalog: Catalog): List[String] =
    t.rows.toList.sortBy(_._1.value).flatMap { (n, st) =>
      catalog.monstersByName.get(n) match
        case None => List(s"$File：游戏数据里没有怪「${n.value}」")
        case Some(d) =>
          val dc = st.applyTo(d).dc
          if dc.lo > dc.hi then List(s"$File：${n.value} 攻下限 ${dc.lo} 大于攻上限 ${dc.hi}") else Nil
    }
