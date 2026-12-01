package mir.tuning

import mir.core.MonsterName
import mir.data.{Catalog, MonsterDef, Span}
import mir.model.{MonsterKind, MonsterRank}

/**
 * 怪物表 monsters.tsv 能改的一项属性（#1533）：列名、允许范围、怎么从游戏数据的怪上读、怎么写回去。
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

/** 一种怪在表里写了的那几项属性；没写（空格子）的照游戏数据。 */
final case class MonsterStats(values: Map[MonsterStat, Int]):
  def applyTo(d: MonsterDef): MonsterDef = MonsterStat.values.foldLeft(d)((acc, s) => values.get(s).fold(acc)(s.set(acc, _)))

/** 怪物表里一个名单列（「是」或空着，#1535），和 boss 列互不相干 */
enum MonsterFlag(val column: String):
  /** 诱惑之光不收（按名字精确认，变体单写，见 SpellRules.isTameBarred） */
  case NoTame  extends MonsterFlag("不能诱惑")
  /** boss 现状报告和刷出、死亡日志也盯（见 Watch；boss 本来就盯），只管看得到 */
  case Watched extends MonsterFlag("boss报告")

/** 怪物表一行：档位（boss 或普通）、名单标记、类别、本服属性 */
final case class MonsterRow(rank: MonsterRank, flags: Set[MonsterFlag], kind: MonsterKind, stats: MonsterStats)

/**
 * 怪物表 monsters.tsv（#1533 属性，#1536 并入原 monster-ranks.tsv 的 boss 名单和两个名单列、monster-tiers.tsv 的 boss 走路）：
 * 怪名（game.json 里的名字，带数字后缀的变体单写）→ 是不是 boss、名单标记、本服属性；没写的怪是普通、属性照游戏数据。
 * `Catalog.monster` 查怪时套上属性，所以刷怪、宝宝、图鉴、怪物信息都读同一份；换表后新刷的怪按新数，已在地图上的不回改。
 * 用户 12-01 #1536 定：走路快慢纯看「走路间隔毫秒」（原「boss 每格最多 333」写成各 boss 的实际值），诱惑之光只看「不能诱惑」名单和血量，boss 只管看得到（提示、报告、图鉴）。
 */
final case class MonsterTable(rows: Map[MonsterName, MonsterRow]):
  /** 套上本服属性 */
  def apply(d: MonsterDef): MonsterDef = rows.get(d.name).fold(d)(_.stats.applyTo(d))
  /** 档位：没写的是普通 */
  def rankOf(m: MonsterName): MonsterRank = rows.get(m).fold(MonsterRank.Common)(_.rank)
  /** 类别（技能伤害比例、圣言术、不死系标记，#1539）：没写的是普通 */
  def kindOf(m: MonsterName): MonsterKind = rows.get(m).fold(MonsterKind.Common)(_.kind)
  /** 算 boss 的怪 */
  lazy val bosses: Set[MonsterName] = named(_.rank == MonsterRank.Boss)
  /** 某个名单列写了「是」的怪 */
  def flagged(f: MonsterFlag): Set[MonsterName] = flags(f)
  private lazy val flags: Map[MonsterFlag, Set[MonsterName]] = MonsterFlag.values.map(f => f -> named(_.flags(f))).toMap
  private def named(p: MonsterRow => Boolean): Set[MonsterName] = rows.collect { case (m, r) if p(r) => m }.toSet

object MonsterTable:
  val File = "monsters.tsv"
  private val NameCol = "怪名"
  private val BossCol = "boss"
  private val KindCol = "类别"
  private val Yes     = "是"
  val Columns: Vector[String] = Vector(NameCol, BossCol) ++ MonsterFlag.values.map(_.column) ++ Vector(KindCol) ++ MonsterStat.values.map(_.column)

  def decode(s: Sheet): Either[List[String], MonsterTable] =
    val r = Reader()
    if s.dataColumns != Columns then
      r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    s.rows.groupBy(_(NameCol)).collect { case (k, rows) if rows.size > 1 => r.fail(s"$File：怪 $k 写了 ${rows.size} 行（第 ${rows.map(_.line).mkString("、")} 行）") }
    /** 「是」或空着的格子 */
    def yes(row: Sheet.Row, col: String): Boolean = row(col) match
      case ""  => false
      case Yes => true
      case v   => r.fail(s"$File 第 ${row.line} 行「$col」：要么空着、要么写「$Yes」，现在是「$v」"); false
    /** 类别格子：空着是普通 */
    def kind(row: Sheet.Row): MonsterKind = row(KindCol) match
      case "" => MonsterKind.Common
      case v =>
        MonsterKind.values.find(_.label == v).getOrElse {
          r.fail(s"$File 第 ${row.line} 行「$KindCol」：只能写${MonsterKind.values.map(k => s"「${k.label}」").mkString("")}或空着，现在是「$v」")
          MonsterKind.Common
        }
    val rows = s.rows.map { row =>
      if row(NameCol).isEmpty then r.fail(s"$File 第 ${row.line} 行：怪名是空的")
      val rank  = if yes(row, BossCol) then MonsterRank.Boss else MonsterRank.Common
      val flags = MonsterFlag.values.filter(f => yes(row, f.column)).toSet
      val kd    = kind(row)
      val stats = MonsterStat.values.toList.flatMap { st =>
        Option.when(row(st.column).nonEmpty)(st -> r.take(Sheet.int(row, File, st.column, st.lo, st.hi), st.lo.toLong).toInt)
      }.toMap
      if rank == MonsterRank.Common && flags.isEmpty && kd == MonsterKind.Common && stats.isEmpty then
        r.fail(s"$File 第 ${row.line} 行：${row(NameCol)} 一项都没写（照游戏数据就删掉这行）")
      MonsterName(row(NameCol)) -> MonsterRow(rank, flags, kd, MonsterStats(stats))
    }.toMap
    r.result(MonsterTable(rows))

  /** 怪名在游戏数据里有；套上之后攻击下限不大于上限（只写了一头时和游戏数据的另一头比）。 */
  def check(t: MonsterTable, catalog: Catalog): List[String] =
    t.rows.toList.sortBy(_._1.value).flatMap { (n, row) =>
      catalog.monstersByName.get(n) match
        case None => List(s"$File：游戏数据里没有怪「${n.value}」")
        case Some(d) =>
          val dc = row.stats.applyTo(d).dc
          if dc.lo > dc.hi then List(s"$File：${n.value} 攻下限 ${dc.lo} 大于攻上限 ${dc.hi}") else Nil
    }
