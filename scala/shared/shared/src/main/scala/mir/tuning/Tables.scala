package mir.tuning

import mir.data.Catalog

import scala.collection.mutable.ListBuffer

/**
 * 本服的数值表（#1452，用户 11-30 定「机制 + 表」）：公式和行为留在代码里，代码按标签查表；表是叠在原版 1.76 数据（game.json）上的调整层。
 * 表的原文在仓库 `tables/` 下（一张表一个 .tsv），编译时嵌进程序当默认值（Builtin）；线上服务端可以不重启换一份（mir176ctl tables，见 deploy/jvm/tables.sh），
 * 换的时候先整份解码、校验，有一处不对就整份不要、接着用旧的。客户端登录时从服务端拿同一份原文（ServerMsg.Tables），说明和面板跟着变。
 * 加一张表：写一个解码器（照 GlobalRates / SpellVsTable），在 Tables 里加一个字段、在 Tables.decode 里接上，tables/ 下放文件。
 */
final case class Tables(files: Map[String, String], rates: GlobalRates, spellVs: SpellVsTable)

object Tables:
  /** 一份表必须正好是这些文件 */
  val FileNames: Set[String] = Set(GlobalRates.File, SpellVsTable.File)

  /** 整份解码：文件不多不少、每张都解得开才算数；错误一次列全。 */
  def decode(files: Map[String, String]): Either[List[String], Tables] =
    val missing = FileNames.diff(files.keySet).toList.sorted.map(f => s"缺表 $f")
    val extra   = files.keySet.diff(FileNames).toList.sorted.map(f => s"不认识的表 $f（文件名写错了？）")
    def sheet(f: String) = Sheet.parse(f, files.getOrElse(f, ""))
    val rates   = sheet(GlobalRates.File).flatMap(GlobalRates.decode)
    val spellVs = sheet(SpellVsTable.File).flatMap(SpellVsTable.decode)
    (missing ++ extra, rates, spellVs) match
      case (Nil, Right(r), Right(s)) => Right(Tables(files, r, s))
      case (head, r, s) =>
        val errs = if missing.nonEmpty then head else head ++ r.left.getOrElse(Nil) ++ s.left.getOrElse(Nil)
        Left(errs)

  /** 和游戏数据对一遍（表里写的技能名、怪名在 game.json 里有）；空表示没问题。 */
  def check(t: Tables, catalog: Catalog): List[String] = SpellVsTable.check(t.spellVs, catalog)

  /** 解码再对游戏数据：服务端开服、重载时用 */
  def load(files: Map[String, String], catalog: Catalog): Either[List[String], Tables] =
    decode(files).flatMap(t => check(t, catalog) match
      case Nil  => Right(t)
      case errs => Left(errs))

  /** 编译进程序的那份（仓库 tables/）；解不开说明仓库里的表写坏了，测试会先报 */
  lazy val builtin: Tables =
    decode(Builtin.files).fold(e => throw IllegalStateException(s"内置数值表解不开：${e.mkString("；")}"), identity)

/**
 * 现在生效的数值表。服务端在游戏线程两步之间换（GameServer 执行重载指令时），客户端收到 ServerMsg.Tables 时换；
 * 换的是整份引用，读的人要么看到旧的、要么看到新的。新算的伤害、新掉落、新刷的怪用新值，已经刷出来的怪不回改。
 */
object Tuning:
  @volatile private var now: Tables = Tables.builtin
  def current: Tables = now
  def install(t: Tables): Unit = now = t

/** 键值表的读法：边读边记错，最后一起报。 */
private final class Reader:
  private val errs = ListBuffer.empty[String]
  def take[A](e: Either[String, A], fallback: A): A = e.fold(x => { errs += x; fallback }, identity)
  def fail(e: String): Unit = errs += e
  def result[A](a: => A): Either[List[String], A] = if errs.isEmpty then Right(a) else Left(errs.toList)

/**
 * 全局倍率表 rates.tsv：纵轴是键，一列值。键由代码认，不能增删（少了一个就整份不要，免得删错一行经验变回原版 1 倍）。
 * 各键的意思、谁哪天定的写在表的说明、备注列里。
 */
final case class GlobalRates(
    /** 打怪经验倍数 */
    exp: Int,
    /** 掉落概率倍数（所有怪、所有物品），最高 100% */
    drop: Int,
    /** 技能每级要的熟练度除以这个数（向上取整、至少 1） */
    skillTrain: Int,
    /** 诱惑之光收服概率倍数，最高 100% */
    tame: Int,
    /** 打死一只怪最多掉几件物品（金币不算；一叠可叠物算一件） */
    maxDropsPerKill: Int,
    /** 怪掉的东西只给归属者和他的队友捡的时间（毫秒） */
    lootWardMs: Long,
    /** 召唤骷髅没仗打、往主人身边赶时每格最多多少毫秒 */
    petCatchUpMs: Int
)

object GlobalRates:
  val File = "rates.tsv"
  private val KeyCol   = "键"
  private val ValueCol = "值"
  /** 键 → 允许范围 */
  private val Ranges: Vector[(String, (Long, Long))] = Vector(
    "exp"             -> (1L, 100_000L),
    "drop"            -> (1L, 1_000L),
    "skillTrain"      -> (1L, 10_000L),
    "tame"            -> (1L, 1_000L),
    "maxDropsPerKill" -> (1L, 100L),
    "lootWardMs"      -> (0L, 3_600_000L),
    "petCatchUpMs"    -> (100L, 5_000L)
  )

  def decode(s: Sheet): Either[List[String], GlobalRates] =
    val r = Reader()
    if s.dataColumns != Vector(KeyCol, ValueCol) then r.fail(s"$File：列名要是「$KeyCol、$ValueCol」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    val byKey = s.rows.groupBy(_(KeyCol))
    byKey.collect { case (k, rows) if rows.size > 1 => r.fail(s"$File：键 $k 写了 ${rows.size} 行（第 ${rows.map(_.line).mkString("、")} 行）") }
    val known = Ranges.map(_._1).toSet
    byKey.keys.filterNot(known).toList.sorted.foreach(k => r.fail(s"$File：不认识的键「$k」"))
    def int(k: String): Long =
      val (lo, hi) = Ranges.find(_._1 == k).map(_._2).getOrElse((0L, 0L))
      byKey.get(k).flatMap(_.headOption) match
        case None      => r.fail(s"$File：缺键 $k"); lo
        case Some(row) => r.take(Sheet.int(row, File, ValueCol, lo, hi), lo)
    val rates = GlobalRates(
      exp = int("exp").toInt,
      drop = int("drop").toInt,
      skillTrain = int("skillTrain").toInt,
      tame = int("tame").toInt,
      maxDropsPerKill = int("maxDropsPerKill").toInt,
      lootWardMs = int("lootWardMs"),
      petCatchUpMs = int("petCatchUpMs").toInt
    )
    r.result(rates)

/** 技能打到的对象是哪一类（技能伤害比例表的横轴）。怎么归类见 SpellRules.versusOf。 */
enum Versus(val label: String):
  /** 不属于下面几类的怪 */
  case Common extends Versus("普通")
  /** 不死系（数据表 Undead） */
  case Undead extends Versus("不死")
  /** 鸡、鹿、羊、狼（数据表 Race 51～53） */
  case Animal extends Versus("动物")
  /** 玩家角色（PK） */
  case Human extends Versus("人物")

/**
 * 技能伤害比例表 spell-vs.tsv：纵轴技能名（game.json 里的名字），横轴打到的对象类别（Versus），格子是百分比，空格子 = 100%（照原版）。
 * 魔法打中一个对象时，威力（扣魔防前）乘这一格的百分比、四舍五入（SpellCtx.hitMagic）。
 */
final case class SpellVsTable(pct: Map[String, Map[Versus, Int]]):
  def percent(skill: String, vs: Versus): Int = pct.get(skill).flatMap(_.get(vs)).getOrElse(100)

  /** 威力乘比例，四舍五入；100% 原样 */
  def apply(skill: String, vs: Versus, power: Int): Int = percent(skill, vs) match
    case 100 => power
    case p   => ((power.toLong * p + 50) / 100).toInt

  /** 这个技能不是 100% 的格子（说明里列出来），按横轴顺序 */
  def specials(skill: String): List[(Versus, Int)] =
    Versus.values.toList.flatMap(v => Option(percent(skill, v)).filter(_ != 100).map(v -> _))

object SpellVsTable:
  val File = "spell-vs.tsv"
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
    r.result(SpellVsTable(pct.filter(_._2.nonEmpty)))

  def check(t: SpellVsTable, catalog: Catalog): List[String] =
    val names = catalog.data.skills.map(_.name).toSet
    t.pct.keys.filterNot(names).toList.sorted.map(n => s"$File：游戏数据里没有技能「$n」")
