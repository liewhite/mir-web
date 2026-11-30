package mir.tuning

import mir.data.Catalog

import scala.collection.mutable.ListBuffer

/**
 * 本服的数值表（#1452，用户 11-30 定「机制 + 表」）：公式和行为留在代码里，代码按标签查表；表是叠在原版 1.76 数据（game.json）上的调整层。
 * 表的原文在仓库 `tables/` 下（一张表一个 .tsv），编译时嵌进程序当默认值（Builtin）；线上服务端可以不重启换一份（mir176ctl tables，见 deploy/jvm/tables.sh），
 * 换的时候先整份解码、校验，有一处不对就整份不要、接着用旧的。客户端登录时从服务端拿同一份原文（ServerMsg.Tables），说明和面板跟着变。
 * 加一张表：写一个解码器（照 GlobalRates / SpellVsTable / JobTable），在 Tables 里加一个字段、在 FileNames 和 Tables.decode 里接上，tables/ 下放文件。
 */
final case class Tables(
    files: Map[String, String],
    rates: GlobalRates,
    spellVs: SpellVsTable,
    jobs: JobTable,
    ranks: MonsterRanks,
    tiers: TierTable,
    pets: PetTable,
    shield: ShieldTable,
    refine: RefineTable,
    blessOil: BlessOilTable,
    gearTiers: GearTierTable,
    bots: BotTable
):
  /** 这只怪所在档位的规则 */
  def tierOf(m: mir.core.MonsterName): TierRule = tiers(ranks(m))

object Tables:
  /** 一份表必须正好是这些文件 */
  val FileNames: Set[String] = Set(GlobalRates.File, SpellVsTable.File, JobTable.File, MonsterRanks.File, TierTable.File, PetTable.File, ShieldTable.File,
    RefineTable.File, BlessOilTable.File, GearTierTable.File, BotTable.File)

  /** 整份解码：文件不多不少、每张都解得开才算数；错误一次列全。 */
  def decode(files: Map[String, String]): Either[List[String], Tables] =
    val extra = files.keySet.diff(FileNames).toList.sorted.map(f => s"不认识的表 $f（文件名写错了？）")
    def table[A](f: String, dec: Sheet => Either[List[String], A]): Either[List[String], A] =
      files.get(f).toRight(List(s"缺表 $f")).flatMap(Sheet.parse(f, _)).flatMap(dec)
    val rates   = table(GlobalRates.File, GlobalRates.decode)
    val spellVs = table(SpellVsTable.File, SpellVsTable.decode)
    val jobs    = table(JobTable.File, JobTable.decode)
    val ranks   = table(MonsterRanks.File, MonsterRanks.decode)
    val tiers   = table(TierTable.File, TierTable.decode)
    val pets    = table(PetTable.File, PetTable.decode)
    val shield  = table(ShieldTable.File, ShieldTable.decode)
    val refine  = table(RefineTable.File, RefineTable.decode)
    val oil     = table(BlessOilTable.File, BlessOilTable.decode)
    val gear    = table(GearTierTable.File, GearTierTable.decode)
    val bots    = table(BotTable.File, BotTable.decode)
    val errs    = extra ++ List(rates, spellVs, jobs, ranks, tiers, pets, shield, refine, oil, gear, bots).flatMap(_.left.getOrElse(Nil))
    if errs.nonEmpty then Left(errs)
    else
      for r <- rates; s <- spellVs; j <- jobs; k <- ranks; t <- tiers; p <- pets; m <- shield; w <- refine; o <- oil; g <- gear; b <- bots
      yield Tables(files, r, s, j, k, t, p, m, w, o, g, b)

  /** 和游戏数据对一遍（表里写的技能名、怪名、装备名在 game.json 里有）；空表示没问题。 */
  def check(t: Tables, catalog: Catalog): List[String] =
    SpellVsTable.check(t.spellVs, catalog) ++ MonsterRanks.check(t.ranks, catalog) ++ GearTierTable.check(t.gearTiers, catalog)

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

/** 百分比：v × pct%，四舍五入（和原来代码里的 floor(v × 倍数 + 0.5) 一样，但用整数算，没有小数尾差）；100% 原样。 */
object Percent:
  def of(v: Int, pct: Int): Int =
    if pct == 100 then v else Math.floorDiv(v.toLong * pct * 2 + 100, 200L).toInt

/** 键值表的读法：边读边记错，最后一起报。 */
private final class Reader:
  private val errs = ListBuffer.empty[String]
  def take[A](e: Either[String, A], fallback: A): A = e.fold(x => { errs += x; fallback }, identity)
  def fail(e: String): Unit = errs += e
  def result[A](a: => A): Either[List[String], A] = if errs.isEmpty then Right(a) else Left(errs.toList)
