package mir.tuning

/**
 * 强化一项属性升到某一点的要求（forge.tsv 的一行，#1661，用户 12-04 20:59 定门槛制）：首饰点数不到 minPoints 不能强化；
 * 到 minPoints 是 minChance，到 fullPoints 及以上是 fullChance，中间按点数线性算（规则见 mir.rules.Forge）；倒退率 minBack/fullBack 同样算
 * （用户 12-04 21:19 定每一级有概率倒退、小于成功概率）。成功率、倒退率按万分之存（表里写百分数，最多两位小数）。
 */
final case class ForgeStep(minPoints: Int, fullPoints: Int, minChance: Int, fullChance: Int, minBack: Int, fullBack: Int)

/** 强化表 forge.tsv：每种属性从升到第 1 点起连续写，写到哪点就最多强化到哪点 */
final case class ForgeTable(steps: Map[UpgradeStat, Vector[ForgeStep]]):
  /** 这项升到第 level 点（从 1 起）的要求；没写（到头了）为 None */
  def step(s: UpgradeStat, level: Int): Option[ForgeStep] = steps(s).lift(level - 1)
  /** 这项最多强化到第几点 */
  def maxLevel(s: UpgradeStat): Int = steps(s).size

object ForgeTable extends TableOf[ForgeTable]:
  val File = "forge.tsv"
  private val StatCol    = "属性"
  private val LevelCol   = "升到第几点"
  private val MinCol     = "首饰门槛点数"
  private val FullCol    = "首饰满额点数"
  private val MinPctCol  = "门槛成功率%"
  private val FullPctCol = "满额成功率%"
  private val MinBackCol  = "门槛倒退率%"
  private val FullBackCol = "满额倒退率%"
  private val Columns    = Vector(StatCol, LevelCol, MinCol, FullCol, MinPctCol, FullPctCol, MinBackCol, FullBackCol)
  private val MaxLevel   = 100
  private val MaxPoints  = 10_000L

  def decode(s: Sheet): Either[List[String], ForgeTable] =
    val r = Reader()
    if s.dataColumns != Columns then
      r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    val labels = UpgradeStat.values.map(_.label).toSet
    s.rows.filterNot(row => labels(row(StatCol))).foreach(row => r.fail(s"$File 第 ${row.line} 行「$StatCol」：「${row(StatCol)}」不认识，要是 ${UpgradeStat.values.map(_.label).mkString("、")} 之一"))
    val steps = UpgradeStat.values.toSeq.map { st =>
      val sub = s.copy(rows = s.rows.filter(_(StatCol) == st.label))
      st -> Sheet.ladder(sub, s"$File「${st.label}」", LevelCol, from = 1, upTo = MaxLevel, r) { row =>
        def int(col: String): Int = r.take(Sheet.int(row, File, col, 1, MaxPoints), 1L).toInt
        def pct(col: String): Int = r.take(Sheet.hundredths(row, File, col, 0, Percent.Whole), 0)
        val step = ForgeStep(int(MinCol), int(FullCol), pct(MinPctCol), pct(FullPctCol), pct(MinBackCol), pct(FullBackCol))
        if step.fullPoints < step.minPoints then r.fail(s"$File 第 ${row.line} 行：「$FullCol」${step.fullPoints} 小于「$MinCol」${step.minPoints}")
        if step.fullChance < step.minChance then r.fail(s"$File 第 ${row.line} 行：「$FullPctCol」小于「$MinPctCol」")
        if step.minBack > step.minChance || step.fullBack > step.fullChance then
          r.fail(s"$File 第 ${row.line} 行：倒退率不能大于同一端的成功率（用户 12-04 21:19 定倒退概率要小于成功概率）")
        if step.minChance + step.minBack > Percent.Basis || step.fullChance + step.fullBack > Percent.Basis then
          r.fail(s"$File 第 ${row.line} 行：成功率加倒退率超过 100%")
        step
      }
    }.toMap
    r.result(ForgeTable(steps))

  /** forge.tsv 写到的每一点，forge-gold.tsv 都要有价钱 */
  override def verify(t: Tables, catalog: mir.data.Catalog): List[String] =
    val gold = t(ForgeGoldTable).gold.size
    t(ForgeTable).steps.toList.sortBy(_._1.ordinal).collect {
      case (st, v) if v.size > gold => s"$File：${st.label}写到第 ${v.size} 点，${ForgeGoldTable.File} 只写到第 $gold 点"
    }

/** 强化金币表 forge-gold.tsv（用户 12-04 20:59 定）：gold(i) 是升到第 i+1 点一次多少金币 */
final case class ForgeGoldTable(gold: Vector[Int])

object ForgeGoldTable extends TableOf[ForgeGoldTable]:
  val File = "forge-gold.tsv"
  private val LevelCol = "升到第几点"
  private val GoldCol  = "金币"
  private val Columns  = Vector(LevelCol, GoldCol)
  private val MaxGold  = 1_000_000_000L

  def decode(s: Sheet): Either[List[String], ForgeGoldTable] =
    val r = Reader()
    if s.dataColumns != Columns then
      r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    val gold = Sheet.ladder(s, File, LevelCol, from = 1, upTo = 100, r)(row => r.take(Sheet.int(row, File, GoldCol, 0, MaxGold), 0L).toInt)
    r.result(ForgeGoldTable(gold))
