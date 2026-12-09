package mir.tuning

import mir.data.Catalog

/**
 * 人机阵营对另一边的态度（camps.tsv 的「玩家」「野怪」「守卫」三列，#1743）：两边互相一样（守卫那列只管守卫对它，谁都不打守卫）。
 *  - Hostile 敌对：见了就打；
 *  - Provoked 挨打还手：平时不打，对方 30 秒内打过自己就还手；
 *  - Peaceful 互不相干：不打，挨了打也不还手。
 * 怎么折成阵营对阵营的敌我在 mir.rules.Side.stance。
 */
enum CampAttitude(val label: String):
  case Hostile  extends CampAttitude("敌对")
  case Provoked extends CampAttitude("挨打还手")
  case Peaceful extends CampAttitude("互不相干")

/**
 * 一个人机阵营（camps.tsv 的一行，#1743）：name 阵营名（人机档表「阵营」引用）；players、wild 和玩家一边（玩家和他们的随从）、野怪的态度；
 * guards 守卫对它的态度；shunsSafeZone 不进安全区（不走进去、和安全区里的谁都互相打不着，#1737、#1740）。
 * 有主人的人机（雇佣兵）不看自己的阵营，跟主人站一边（同宝宝）。
 */
final case class BotCamp(name: String, players: CampAttitude, wild: CampAttitude, guards: CampAttitude, shunsSafeZone: Boolean)

/**
 * 人机阵营表 camps.tsv：一行一个阵营，至少一行。线上换表不许删、改名已有的阵营（在场人机和它们的宝宝认名字，#1747），
 * 所以在场的人机总查得到；查不到（不该有）由调用方明说怎么算（mir.rules.Side），不再静默按第一行。
 * 第一行是测试里没定档的人机站的阵营（fallback）。
 */
final case class CampTable(rows: Vector[BotCamp]):
  def apply(name: String): Option[BotCamp] = rows.find(_.name == name)
  def has(name: String): Boolean           = rows.exists(_.name == name)
  /** 没定档的人机（测试里放的）站的阵营名 */
  def fallback: String = rows.head.name

object CampTable extends TableOf[CampTable]:
  val File = "camps.tsv"
  private val NameCol   = "阵营"
  private val PlayerCol = "玩家"
  private val WildCol   = "野怪"
  private val GuardCol  = "守卫"
  private val SafeCol   = "安全区"
  private val Enter     = "进"
  private val Shun      = "不进"
  val Columns: Vector[String] = Vector(NameCol, PlayerCol, WildCol, GuardCol, SafeCol)

  def decode(s: Sheet): Either[List[String], CampTable] =
    val r = Reader()
    if s.dataColumns != Columns then r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    s.rows.groupBy(_(NameCol)).collect { case (k, rows) if rows.size > 1 => r.fail(s"$File：阵营 $k 写了 ${rows.size} 行（第 ${rows.map(_.line).mkString("、")} 行）") }
    val rows = s.rows.flatMap { row =>
      val at = s"$File 第 ${row.line} 行"
      def attitude(col: String) = CampAttitude.values.find(_.label == row(col))
        .toRight(s"$at「$col」：要写${CampAttitude.values.map(_.label).mkString("、")}之一，现在是「${row(col)}」")
      val parsed = for
        name    <- Either.cond(row(NameCol).nonEmpty, row(NameCol), s"$at：「$NameCol」是空的")
        players <- attitude(PlayerCol)
        wild    <- attitude(WildCol)
        guards  <- attitude(GuardCol)
        shun    <- row(SafeCol) match
          case Shun  => Right(true)
          case Enter => Right(false)
          case raw   => Left(s"$at「$SafeCol」：要写「$Enter」或「$Shun」，现在是「$raw」")
      yield BotCamp(name, players, wild, guards, shun)
      parsed.fold(e => { r.fail(e); None }, Some(_))
    }
    if rows.isEmpty then r.fail(s"$File：至少要写一行")
    r.result(CampTable(rows))

  /**
   * 守点、巡逻、游荡的站点人机和试炼房对手（挑目标用守点警戒 mir.world.Sentry）只认玩家一边、挨了野怪的打也不还手（#1862）；
   * 而「野怪」列的态度两边对称，写成敌对、挨打还手会让野怪打它们、它们站着挨打。所以这些人机用的阵营「野怪」只许「互不相干」；
   * 真要人机打怪得另改挑目标的代码。
   */
  override def verify(t: Tables, catalog: Catalog): List[String] =
    val users = t.botSpots.rows.map(sp => sp.rank -> s"${BotSpotTable.File} 的站点人机").distinct ++
      t.trials.rows.values.map(tr => tr.foe -> s"${TrialTable.File} 的试炼对手").toVector.distinct
    val held = users.flatMap { case (rank, where) => t.botRanks(rank).map(rk => rk.camp -> s"$where「$rank」") }
    t(this).rows.toList.filter(_.wild != CampAttitude.Peaceful).flatMap { c =>
      held.filter(_._1 == c.name).map(_._2).distinct match
        case Vector() => Nil
        case who =>
          List(s"$File：阵营「${c.name}」的「$WildCol」只能写「${CampAttitude.Peaceful.label}」：${who.mkString("、")}用这个阵营，" +
            s"它们挑目标只认玩家一边、挨了野怪的打也不还手，写「${c.wild.label}」会让野怪打它们、它们站着挨打（#1862）")
    }

  /** 线上换表不许删、改名已有的阵营（#1747）：在场的人机（站点、试炼对手、赏金猎人）和它们的宝宝认阵营名，删了就查不到 */
  override def swapErrors(current: Tables, next: Tables): List[String] =
    current.camps.rows.map(_.name).filterNot(next.camps.has).toList
      .map(n => s"$File：线上换表不能删掉或改名阵营「$n」（在场的人机认这个名字），要改先发版")
