package mir.tuning

import mir.core.MonsterName
import mir.data.{Behavior, Catalog, Extra, GuardKind, GuardPrey, Hiding, MonsterDef, MonsterLook, Retarget, ShiftWhen, Span, Strike, Venom, Ward}
import mir.model.{MonsterKind, MonsterRank}

/** 怪物表里一个名单列（「是」或空着，#1535），和 boss 列互不相干 */
enum MonsterFlag(val column: String):
  /** 诱惑之光不收（按名字精确认，变体单写，见 SpellRules.isTameBarred） */
  case NoTame  extends MonsterFlag("不能诱惑")
  /** boss 现状报告和刷出、死亡日志也盯（见 Watch；boss 本来就盯），只管看得到 */
  case Watched extends MonsterFlag("boss报告")

/** 怪物表一行：这种怪的完整定义（属性、行为、外观），加上档位（boss 或普通）和名单标记 */
final case class MonsterRow(defn: MonsterDef, rank: MonsterRank, flags: Set[MonsterFlag])

/**
 * 怪物表 monsters.tsv：游戏里每一种怪一行、每列都写（#1540 起是怪物的唯一来源，游戏数据 game.json 里没有怪；
 * 之前是叠在 game.json 上的补丁：#1533 属性，#1536 并入 boss 名单和两个名单列，#1539 加类别）。
 * `Catalog.monster` 查的就是这里，所以刷怪、宝宝、图鉴、怪物信息都读同一份；换表后新刷的怪按新数，已在地图上的不回改。
 * 用户 12-01 #1536 定：走路快慢纯看「走路间隔毫秒」，诱惑之光只看「不能诱惑」名单和血量，boss 只管看得到（提示、报告、图鉴）。
 */
final case class MonsterTable(rows: Map[MonsterName, MonsterRow]):
  /** 这种怪的定义；表里没有就不是游戏里的怪 */
  def monster(m: MonsterName): Option[MonsterDef] = rows.get(m).map(_.defn)
  /** 档位：没写的是普通 */
  def rankOf(m: MonsterName): MonsterRank = rows.get(m).fold(MonsterRank.Common)(_.rank)
  /** 类别（技能伤害比例、圣言术、不死系标记，#1539）：不认识的怪算普通 */
  def kindOf(m: MonsterName): MonsterKind = rows.get(m).fold(MonsterKind.Common)(_.defn.kind)
  /** 算 boss 的怪 */
  lazy val bosses: Set[MonsterName] = named(_.rank == MonsterRank.Boss)
  /** 某个名单列写了「是」的怪 */
  def flagged(f: MonsterFlag): Set[MonsterName] = flags(f)
  private lazy val flags: Map[MonsterFlag, Set[MonsterName]] = MonsterFlag.values.map(f => f -> named(_.flags(f))).toMap
  private def named(p: MonsterRow => Boolean): Set[MonsterName] = rows.collect { case (m, r) if p(r) => m }.toSet

object MonsterTable extends TableOf[MonsterTable]:
  val File = "monsters.tsv"

  override def verify(t: Tables, catalog: mir.data.Catalog): List[String] = check(t.monsters, catalog)
  private val Yes = "是"

  /** 一个整数列：列名、允许范围 */
  private enum Num(val column: String, val lo: Int, val hi: Int):
    case Level    extends Num("等级", 1, 1000)
    case Exp      extends Num("经验", 0, 100_000_000)
    case Hp       extends Num("血", 1, 100_000_000)
    case Ac       extends Num("防", 0, 100_000)
    case Mac      extends Num("魔防", 0, 100_000)
    case DcLo     extends Num("攻下限", 0, 1_000_000)
    case DcHi     extends Num("攻上限", 0, 1_000_000)
    case Hit      extends Num("准确", 0, 10_000)
    case Agility  extends Num("敏捷", 0, 10_000)
    case AttackMs extends Num("出手间隔毫秒", 0, 60_000)
    case WalkMs   extends Num("走路间隔毫秒", 0, 60_000)
    case RaceImg  extends Num("画法", 0, 1000)
    case Appr     extends Num("外观", 0, 100_000)

  private val NameCol    = "怪名"
  private val DisplayCol = "显示名"
  private val BossCol    = "boss"
  private val KindCol    = "类别"
  private val SeeCol     = "看穿隐身"
  private val StrikeCol  = "出招"
  private val HideCol    = "藏身"
  private val RootedCol  = "原地不动"
  private val PassiveCol = "不主动打人"
  private val ExtraCol   = "本领"
  private val WardCol    = "免疫"
  private val RetargetCol = "换目标"
  private val GuardCol   = "守卫"
  private val PreyCol    = "守卫主动打"

  private val StatCols = List(Num.Level, Num.Exp, Num.Hp, Num.Ac, Num.Mac, Num.DcLo, Num.DcHi, Num.Hit, Num.Agility, Num.AttackMs, Num.WalkMs).map(_.column)
  val Columns: Vector[String] =
    (List(NameCol, DisplayCol, BossCol) ++ MonsterFlag.values.map(_.column) ++ List(KindCol) ++ StatCols ++
      List(SeeCol, StrikeCol, HideCol, RootedCol, PassiveCol, ExtraCol, WardCol, RetargetCol, GuardCol, PreyCol, Num.RaceImg.column, Num.Appr.column)).toVector

  /** 格子按空白分成的词 */
  private def words(cell: String): List[String] = cell.split("\\s+").toList.filter(_.nonEmpty)

  /** 词是 lo～hi 的整数 */
  private final class IntIn(lo: Int, hi: Int):
    def unapply(w: String): Option[Int] = Sheet.intText(w).map(_.toInt).filter(v => v >= lo && v <= hi)
  private val Cells   = IntIn(1, 30)
  private val Percent = IntIn(0, 100)
  private val Secs    = IntIn(1, 600)
  private val EverySecs = "每(\\d+)秒".r

  private val RareWord  = "偶尔(\\d+)/(\\d+)".r
  private val SplashWord = "溅(\\d+)".r
  private val PowerWord  = "威力(\\d+)%".r
  private val Odds       = IntIn(1, 1000)
  private val Splash     = IntIn(1, 10)
  private val PowerPct   = IntIn(1, 1000)
  private val FullPower  = 100

  /**
   * 「出招」格子；远程飞出去的东西照外观的画法（MonsterLook.missile）。
   * 「甲 偶尔K/N 乙」= 平时甲、每次出手 K/N 的机会用乙（#1759 火龙神），甲乙都是单一出招，0 < K < N。
   */
  private def strike(cell: String, look: MonsterLook): Option[Strike] =
    val ws = words(cell)
    ws.indexWhere(RareWord.matches) match
      case -1 => single(ws, look)
      case i =>
        ws(i) match
          case RareWord(Odds(k), Odds(n)) if k < n => for u <- single(ws.take(i), look); r <- single(ws.drop(i + 1), look) yield Strike.Mix(u, r, k, n)
          case _                  => None

  /** 「远程魔法 格数」后面的选项：溅N（目标身边 N 格一起挨）、威力N%（攻击 × N%）、特效名，各最多一个 */
  private def bolt(n: Int, opts: List[String]): Option[Strike] =
    val splash = opts.collect { case SplashWord(Splash(s)) => s }
    val power  = opts.collect { case PowerWord(PowerPct(p)) => p }
    val marks  = opts.flatMap(Behavior.Marks.get)
    Option.when(splash.size <= 1 && power.size <= 1 && marks.size <= 1 && splash.size + power.size + marks.size == opts.size)(
      Strike.Bolt(n, marks.headOption, splash.headOption.getOrElse(0), power.headOption.getOrElse(FullPower) / FullPower.toDouble)
    )

  private def single(ws: List[String], look: MonsterLook): Option[Strike] = ws match
    case List("近战")                 => Some(Strike.Melee)
    case List("分摊", Percent(p))     => Some(Strike.Split(p / 100.0))
    case List("魔法")                 => Some(Strike.Magic)
    case List("喷气")                 => Some(Strike.Gas)
    case List("喷吐")                 => Some(Strike.Spit(poison = false))
    case List("喷吐带毒")             => Some(Strike.Spit(poison = true))
    case List("不出手")               => Some(Strike.Hold)
    case List("远程", Cells(n))       => Some(Strike.Missile(n, look.missile))
    case List("远程带毒", Cells(n))   => Some(Strike.Missile(n, look.missile, poison = true))
    case List("电光")                 => Some(Strike.Lightning)
    case "范围" :: Cells(n) :: opts if opts.distinct == opts && opts.forall(o => VenomWords.contains(o) || Behavior.Marks.contains(o)) &&
        opts.count(VenomWords.contains) <= 1 && opts.count(Behavior.Marks.contains) <= 1 =>
      Some(Strike.Area(n, venom = opts.collectFirst(VenomWords), mark = opts.collectFirst(Behavior.Marks)))
    case "远程魔法" :: Cells(n) :: opts => bolt(n, opts)
    case List("自爆")                 => Some(Strike.Explode)
    case List("守卫砍")               => Some(Strike.Warp)
    case List("放怪", child)          => Some(Strike.Spawn(MonsterName(child), below = false))
    case List("放怪脚下", child)      => Some(Strike.Spawn(MonsterName(child), below = true))
    case _                            => None

  private val VenomWords: Map[String, Venom] = Map("带毒" -> Venom.Green, "红毒" -> Venom.Red)

  private def StrikeHelp =
    val marks = Behavior.Marks.keys.toList.sorted.mkString("|")
    s"近战、分摊 物理百分比、魔法、喷气、喷吐、喷吐带毒、不出手、远程 格数、远程带毒 格数、电光、范围 格数 [带毒|红毒] [$marks]、" +
      s"远程魔法 格数 [溅N] [威力N%] [$marks]、自爆、守卫砍、放怪 怪名、放怪脚下 怪名；两种出手写成「甲 偶尔K/N 乙」"

  /** 「免疫」格子：空着或中毒、麻痹（空格分开、不重复） */
  private def wards(cell: String): Option[Set[Ward]] =
    val ws = words(cell)
    val got = ws.flatMap(w => Ward.values.find(_.label == w))
    Option.when(ws.distinct == ws && got.size == ws.size)(got.toSet)

  private def hiding(cell: String): Option[Hiding] = words(cell) match
    case Nil                            => Some(Hiding.Never)
    case List("钻地", Cells(a), Cells(b)) => Some(Hiding.Burrow(a, b))
    case List("钻出")                   => Some(Hiding.DigOut)
    case List("触龙神")                 => Some(Hiding.Centipede)
    case List("石像")                   => Some(Hiding.Statue(wakeAll = false))
    case List("石像齐醒")               => Some(Hiding.Statue(wakeAll = true))
    case _                              => None

  private val HideHelp = "空着、钻地 钻出格数 钻回格数、钻出、触龙神、石像、石像齐醒"

  private val ExtraWords: Map[String, Extra] = Map(
    "复活" -> Extra.Revive, "召祖玛" -> Extra.SummonZuma, "狂暴瞬移" -> Extra.CowKing,
    "有仗打变身" -> Extra.Shapeshift(ShiftWhen.Engaged), "闲着变身" -> Extra.Shapeshift(ShiftWhen.Calm)
  )

  private def extras(cell: String): Option[List[Extra]] =
    val ws = words(cell)
    Option.when(ws.distinct == ws && ws.forall(ExtraWords.contains))(ws.map(ExtraWords))

  private def retarget(cell: String): Option[Retarget] = cell match
    case EverySecs(Secs(s)) => Some(Retarget.Every(s * 1000))
    case "每次出手"         => Some(Retarget.EachAttack)
    case "不换"             => Some(Retarget.Never)
    case _                  => None

  def decode(s: Sheet): Either[List[String], MonsterTable] =
    val r = Reader()
    if s.dataColumns != Columns then
      r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    s.rows.groupBy(_(NameCol)).collect { case (k, rows) if rows.size > 1 => r.fail(s"$File：怪 $k 写了 ${rows.size} 行（第 ${rows.map(_.line).mkString("、")} 行）") }
    def bad(row: Sheet.Row, col: String, help: String): Unit = r.fail(s"$File 第 ${row.line} 行「$col」：只能写$help，现在是「${row(col)}」")
    /** 「是」或空着的格子 */
    def yes(row: Sheet.Row, col: String): Boolean = row(col) match
      case ""  => false
      case Yes => true
      case _   => bad(row, col, s"「$Yes」或空着"); false
    /** 按标签认的格子（空着也是一个标签） */
    def labelled[A](row: Sheet.Row, col: String, all: Seq[A], label: A => String, fallback: A): A =
      all.find(label(_) == row(col)).getOrElse { bad(row, col, all.map(a => s"「${label(a)}」").mkString("、").replace("「」", "空着")); fallback }
    def parsed[A](row: Sheet.Row, col: String, help: String, fallback: A)(f: String => Option[A]): A =
      f(row(col)).getOrElse { bad(row, col, help); fallback }
    def num(row: Sheet.Row, n: Num): Int = r.take(Sheet.int(row, File, n.column, n.lo, n.hi), n.lo.toLong).toInt

    val rows = s.rows.map { row =>
      val name = row(NameCol)
      if name.isEmpty then r.fail(s"$File 第 ${row.line} 行：怪名是空的")
      val raceImg = num(row, Num.RaceImg)
      val appr    = num(row, Num.Appr)
      val look    = MonsterLook.of(raceImg, appr)
      val behavior = Behavior(
        strike = parsed(row, StrikeCol, StrikeHelp, Strike.Melee)(strike(_, look)),
        hiding = parsed(row, HideCol, HideHelp, Hiding.Never)(hiding),
        rooted = yes(row, RootedCol),
        passive = yes(row, PassiveCol),
        extras = parsed(row, ExtraCol, s"空着或这几个（空格分开、不重复）：${ExtraWords.keys.mkString("、")}", Nil)(extras),
        retarget = parsed(row, RetargetCol, "每N秒、每次出手、不换", Retarget.Never)(retarget) // Never 只是让解码接着往下查错，这行已记错、整份不要
      )
      val dc = Span(num(row, Num.DcLo), num(row, Num.DcHi))
      if dc.lo > dc.hi then r.fail(s"$File 第 ${row.line} 行：$name 攻下限 ${dc.lo} 大于攻上限 ${dc.hi}")
      val defn = MonsterDef(
        name = MonsterName(name),
        display = MonsterName(if row(DisplayCol).isEmpty then name else row(DisplayCol)),
        raceImg = raceImg,
        appr = appr,
        level = num(row, Num.Level),
        exp = num(row, Num.Exp),
        hp = num(row, Num.Hp),
        ac = { val v = num(row, Num.Ac); Span(v, v) },
        mac = { val v = num(row, Num.Mac); Span(v, v) },
        dc = dc,
        speed = num(row, Num.Agility),
        hit = num(row, Num.Hit),
        walkSpeed = num(row, Num.WalkMs),
        attackSpeed = num(row, Num.AttackMs),
        seesInvisible = yes(row, SeeCol),
        kind = labelled(row, KindCol, MonsterKind.values.toSeq, k => if k == MonsterKind.Common then "" else k.label, MonsterKind.Common),
        behavior = behavior,
        guard = labelled[Option[GuardKind]](row, GuardCol, None +: GuardKind.values.toSeq.map(Some(_)), _.fold("")(_.label), None),
        guardPrey = labelled(row, PreyCol, GuardPrey.values.toSeq, _.label, GuardPrey.All),
        wards = parsed(row, WardCol, s"空着或这几个（空格分开、不重复）：${Ward.values.map(_.label).mkString("、")}", Set.empty)(wards)
      )
      val rank = if yes(row, BossCol) then MonsterRank.Boss else MonsterRank.Common
      MonsterName(name) -> MonsterRow(defn, rank, MonsterFlag.values.filter(f => yes(row, f.column)).toSet)
    }.toMap
    // 出招放的小怪要在表里（祖玛教主召的小怪在 monster-ai.tsv 的 zumaMinions，那张表查）
    val names = rows.keySet
    rows.values.toList.sortBy(_.defn.name.value).foreach { row =>
      val d = row.defn
      val wanted = d.behavior.strike match
        case Strike.Spawn(child, _) => List(child)
        case _                      => Nil
      wanted.filterNot(names).foreach(c => r.fail(s"$File：${d.name.value} 会放出「${c.value}」，表里没有这种怪"))
    }
    r.result(MonsterTable(rows))

  /** 每种怪的画法、外观在游戏数据里有动作表（不然画不出来）；游戏数据里站岗的守卫在表里。 */
  def check(t: MonsterTable, catalog: Catalog): List[String] =
    val looks = t.rows.values.toList.sortBy(_.defn.name.value).flatMap { row =>
      val d = row.defn
      Option.when(catalog.actions(d).isEmpty)(s"$File：${d.name.value} 的画法 ${d.raceImg}、外观 ${d.appr} 在游戏数据里没有动作表")
    }
    val guards = catalog.data.guards.map(_.monster).distinct.sortBy(_.value).filterNot(t.rows.contains)
      .map(g => s"$File：游戏数据里站岗的守卫「${g.value}」表里没有")
    looks ++ guards
