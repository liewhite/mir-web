package mir.tuning

import mir.core.MonsterName
import mir.data.Catalog
import mir.model.PetBreed
import mir.model.Skill

/**
 * 宝宝一项属性（血、攻击、防御魔防）的成长（千分数，免得算出 1.5400000001 这种尾数）：
 * basePermille 数据表底数打几折，scPermille 每点主人道术上限加多少（不封顶）。
 */
final case class StatGrowth(basePermille: Int, scPermille: Int):
  def base: Double                = basePermille / 1000.0
  def scBoost(scMax: Int): Double = (1000 + math.max(scMax, 0) * scPermille) / 1000.0
  /** 技能说明用：每点道术加的百分数（「1.8」） */
  def scPctText: String = StatGrowth.pct(scPermille)
  /** 技能说明用：底数折扣（「0.85」），不打折为 None */
  def baseText: Option[String] = Option.when(basePermille != 1000)(StatGrowth.ratio(basePermille))

object StatGrowth:
  private def plain(d: BigDecimal): String = d.bigDecimal.stripTrailingZeros.toPlainString
  def pct(permille: Int): String   = plain(BigDecimal(permille) / 10)
  def ratio(permille: Int): String = plain(BigDecimal(permille) / 1000)

/** 召唤宝宝的成长：levelPermille 每级技能加血、攻多少；血、攻击、防御魔防（guard）各一份底数折扣和道术加成。 */
final case class SummonGrowth(levelPermille: Int, hp: StatGrowth, attack: StatGrowth, guard: StatGrowth):
  def levelBoost(level: Int): Double = (1000 + level * levelPermille) / 1000.0

/**
 * 一个召唤品种（#1539 从代码搬进表）：召出来的怪 monster、另一种形态 shiftsTo（神兽 ↔ 神兽1）、召出它的技能、
 * 和谁合计名额 slot、道士几级起这个技能召出它 fromLevel、成长。
 */
final case class PetRow(
    monster: MonsterName,
    shiftsTo: Option[MonsterName],
    skill: Skill,
    slot: PetBreed,
    fromLevel: Int,
    growth: SummonGrowth
)

/**
 * 宝宝表 pets.tsv：纵轴品种（PetBreed 每种都要写），横轴品种怎么召、占谁的名额和成长。
 * 每种一行，按品种取不会落空；校验保证名额、技能、等级自洽（见 decode）。
 */
final case class PetTable(rows: Map[PetBreed, PetRow]):
  def row(b: PetBreed): PetRow          = rows(b)
  def apply(b: PetBreed): SummonGrowth = rows(b).growth

  /** 召出来的怪（两种形态的取平时那种）是哪个品种；不是召唤的为 None */
  def breedOf(m: MonsterName): Option[PetBreed] = byMonster.get(m)
  private lazy val byMonster: Map[MonsterName, PetBreed] =
    rows.toList.flatMap((b, r) => (r.monster :: r.shiftsTo.toList).map(_ -> b)).toMap

  /** 会变身的召唤怪变成的另一种形态（神兽 → 神兽1、神兽1 → 神兽）；不变身的为 None */
  def otherForm(m: MonsterName): Option[MonsterName] =
    breedOf(m).map(rows).flatMap(r => r.shiftsTo.map(s => if m == r.monster then s else r.monster))

  /** 这个召唤技能、这个道士等级召出哪个品种：不超过等级的最大「几级起」那行（每个技能都有 0 级那行，校验保证） */
  def summonFor(skill: Skill, casterLevel: Int): PetBreed =
    rows.toList.filter((_, r) => r.skill == skill && r.fromLevel <= casterLevel).maxBy(_._2.fromLevel)._1

object PetTable extends TableOf[PetTable]:
  val File = "pets.tsv"

  override def verify(t: Tables, catalog: mir.data.Catalog): List[String] = check(t.pets, t.monsters, t.skillDefs)
  override def swapErrors(current: Tables, next: Tables): List[String] = renamed(current.pets, next.pets)

  /**
   * 线上换表时不能改已有品种的「怪名」「变身成」（#1586）：在场和存档里的召唤宝宝只记怪名，认不出是召唤的就当成诱惑来的，
   * 上线时按诱惑名额被删掉、找不回来。要改先发版处理存档。返回换上 next 会出事的品种。
   */
  def renamed(current: PetTable, next: PetTable): List[String] =
    PetBreed.values.toList.collect {
      case b if (current.row(b).monster, current.row(b).shiftsTo) != (next.row(b).monster, next.row(b).shiftsTo) =>
        s"$File：换表不能改「${b.label}」的$MonsterCol、$ShiftCol（在场、存档里的这种宝宝会被当成诱惑来的而删掉；要改先发版处理存档）"
    }

  private val BreedCol   = "宝宝"
  private val MonsterCol = "怪名"
  private val ShiftCol   = "变身成"
  private val SkillCol   = "召唤技能"
  private val SlotCol    = "占谁的名额"
  private val FromCol    = "道士几级起召出"
  private val LevelCol   = "每级技能加血攻%"
  private val HpBase     = "血底数%"
  private val HpSc       = "血每点道术%"
  private val AtkBase    = "攻击底数%"
  private val AtkSc      = "攻击每点道术%"
  private val GuardBase  = "防御魔防底数%"
  private val GuardSc    = "防御魔防每点道术%"
  private val Columns    = Vector(BreedCol, MonsterCol, ShiftCol, SkillCol, SlotCol, FromCol, LevelCol, HpBase, HpSc, AtkBase, AtkSc, GuardBase, GuardSc)

  /** 表里能写的召唤技能（游戏数据里的名字，check 核对）：只有这两个技能的处理器会查这张表召宝宝 */
  val SummonSkills: Map[String, Skill] = Map("召唤骷髅" -> Skill.SummonSkeleton, "召唤神兽" -> Skill.SummonShinsu)

  private def breedNamed(label: String): Option[PetBreed] = PetBreed.values.find(_.label == label)
  private def breedList = PetBreed.values.map(_.label).mkString("、")

  def decode(s: Sheet): Either[List[String], PetTable] =
    val r = Reader()
    if s.dataColumns != Columns then
      r.fail(s"$File：列名要是「${Columns.mkString("、")}」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    s.rows.groupBy(_(BreedCol)).collect { case (k, rows) if rows.size > 1 => r.fail(s"$File：宝宝 $k 写了 ${rows.size} 行（第 ${rows.map(_.line).mkString("、")} 行）") }
    // 百分数最多一位小数，存成千分数
    def permille(row: Sheet.Row, col: String, lo: Double, hi: Double): Int = r.take(Sheet.tenths(row, File, col, lo, hi), 0)
    def stat(row: Sheet.Row, base: String, sc: String) = StatGrowth(permille(row, base, 10, 500), permille(row, sc, 0, 20))
    val rows = s.rows.flatMap { row =>
      def where = s"$File 第 ${row.line} 行"
      if row(MonsterCol).isEmpty then r.fail(s"$where：怪名是空的")
      val skill = SummonSkills.get(row(SkillCol)).orElse {
        r.fail(s"$where「$SkillCol」：只认${SummonSkills.keys.toList.sorted.mkString("、")}，现在是「${row(SkillCol)}」"); None
      }
      val slot = breedNamed(row(SlotCol)).orElse {
        r.fail(s"$where「$SlotCol」：要写一种宝宝（$breedList），现在是「${row(SlotCol)}」"); None
      }
      val from = r.take(Sheet.int(row, File, FromCol, 0, 1000), 0L).toInt
      breedNamed(row(BreedCol)) match
        case None =>
          r.fail(s"$where：不认识的宝宝「${row(BreedCol)}」（只有$breedList）")
          None
        case Some(b) =>
          for sk <- skill; sl <- slot
          yield b -> PetRow(
            MonsterName(row(MonsterCol)),
            Option(row(ShiftCol)).filter(_.nonEmpty).map(MonsterName(_)),
            sk,
            sl,
            from,
            SummonGrowth(permille(row, LevelCol, 0, 200), stat(row, HpBase, HpSc), stat(row, AtkBase, AtkSc), stat(row, GuardBase, GuardSc))
          )
    }.toMap
    PetBreed.values.filterNot(rows.contains).filter(b => s.rows.forall(_(BreedCol) != b.label)).foreach(b => r.fail(s"$File：缺宝宝 ${b.label}"))
    if rows.size == PetBreed.values.length then consistency(rows).foreach(r.fail)
    r.result(PetTable(rows))

  /** 名额、技能、等级、怪名互相对得上 */
  private def consistency(rows: Map[PetBreed, PetRow]): List[String] =
    val names = rows.toList.flatMap((_, p) => p.monster :: p.shiftsTo.toList)
    val dupNames = names.diff(names.distinct).distinct.map(n => s"$File：怪 ${n.value} 在几种宝宝里都写了")
    val selfShift = rows.toList.collect { case (b, p) if p.shiftsTo.contains(p.monster) => s"$File：${b.label} 变身成自己" }
    val slots = rows.toList.sortBy(_._1.ordinal).flatMap { (b, p) =>
      val owner = rows(p.slot)
      if owner.slot != p.slot then Some(s"$File：${b.label} 占${p.slot.label}的名额，${p.slot.label}自己却占${owner.slot.label}的（被占的要占自己的）")
      else Option.when(owner.skill != p.skill)(s"$File：${b.label} 占${p.slot.label}的名额，两者的召唤技能要一样")
    }
    val ladders = rows.values.groupBy(_.skill).toList.sortBy(_._1.ordinal).flatMap { (sk, ps) =>
      val levels = ps.toList.map(_.fromLevel)
      val name   = SummonSkills.collectFirst { case (n, s) if s == sk => n }.getOrElse(sk.toString)
      (if !levels.contains(0) then List(s"$File：$name 没有「$FromCol」写 0 的一行（低等级道士召不出东西）") else Nil) ++
        levels.diff(levels.distinct).distinct.map(l => s"$File：$name 有几行「$FromCol」都是 $l")
    }
    dupNames ++ selfShift ++ slots ++ ladders

  /** 怪名在怪物表里有、召唤技能名在技能表里有；怪物表里会变身的怪（本领写了变身）都写了「变身成」 */
  def check(t: PetTable, monsterTable: MonsterTable, skills: SkillTable): List[String] =
    val monsters = t.rows.toList.sortBy(_._1.ordinal).flatMap((_, p) => p.monster :: p.shiftsTo.toList)
      .filterNot(monsterTable.rows.contains).map(n => s"$File：怪物表 ${MonsterTable.File} 里没有怪「${n.value}」")
    val shifters = monsterTable.rows.values.toList.map(_.defn).sortBy(_.name.value)
      .filter(_.behavior.extras.exists { case mir.data.Extra.Shapeshift(_) => true; case _ => false })
      .filter(d => t.otherForm(d.name).isEmpty).map(d => s"$File：${d.name.value} 在怪物表里会变身，这里没写它变成什么（「$ShiftCol」）")
    val summons = SummonSkills.toList.sortBy(_._1).flatMap { (n, sk) =>
      skills.skill(sk.id) match
        case Some(d) if d.name == n => None
        case other                  => Some(s"$File：召唤技能「$n」在技能表 ${SkillTable.File} 里叫「${other.fold("（没有）")(_.name)}」，代码里的名字要跟着改")
    }
    monsters ++ shifters ++ summons
