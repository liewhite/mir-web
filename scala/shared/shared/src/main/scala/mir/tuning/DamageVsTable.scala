package mir.tuning

/** 伤害系数表的对象类别（攻击方、挨打方同一套，#1918）；谁归哪类由世界判（Vitals.partyOf）。 */
enum Party(val label: String):
  /** 真人角色 */
  case Player extends Party("玩家")
  /** 没主人的人机（站点、巡逻、试炼对手等） */
  case Bot extends Party("人机")
  /** 花钱雇的人机（有主人） */
  case Mercenary extends Party("雇佣兵")
  /** 花钱叫来追杀悬赏目标的人机 */
  case Hunter extends Party("赏金猎人")
  /** 怪物身子的随从（玩家、人机、雇佣兵的宝宝） */
  case Pet extends Party("宝宝")
  /** 野怪（含守卫、boss） */
  case Monster extends Party("怪")

/**
 * 伤害系数表 damage-vs.tsv（#1918）：攻击方 × 挨打方 → 百分比，空格 = 100%。
 * 一下攻击扣完防御之后、扣血之前乘（Vitals.strike），施毒术绿毒每跳也乘（Vitals.tickPoison）；规矩写在表头。
 */
final case class DamageVsTable(pct: Map[Party, Map[Party, Int]]):
  def percent(by: Party, to: Party): Int = pct.get(by).flatMap(_.get(to)).getOrElse(Percent.Whole)

  /** 扣防之后的伤害乘这一格：四舍五入，原来有伤害、格子不是 0 的至少 1 */
  def apply(by: Party, to: Party, dmg: Int): Int =
    val p = percent(by, to)
    if dmg <= 0 || p == Percent.Whole then dmg
    else if p == 0 then 0
    else math.max(1, Percent.of(dmg, p))

  /** 乘过这一格的血折回不乘的（人机按挨打掉的血算威胁时用，让威胁和挑目标的分量不因系数变；格子是 0 的打不掉血，原样） */
  def atFull(by: Party, to: Party, hp: Long): Long =
    val p = percent(by, to)
    if p == Percent.Whole || p == 0 then hp else hp * Percent.Whole / p

object DamageVsTable extends TableOf[DamageVsTable]:
  val File = "damage-vs.tsv"
  private val ByCol = "攻击方"

  def decode(s: Sheet): Either[List[String], DamageVsTable] =
    val r        = Reader()
    val expected = ByCol +: Party.values.toVector.map(_.label)
    if s.dataColumns != expected then
      r.fail(s"$File：列名要依次是「${expected.mkString("、")}」（另加备注列），现在是「${s.columns.mkString("、")}」")
      r.result(DamageVsTable(Map.empty))
    else
      val pct = Sheet.rowPerKey(s, File, ByCol, Party.values.toSeq, _.label, r) { row =>
        Party.values.toList.flatMap { to =>
          Option.when(row(to.label).nonEmpty)(to -> r.take(Sheet.int(row, File, to.label, 0, 10_000), Percent.Whole.toLong).toInt)
        }.toMap
      }
      r.result(DamageVsTable(pct))
