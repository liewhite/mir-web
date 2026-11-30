package mir.rules

import mir.core.MonsterName

/**
 * 一种怪的刷新封顶。
 * - maxMinutes：刷怪表里比它慢的刷怪点改成它，本来更快的点不动。
 * - tunedMaxMinutes：现在的爆率是在哪个间隔下定的（刷怪表的分钟数再封顶到它；None＝刷怪表原值）。
 *   刷怪点实际间隔比那时快几倍，这只怪掉每样东西（含金币、boss 保底）的概率就除以几，出货速度不变。
 */
final case class RespawnCap(maxMinutes: Int, tunedMaxMinutes: Option[Int])

/**
 * 按怪配置的刷新封顶表（用户 11-30 在 #1471 定：应该是张表）。
 * 历史：boss 最长 2 小时（11-25 #1262）；11-30 #1471 boss 和精英怪都改最长 30 分钟，爆率按刷新变快的比例同比降。
 * 不在表里的怪照刷怪表、爆率不打折。
 */
object Respawn:
  /** boss 30 分钟；爆率是 #1262 封顶 120 分钟时的，按 120 → 30 降（刷怪表本来就更快的点按实际比例） */
  private val bossCap = RespawnCap(maxMinutes = 30, tunedMaxMinutes = Some(120))
  /** 精英怪 30 分钟；之前照刷怪表，爆率按刷怪表的间隔降 */
  private val eliteCap = RespawnCap(maxMinutes = 30, tunedMaxMinutes = None)

  /** 精英怪（用户 11-30 #1471 定的名单） */
  val elites: Set[MonsterName] = Set(
    "白野猪", "邪恶毒蛇", "邪恶钳虫", "触龙神", "骷髅精灵", "暗之骷髅精灵", "沃玛战将", "虹魔猪卫", "虹魔猪卫0",
    "尸王", "楔蛾", "半兽统领", "魔龙巨蛾", "魔龙力士", "魔龙战将"
  ).map(MonsterName(_))

  val caps: Map[MonsterName, RespawnCap] =
    elites.iterator.map(_ -> eliteCap).toMap ++ Rates.bosses.iterator.map(_ -> bossCap)

  /** 刷怪点实际的补怪间隔（分钟）：刷怪表的分钟数，表里的怪再封顶 */
  def minutes(m: MonsterName, tableMinutes: Int): Int =
    caps.get(m).fold(tableMinutes)(c => math.min(tableMinutes, c.maxMinutes))

  /** 刷怪点的爆率系数：实际间隔 ÷ 定爆率时的间隔（不在表里的怪、刷怪表本来就够快的点为 1） */
  def dropScale(m: MonsterName, tableMinutes: Int): Double =
    caps.get(m).fold(1.0) { c =>
      val tuned = c.tunedMaxMinutes.fold(tableMinutes)(math.min(tableMinutes, _))
      math.max(1, minutes(m, tableMinutes)).toDouble / math.max(1, tuned)
    }
