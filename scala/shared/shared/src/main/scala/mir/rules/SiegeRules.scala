package mir.rules

import mir.core.{Cell, ItemName, MapId}
import mir.model.{GearTier, Job}
import mir.tuning.SiegeParams

/**
 * 攻沙巴克（#1441，用户 11-29 定，原版的行会攻城本服不做，改成真人小队打人机）：
 *  - 开打：组好队后队长报名，选攻方或守方，全队传进战场马上开打；全服同时只有一场。对手永远是人机，人数是这队真人的 BotsPerPerson 倍。
 *  - 战场：沙巴克城区（盟重省城墙里那一块，inCity）和沙巴克皇宫 0150。攻方从城门外出发，守方真人从皇宫里出发。
 *  - 胜负（用户 17:33 改定）：攻方在皇宫里站住 HoldMs（皇宫里有攻方的活人、没有守方的活人，连续 1 分钟，守方有人回到皇宫就重新计时）就赢；
 *    任何一方把对方全部杀光也赢；守方坚守满 DurationMs 也赢。
 *  - 参战的真人死了、下线、离开战场两张图就出局（回城复活后这一场不能再回来，头上没旗了人机也不理他）；死了不掉东西、不算 PK。
 *  - 不参战的人照常在盟重活动，和这场人机互不相干（Look.hostile 看旗）。诱惑来的宝宝不进战场（寄存着，出局或打完放回，用户 17:34）。
 *  - 奖励：人机身上的装备照 #1440 的概率掉（bots.tsv），经验也照它。
 * 用户定的数在数值表（#1479 迁入）：坚守时长 siegeDurationMs、站住时长 siegeHoldMs、人机倍数 siegeBotsPerPerson 在 rates.tsv，
 * 各档底子比例是 bots.tsv 的「攻沙巴克比例」。一场开打时定下结束时刻和人机配比，换表从下一场起生效（站住时长对正在打的那场马上生效）。
 * 战场是哪两张图在地图表 tables/maps.tsv 的「攻沙」列（#1544）；城区范围、出发点、路点、岗位等坐标在 siege.tsv（#1577），从下一场起生效。
 */
object SiegeRules:
  private def maps  = mir.tuning.Tuning.current.maps
  private def rates = mir.tuning.Tuning.current.rates
  private def k[A](key: SiegeParams.Key[A]): A = mir.tuning.Tuning.current.siege(key)

  /** 沙巴克城区所在的图（盟重省） */
  def CityMap: MapId = maps.siegeCity
  /** 沙巴克皇宫 */
  def PalaceMap: MapId = maps.siegePalace
  /** 战场的两张图：参战的真人到了别的图就算出局 */
  def Battlefield: Set[MapId] = maps.battlefield

  /** 守方坚守多久算赢（毫秒） */
  def DurationMs: Long = rates.siegeDurationMs
  /** 攻方在皇宫站住多久算赢 */
  def HoldMs: Long = rates.siegeHoldMs
  /** 开打后这么久内不判胜负（全队从别的图传过来要一步） */
  def GraceMs: Long = k(SiegeParams.graceMs)
  /** 人机人数 = 真人 × 这个数 */
  def BotsPerPerson: Int = rates.siegeBotsPerPerson

  /**
   * 沙巴克城区：盟重省地图上城墙围起来的斜方块。按斜坐标 u = x + y、v = x − y 看是个正方块（地图 3.map 的可走格量出来的，
   * 范围在 siege.tsv 的 cityUFrom～cityVTo）。
   */
  def inCity(c: Cell): Boolean =
    val u = c.x + c.y
    val v = c.x - c.y
    u >= k(SiegeParams.cityUFrom) && u <= k(SiegeParams.cityUTo) && v >= k(SiegeParams.cityVFrom) && v <= k(SiegeParams.cityVTo)

  /** 攻方出发点（城门外）：真人和人机都传到这附近 */
  def AttackStart: Cell = k(SiegeParams.attackStart)
  /** 守方真人出发点：皇宫正中 */
  def DefendStart: Cell = k(SiegeParams.defendStart)
  /** 皇宫里人机守着、攻进来的人机奔去的地方 */
  def PalaceHeart: Cell = k(SiegeParams.palaceHeart)
  /** 在皇宫里的人机打离皇宫中心多远的敌人 */
  def PalaceLeash: Int = k(SiegeParams.palaceLeash)

  /** 从城门到皇宫门口的路点（城门洞、城门里、城内大道、皇宫门前），人机攻城、守军回防都沿它走，最后从皇宫门进去 */
  def Approach: List[Cell] = k(SiegeParams.approach)

  /** 守外围的岗位（用户 17:33：先守城门、城内要道，有敌人进了皇宫就进皇宫回防），一组人机占一个，轮着排；都是路点之一 */
  def Posts: List[Cell] = k(SiegeParams.posts)
  /** 守岗的人机只打离岗位这么近的敌人，追远了就回去（格，切比雪夫） */
  def PostLeash: Int = k(SiegeParams.postLeash)
  /** 往皇宫冲的人机只打身边这么近的敌人（边打边冲，不追远） */
  def MarchReach: Int = k(SiegeParams.marchReach)

  /** 从岗位 post 回防皇宫要走的路点（岗位之后的路点） */
  def fallBack(post: Cell): List[Cell] = Approach.dropWhile(_ != post).drop(1)

  // ---------------- 人机配几档装备 ----------------

  /**
   * 人机高低配（用户 17:33 定：一场里沃玛到终极都要有，越高档越少）：底子是 bots.tsv 的「攻沙巴克比例」（现在照大厅的 沃玛 4 : 祖玛 3 : 赤月 2 : 雷霆 1 : 终极 1），
   * 按最大余数法分到这场的人机人数里（人少时低比例的档位可能分不到）。队伍越强比例往高档挪一格（strength 见 teamStrength）：
   *  - 队伍是沃玛、祖玛档：往低挪，去掉终极那份、沃玛多一份（5:3:2:1:0）；
   *  - 赤月档：照底子；
   *  - 雷霆、终极档：往高挪，去掉沃玛那份、终极多一份（0:3:2:1:2，用户举的例子「全队终极装就去掉沃玛档、加一份终极」）。
   */
  def baseWeights: Vector[(GearTier, Int)] = GearTier.values.toVector.map(t => t -> BotSquads.tierOf(t).siegeWeight)

  def weights(strength: GearTier): Vector[(GearTier, Int)] =
    val base    = baseWeights
    val shift   = math.max(-1, math.min(1, strength.ordinal - GearTier.Redmoon.ordinal))
    val lowest  = base.head._1
    val highest = base.last._1
    shift match
      case -1 => base.map((t, n) => t -> (if t == lowest then n + base.last._2 else if t == highest then 0 else n))
      case 1  => base.map((t, n) => t -> (if t == highest then n + 1 else if t == lowest then 0 else n))
      case _  => base

  /** total 个人机各档几个（最大余数法；余数一样时高档优先），按档位从低到高 */
  def mix(total: Int, strength: GearTier): Vector[(GearTier, Int)] =
    val ws  = weights(strength)
    val sum = ws.map(_._2).sum
    val raw = ws.map((t, w) => (t, w.toLong * total, sum))
    val floors = raw.map((t, x, s) => t -> (x / s).toInt)
    val left   = total - floors.map(_._2).sum
    val bonus  = raw.sortBy((t, x, s) => (-(x % s), -t.ordinal)).take(left).map(_._1).toSet
    floors.map((t, n) => t -> (n + (if bonus(t) then 1 else 0)))

  /**
   * 队伍实力（用户 17:30 定的算法，17:33 起只用来微调比例）：每个队员看身上已穿的入档装备（GearTiers，沃玛=1 … 终极=5；
   * 不入档的不算，一件都没有的算沃玛）的中位数（偶数件取中间两件的平均），全队取平均后四舍五入。
   */
  def teamStrength(team: Seq[Iterable[ItemName]]): GearTier =
    def median(xs: Vector[Int]): Double =
      if xs.isEmpty then 1.0
      else
        val s = xs.sorted
        if s.size % 2 == 1 then s(s.size / 2).toDouble else (s(s.size / 2 - 1) + s(s.size / 2)) / 2.0
    val each = team.map(worn => median(worn.flatMap(GearTiers.of).map(_.ordinal + 1).toVector))
    val avg  = if each.isEmpty then 1.0 else each.sum / each.size
    val idx  = math.max(1, math.min(GearTier.values.length, math.floor(avg + 0.5).toInt)) - 1
    GearTier.fromOrdinal(idx)

  /** 一个人机：几档装备、什么职业、第几组（三人一组，组里同进同退） */
  final case class Recruit(tier: GearTier, job: Job, squad: Int)

  /**
   * 这场的全部人机：各档人数按 mix，三职业平均分（按档位从高到低排好后战、法、道轮着给，所以每档也大致平均）；
   * 按这个顺序三个一组。
   */
  def recruits(people: Int, strength: GearTier): Vector[Recruit] =
    val tiers = mix(people * BotsPerPerson, strength).reverse.flatMap((t, n) => Vector.fill(n)(t))
    val jobs  = BotSquads.squadJobs
    tiers.zipWithIndex.map((t, i) => Recruit(t, jobs(i % jobs.size), i / jobs.size))

  /** 开打时告诉队伍的「这场人机：沃玛 2、祖玛 1……」（没分到的档不写） */
  def mixText(rs: Seq[Recruit]): String =
    GearTier.values.toVector.flatMap(t => Some(rs.count(_.tier == t)).filter(_ > 0).map(n => s"${t.label} $n")).mkString("、")
