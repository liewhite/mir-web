package mir.rules

import mir.core.{Cell, EnumCodec, MapId}
import mir.data.{MapDef, MapFlag}
import mir.model.AttackMode
import zio.json.JsonCodec

/**
 * 名字颜色代表的 PK 身份（#1225，原版 GetNamecolor / GetCharColor）：
 *  - Clean：清白；
 *  - Brawler：灰名，刚动手打了清白的人（原版 PKFlag，FlagMs 内），被他打的人还手不算犯罪，杀了他不涨 PK 值；
 *  - Yellow：黄名，PK 值 100–199；
 *  - Red：红名，PK 值 ≥ 200：守卫见了就砍（死了掉不掉东西和红不红名无关，见 Pk.SlainByPlayer）。
 * 红名压过灰名，灰名压过黄名（原版 PKLevel < 2 时灰名才显示）。
 */
enum PkStanding:
  case Clean, Brawler, Yellow, Red

object PkStanding:
  given JsonCodec[PkStanding] = EnumCodec.byName(values, _.toString)

/**
 * PK 规则（#1225，照原版 M2Server ObjBase.pas / ObjPlay.pas 与默认配置 M2Share.g_Config）：
 *  - 杀死不是红名、也不是灰名的玩家：凶手 PK 值 +KillPoints（原版 IncPkPoint(100)，「你犯了谋杀罪」）；
 *    杀灰名的不加（「你受到正当规则保护」），杀红名的什么都不算；宝宝杀的算主人的；
 *  - 打清白的玩家（或他的宝宝）：自己变灰名 FlagMs（原版 SetPKFlag：双方都不是红名、挨打的人自己不是灰名）；
 *  - PK 值在线每 DecayMs 降 1（原版 DecPkPointTime 2 分钟）：杀一个人 200 分钟（3 小时 20 分）降回 0；
 *  - 竞技地图（MapFlag.Fight）里打人、杀人都不算，死了也不掉东西（原版 boFightZone；本服只剩竞技场，其余 FIGHT 室内图算安全区，见 SafeZone）；
 *  - 安全区（SafeZone）里不能打人、也不能被人打（原版 IsProtectTarget）。
 * 不做的：监狱、红名复活回红名村（用户 11-24 定不做监狱）、杀人扣幸运（本服没有人物幸运值）。
 */
object Pk:
  val KillPoints: Int = 100
  val DecayMs: Long   = 2 * 60_000L
  val FlagMs: Long    = 60_000L
  /** 进图、传送后多久内不能打人也不挨人打（原版 IsProtectTarget：MapMoveTick 3 秒） */
  val ArrivalGraceMs: Long = 3_000L

  /** 原版 PKLevel = PK 值 div 100：1 黄名，2 及以上红名 */
  def level(points: Int): Int = points / PointsPerLevel
  val PointsPerLevel: Int = 100

  /** 到这一级的 PK 值（说明用） */
  def pointsFor(level: Int): Int = level * PointsPerLevel

  def isRed(points: Int): Boolean = level(points) >= 2

  /**
   * 攻击模式让不让打（#1438，原版 ObjBase.pas IsAttackTarget 玩家那段 + IsProperTarget 宝宝那段）：
   * meRed 是出手的玩家自己是不是红名，rival 是挨打的那一方背后的人（打宝宝按它的主人算）。
   *  - 全体：都能打，队友、自己的宝宝也打得到（用户 11-29 定照原版，推翻 #1274 的「同队无条件互不伤害」）；
   *  - 和平：只打怪，玩家和任何人的宝宝都不打；
   *  - 编组：队友（和队友的宝宝）不打，别的都打；
   *  - 善恶：自己不是红名只打红名，自己是红名只打不是红名的；
   *  - 自己的宝宝只有全体模式打得到。
   * 只管玩家和玩家一边（人、宝宝）之间；野怪、守卫任何模式都照打，安全区另看 SafeZone。
   */
  def allows(mode: AttackMode, meRed: Boolean, rival: Rival): Boolean = (mode, rival) match
    case (AttackMode.All, _)                       => true
    case (_, Rival.Myself)                         => false
    case (AttackMode.Peace, _)                     => false
    case (AttackMode.Group, Rival.Other(mate, _))  => !mate
    case (AttackMode.RedWhite, Rival.Other(_, red)) => meRed != red

  def standing(points: Int, brawler: Boolean): PkStanding =
    if isRed(points) then PkStanding.Red
    else if brawler then PkStanding.Brawler
    else if level(points) == 1 then PkStanding.Yellow
    else PkStanding.Clean

  /** 杀了这个人算不算谋杀（他不是红名，也不是灰名） */
  def isMurder(victimPoints: Int, victimBrawler: Boolean): Boolean = !isRed(victimPoints) && !victimBrawler

  /** 挨打的人这一下会不会让打他的人变灰（原版 SetPKFlag：双方都不是红名、挨打的人自己不是灰名） */
  def brands(victimPoints: Int, victimBrawler: Boolean, attackerPoints: Int): Boolean =
    !isRed(victimPoints) && !isRed(attackerPoints) && !victimBrawler

  /**
   * 死了掉东西的几率：包裹（含快捷栏）每件独立 bagPercent%、身上每件独立 wornPercent%，掉在身边；金币不掉。
   */
  final case class DeathDrop(bagPercent: Int, wornPercent: Int)

  /**
   * 被别的玩家（或他的宝宝）杀死掉什么：包裹、身上各自的百分比在数值表 rates.tsv 的 slainBagPct、slainWornPct（数和谁哪天定的写在表里），红名白名一样。
   * 取代 #1225 照原版的红名掉落（红名不管谁杀都是包裹全掉、身上每件 1/30，PK 值 300+ 为 1/15；不是红名不掉）。
   * 被怪、守卫、人机杀死、自己害死自己都不掉；竞技地图、攻沙巴克参战时（#1441）也不掉（Justice.died 判）。
   */
  def SlainByPlayer: DeathDrop =
    val t = mir.tuning.Tuning.current.rates
    DeathDrop(bagPercent = t.slainBagPct, wornPercent = t.slainWornPct)

/** 挨打的一方背后的人和出手的玩家是什么关系（攻击模式用，Pk.allows）。 */
enum Rival:
  /** 自己（打的是自己的宝宝） */
  case Myself
  /** 别人：mate 同队，red 红名 */
  case Other(mate: Boolean, red: Boolean)

/**
 * 安全区（原版 InSafeZone：地图带 SAFE 标记，或离 StartPoint.txt 里的出生点横竖都不超过 Radius 格）。
 * 1.76 数据表的地图没有带 SAFE 的；出生点照 Mir176 tools/build-classic-content.py 写的 StartPoint.txt。
 * 本服另加（#1230 用户定「店里算安全」）：数据表带 FIGHT 的除竞技场外都是城里的店铺、客栈、仓库、房屋，整张算安全区。
 */
object SafeZone:
  val Radius: Int = 10

  /** 真正的竞技场：带 FIGHT 照原版能随便打（不算犯罪、死了不掉东西），不算安全区 */
  val Arenas: Set[MapId] = Set(MapId("0137"))

  /** 整张图都是安全区：城里的室内图（带 FIGHT、不是竞技场） */
  def wholeMap(map: MapDef): Boolean = map.has(MapFlag.Fight) && !Arenas.contains(map.id)

  def covers(map: MapDef, c: Cell): Boolean = wholeMap(map) || nearSpawn(map.id, c)

  /** 出生点：比奇省（银杏村、边界村、比奇城）、毒蛇山谷、盟重、封魔谷、苍月岛、白日门；1.80 魔龙城（GeeM2 StartPoint，#1313） */
  val Points: List[(MapId, Cell)] = List(
    MapId("0")  -> Cell(289, 618),
    MapId("0")  -> Cell(650, 631),
    MapId("0")  -> Cell(330, 266),
    MapId("2")  -> Cell(503, 483),
    MapId("3")  -> Cell(330, 330),
    MapId("4")  -> Cell(240, 200),
    MapId("5")  -> Cell(141, 337),
    MapId("11") -> Cell(178, 326),
    MapId("6")  -> Cell(124, 156)
  )

  private def nearSpawn(map: MapId, c: Cell): Boolean =
    Points.exists((m, p) => m == map && math.abs(c.x - p.x) <= Radius && math.abs(c.y - p.y) <= Radius)
