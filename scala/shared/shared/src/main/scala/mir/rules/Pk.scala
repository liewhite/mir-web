package mir.rules

import mir.core.{Cell, EnumCodec, MapId}
import mir.tuning.{PkParams, SafeArea, Tuning}
import mir.model.AttackMode
import zio.json.JsonCodec

/**
 * 名字颜色代表的 PK 身份（#1225，原版 GetNamecolor / GetCharColor）：
 *  - Clean：清白；
 *  - Brawler：灰名，刚动手打了清白的人（原版 PKFlag，FlagMs 内），被他打的人还手不算犯罪，杀了他不涨 PK 值；
 *  - Yellow：黄名，PK 值 100–199；
 *  - Red：红名，PK 值 ≥ 200：守卫见了就砍（死了掉不掉东西和红不红名无关，见 DeathDrops.slainBy）。
 * 红名压过灰名，灰名压过黄名（原版 PKLevel < 2 时灰名才显示）。
 */
enum PkStanding:
  case Clean, Brawler, Yellow, Red

object PkStanding:
  given JsonCodec[PkStanding] = EnumCodec.byName(values, _.toString)

/**
 * PK 规则（#1225，照原版 M2Server ObjBase.pas / ObjPlay.pas 与默认配置 M2Share.g_Config）：
 * 数在 tables/pk.tsv（#1577）：
 *  - 杀死不是红名、也不是灰名的玩家：凶手 PK 值 +KillPoints（原版 IncPkPoint(100)，「你犯了谋杀罪」）；
 *    杀灰名的不加（「你受到正当规则保护」），杀红名的什么都不算；宝宝杀的算主人的；
 *  - 打清白的玩家（或他的宝宝）：自己变灰名 FlagMs（原版 SetPKFlag：双方都不是红名、挨打的人自己不是灰名）；
 *  - PK 值在线每 DecayMs 降 1（原版 DecPkPointTime 2 分钟）：杀一个人 200 分钟（3 小时 20 分）降回 0；
 *  - 竞技地图（MapFlag.Fight）里打人、杀人都不算，死了也不掉东西（原版 boFightZone；本服带 FIGHT 的室内图除竞技场外都在地图表里写成整张安全区，见 SafeZone）；
 *  - 安全区（SafeZone）里不能打人、也不能被人打（原版 IsProtectTarget）。
 * 不做的：监狱、红名复活回红名村（用户 11-24 定不做监狱）、杀人扣幸运（本服没有人物幸运值）。
 */
object Pk:
  private def k[A](key: PkParams.Key[A]): A = Tuning.current.pk(key)

  def KillPoints: Int = k(PkParams.killPoints)
  def DecayMs: Long   = k(PkParams.decayMs)
  def FlagMs: Long    = k(PkParams.flagMs)
  /** 进图、传送后多久内不能打人也不挨人打（原版 IsProtectTarget：MapMoveTick 3 秒） */
  def ArrivalGraceMs: Long = k(PkParams.arrivalGraceMs)
  /** 新建角色的攻击模式（用户 11-29 #1438 定默认和平） */
  def DefaultAttackMode: AttackMode = k(PkParams.defaultAttackMode)

  /** 原版 PKLevel = PK 值 div 100：1 黄名，2 及以上红名（数在 pk.tsv） */
  def level(points: Int): Int = points / PointsPerLevel
  def PointsPerLevel: Int = k(PkParams.pointsPerLevel)
  /** 到这一级起红名 */
  def RedLevel: Int = k(PkParams.redLevel)

  /** 到这一级的 PK 值（说明用） */
  def pointsFor(level: Int): Int = level * PointsPerLevel

  def isRed(points: Int): Boolean = level(points) >= RedLevel

  /**
   * 攻击模式让不让打（#1438，原版 ObjBase.pas IsAttackTarget 玩家那段 + IsProperTarget 宝宝那段）：
   * meRed 是出手的玩家自己是不是红名，rival 是挨打的那一方背后的人（打宝宝按它的主人算）。
   *  - 全体：都能打，队友、自己的宝宝也打得到（用户 11-29 定照原版，推翻 #1274 的「同队无条件互不伤害」）；
   *  - 和平：只打怪，玩家和任何人的宝宝都不打；
   *  - 编组：队友（和队友的宝宝）不打，别的都打；
   *  - 行会（#1603，原版 HAM_GUILD）：本会和联盟行会的人（和他们的宝宝）不打，别的都打；
   *  - 善恶：自己不是红名只打红名，自己是红名只打不是红名的；
   *  - 自己的宝宝只有全体模式打得到。
   * 只管玩家和玩家一边（人、宝宝）之间；野怪、守卫任何模式都照打，安全区另看 SafeZone。
   */
  def allows(mode: AttackMode, meRed: Boolean, rival: Rival): Boolean = (mode, rival) match
    case (AttackMode.All, _)                       => true
    case (_, Rival.Myself)                         => false
    case (AttackMode.Peace, _)                     => false
    case (AttackMode.Group, Rival.Other(mate, _, _))  => !mate
    case (AttackMode.Guild, Rival.Other(_, _, kin))   => !kin
    case (AttackMode.RedWhite, Rival.Other(_, red, _)) => meRed != red

  def standing(points: Int, brawler: Boolean): PkStanding =
    if isRed(points) then PkStanding.Red
    else if brawler then PkStanding.Brawler
    else if level(points) > 0 then PkStanding.Yellow
    else PkStanding.Clean

  /** 杀了这个人算不算谋杀（他不是红名，也不是灰名） */
  def isMurder(victimPoints: Int, victimBrawler: Boolean): Boolean = !isRed(victimPoints) && !victimBrawler

  /** 挨打的人这一下会不会让打他的人变灰（原版 SetPKFlag：双方都不是红名、挨打的人自己不是灰名） */
  def brands(victimPoints: Int, victimBrawler: Boolean, attackerPoints: Int): Boolean =
    !isRed(victimPoints) && !isRed(attackerPoints) && !victimBrawler

/** 挨打的一方背后的人和出手的玩家是什么关系（攻击模式用，Pk.allows）。 */
enum Rival:
  /** 自己（打的是自己的宝宝） */
  case Myself
  /** 别人：mate 同队，red 红名，kin 本会或联盟行会的（#1603） */
  case Other(mate: Boolean, red: Boolean, kin: Boolean = false)

/**
 * 安全区（原版 InSafeZone：地图带 SAFE 标记，或离 StartPoint.txt 里的出生点横竖都不超过 Radius 格）。
 * 哪张图整张是、哪些出生点在地图表 tables/maps.tsv 的「安全区」列（#1544；出生点照 Mir176 StartPoint.txt，
 * 整张的是 #1230 用户定「店里算安全」的城里店铺、客栈、仓库、房屋）。
 */
object SafeZone:
  /** 横竖几格以内（pk.tsv 的 safeRadius） */
  def Radius: Int = Tuning.current.pk(PkParams.safeRadius)

  def covers(map: MapId, c: Cell): Boolean = Tuning.current.maps.safeArea(map) match
    case Some(SafeArea.Whole)          => true
    case Some(SafeArea.Around(points)) =>
      val r = Radius
      points.exists(p => math.abs(c.x - p.x) <= r && math.abs(c.y - p.y) <= r)
    case None                          => false
