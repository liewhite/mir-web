package mir.data

import mir.core.{Cell, Dir}

/** 飞行物特效：图库、起始帧、方向之间的帧间隔（飞斧 10，箭 1）、帧数；eightDirs：素材只有 8 个方向（否则 16 个）。 */
final case class MissileFx(lib: String, base: Int, stride: Int, frames: Int, eightDirs: Boolean = false):
  /** 从 from 飞向 to 时用的起始帧 */
  def frameFrom(from: Cell, to: Cell): Int =
    base + stride * (if eightDirs then from.dirTo(to).code else from.dir16(to))

/** 画在某一格上、不跟人走的一次性特效：图库、起始帧、帧数、每帧毫秒（原版 TNormalDrawEffect，不半透明）。 */
final case class GroundFx(lib: String, start: Int, frames: Int, frameTime: Int)

/**
 * 攻击时身上的特效（原版 TGasKuDeGi.LoadSurface 等）：图库、起始帧（方向间隔 10）；
 * dir16：按 16 方向朝目标；extra：比攻击动作多放几帧；frames：固定帧数（不跟攻击动作走）；
 * atFrame：攻击动作放到第几帧（从 0 数）才出现（原版 RunFrameAction）；frameTime：特效自己的每帧毫秒（不跟攻击动作走）。
 */
final case class AttackFx(
    lib: String,
    base: Int,
    dir16: Boolean = false,
    extra: Int = 0,
    frames: Option[Int] = None,
    atFrame: Int = 0,
    frameTime: Option[Int] = None
)

/** 攻击放哪套帧。 */
enum AttackAnim:
  /** ActAttack */
  case Normal
  /** ActCritical（触龙神） */
  case Critical

/**
 * 按外观编号（数据表 RaceImg）的特殊画法和特效：原版客户端按 RaceImg 选不同的类（TKillingHerb、TSculptureMon、
 * TGasKuDeGi 等，见 ref/mir2delphi Actor.pas / AxeMon.pas）。服务端出招、钻地动画时长和客户端画帧都查这一张表，
 * RaceImg 的数字只出现在这里。
 */
final case class MonsterLook(
    /** 食人花家族（TKillingHerb）：站立不分方向，钻出用走路帧、钻回用 ActDeath */
    herb: Boolean = false,
    /** 只有一个朝向，不转身（TKillingHerb、TBeeQueen 家族） */
    fixedDir: Boolean = false,
    /** ActDeath 只有一个方向（变异骷髅、祖玛雕像、祖玛教主） */
    deathNoDir: Boolean = false,
    attackAnim: AttackAnim = AttackAnim.Normal,
    /** 石像状态时朝哪（祖玛教主坐像朝左下） */
    statueDir: Option[Dir] = None,
    attackFx: Option[AttackFx] = None,
    /** 远程攻击飞出去的东西（飞斧、刺、箭）；没有的远程怪只放攻击动作 */
    missile: Option[MissileFx] = None,
    /** 钻下去倒放 ActCritical（大神兽变回小神兽，TSkeletonOma SM_DIGDOWN race 55）；否则正放 ActDeath */
    digDownReversed: Boolean = false
):
  /** 攻击时放的那套帧 */
  def attackAction(t: MonsterActionTable): ActionInfo = attackAnim match
    case AttackAnim.Normal   => t.attack
    case AttackAnim.Critical => t.critical

object MonsterLook:
  private val Plain = MonsterLook()

  private val table: Map[Int, MonsterLook] = Map(
    13 -> MonsterLook(herb = true), // 食人花
    15 -> MonsterLook(missile = Some(MissileFx("mon3", 447, 10, 3))), // 掷斧骷髅：飞斧
    16 -> MonsterLook(attackFx = Some(AttackFx("mon3", 1444))), // 洞蛆毒气
    20 -> MonsterLook(attackFx = Some(AttackFx("mon4", 1800, extra = 1))), // 火焰沃玛
    21 -> MonsterLook(attackFx = Some(AttackFx("mon4", 1900))), // 沃玛教主
    22 -> MonsterLook(missile = Some(MissileFx("mon3", 2967, 10, 3))), // 刺
    23 -> MonsterLook(deathNoDir = true), // 变异骷髅
    33 -> MonsterLook(herb = true, fixedDir = true, attackAnim = AttackAnim.Critical), // 触龙神
    34 -> MonsterLook(herb = true, fixedDir = true),
    35 -> MonsterLook(herb = true, fixedDir = true),
    40 -> MonsterLook(attackFx = Some(AttackFx("mon5", 350, dir16 = true))), // 僵尸电光
    43 -> MonsterLook(fixedDir = true), // 角蝇巢（TBeeQueen）
    45 -> MonsterLook(missile = Some(MissileFx("effect", 272, 1, 1))), // 弓箭手：箭
    48 -> MonsterLook(deathNoDir = true), // 祖玛雕像
    49 -> MonsterLook(deathNoDir = true, statueDir = Some(Dir.DownLeft), attackFx = Some(AttackFx("mon7", 1680, frames = Some(9)))), // 祖玛教主
    52 -> MonsterLook(attackFx = Some(AttackFx("mon4", 3590))), // 楔蛾
    53 -> MonsterLook(attackFx = Some(AttackFx("mon3", 3590))), // 粪虫
    // 大神兽（TWarriorElfMonster）：攻击第 5 帧在脚下喷火 Mon18 820 + 10×方向 + 1 起 5 帧、每帧 100ms（WARRIORELFFIREBASE）
    55 -> MonsterLook(attackFx = Some(AttackFx("mon18", 821, frames = Some(5), atFrame = 5, frameTime = Some(100))), digDownReversed = true),
    // 魔龙教主（TBanyaGuardMon race 78）：普攻时身上 Mon22 3440 + 10×方向的刀光
    78 -> MonsterLook(attackFx = Some(AttackFx("mon22", 3440)))
  )

  /**
   * 同一种画法里个别外观另有的特效（按 Appr）。1.80 魔龙巨蛾 GeeM2 里是弓箭手的画法（RaceImg 45），
   * 但射出去的不是箭，是它自己图库里的毒刺（Mon22 350 + 10×方向，8 方向各 6 帧）。
   */
  private val byAppr: Map[Int, MonsterLook] = Map(
    210 -> MonsterLook(missile = Some(MissileFx("mon22", 350, 10, 6, eightDirs = true)))
  )

  def of(raceImg: Int): MonsterLook = table.getOrElse(raceImg, Plain)
  def of(raceImg: Int, appr: Int): MonsterLook = byAppr.getOrElse(appr, of(raceImg))
  def of(d: MonsterDef): MonsterLook = of(d.raceImg, d.appr)

  /** 外观 → 图库（原版 Actor.pas aGetMonImg：每 10 个外观一个图库）。素材管线 tools/monsters.py monster_lib 同一条规则，按它导出图库。 */
  def lib(appr: Int): String = s"mon${appr / 10 + 1}"

  /**
   * 外观 → 图库里的起始帧（原版 Actor.pas GetOffset）：外观的十位以上是图库号、个位是库里第几只，各图库每只占的帧数不同。
   * #1540 前在 tools/monsters.py monster_offset 算好写进 game.json。
   */
  def offset(appr: Int): Int =
    if appr >= 1000 then 0
    else
      val (lib, pos) = (appr / 10, appr % 10)
      lib match
        case 0 => pos * 280
        case 1 => pos * 230
        case 2 | 3 | 7 | 8 | 9 | 10 | 11 | 12 | 14 | 15 | 16 | 49 | 50 | 51 | 52 | 53 => pos * 360
        case 4  => if pos == 1 then 600 else pos * 360
        case 5  => pos * 430
        case 6  => pos * 440
        case 17 => OffsetTables(17).getOrElse(pos, pos * 350)
        case 13 => OffsetTables(13).getOrElse(pos, pos * 360)
        case l  => OffsetTables.get(l).fold(0)(_.getOrElse(pos, 0))

  private val OffsetTables: Map[Int, Map[Int, Int]] = Map(
    13 -> Map(0 -> 0, 1 -> 360, 2 -> 440, 3 -> 550),
    17 -> Map(2 -> 920),
    18 -> Map(0 -> 0, 1 -> 520, 2 -> 950),
    19 -> Map(0 -> 0, 1 -> 370, 2 -> 810, 3 -> 1250, 4 -> 1630, 5 -> 2010, 6 -> 2390),
    20 -> Map(0 -> 0, 1 -> 360, 2 -> 720, 3 -> 1080, 4 -> 1440, 5 -> 1800, 6 -> 2350, 7 -> 3060),
    21 -> Map(0 -> 0, 1 -> 460, 2 -> 820, 3 -> 1180, 4 -> 1540, 5 -> 1900, 6 -> 2440, 7 -> 2570, 8 -> 2700),
    22 -> Map(0 -> 0, 1 -> 430, 2 -> 1290, 3 -> 1810)
  )
