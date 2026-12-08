package mir.data

import mir.core.{Cell, Dir}

/** 飞行物特效：图库、起始帧、方向之间的帧间隔（飞斧 10，箭 1）、帧数；eightDirs：素材只有 8 个方向（否则 16 个）。 */
final case class MissileFx(lib: String, base: Int, stride: Int, frames: Int, eightDirs: Boolean = false):
  /** 从 from 飞向 to 时用的起始帧 */
  def frameFrom(from: Cell, to: Cell): Int =
    base + stride * (if eightDirs then from.dirTo(to).code else from.dir16(to))

/** 画在某一格上、不跟人走的一次性特效：图库、起始帧、帧数、每帧毫秒；blend：半透明叠加（原版 TMagicEff DrawBlend），否则照原样画（TNormalDrawEffect）。 */
final case class GroundFx(lib: String, start: Int, frames: Int, frameTime: Int, blend: Boolean = false)

/**
 * 出手时在目标周围随机几格落下的一阵特效（只是画面，伤害照出招算）：图库、各种的起始帧（每次随机挑一种）、帧数、每帧毫秒、
 * 落几个（least～most）、离目标几格内、每个最多推迟多少毫秒落。火龙神的全屏攻击（#1759）：天上劈下的红色火雷 Dragon 230/240/250/260/270 起各 5 帧，
 * 原版客户端 MagicEff.pas magic 80 的随机 EffectBase 230/240/250（5 帧），LOMCN Crystal 客户端 EvilMir 是 230+随机×10、5 帧 400ms、8～15 个、±7 格、推迟 1 秒内。
 */
final case class RainFx(lib: String, starts: Vector[Int], frames: Int, frameTime: Int, least: Int, most: Int, spread: Int, maxDelayMs: Int)

/**
 * 喷火球的画法（远程魔法 Strike.Bolt 用这套画，#1759 火龙神，照 LOMCN Crystal 客户端 EvilMir、原版 TFireDragon 的 81–83 号动作）：
 * 身子放 ActCritical（只有 3 个姿势：poses 把「目标在哪个方向」换成用哪个姿势的方向）、身上叠 castFx（姿势方向 × 10）；动作放到第 launchFrame 帧喷出火球（原版 Run 里 = 4）；
 * 火球 missile 从自己飞向目标（16 方向，dir16Lo～dir16Hi 以外的贴到边上：只画了朝左下这半边）；到了在目标身上炸开 impact。
 */
final case class BoltLook(poses: Map[Dir, Dir], castFx: AttackFx, launchFrame: Int, missile: MissileFx, missileFrameMs: Int, dir16Lo: Int, dir16Hi: Int, impact: GroundFx):
  /** 摆 pose 姿势时身上那套特效的起始帧（方向间隔 10） */
  def castFrame(pose: Dir): Int = castFx.base + pose.code * 10
  /** 打 to 方向的目标时摆哪个姿势 */
  def pose(to: Dir): Dir = poses.getOrElse(to, to)
  /** 火球从 from 飞向 to 用的起始帧 */
  def missileFrame(from: Cell, to: Cell): Int =
    missile.base + missile.stride * math.min(dir16Hi, math.max(dir16Lo, from.dir16(to)))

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
    digDownReversed: Boolean = false,
    /**
     * 原版客户端这一类自己在 CalcActorFrame 里算帧、不用 GetRaceByPM 的动作表时，照它写的动作表（服务端出招时长和客户端画帧都用它，Catalog.actions）。
     * 火龙神 TFireDragon、火龙守护兽 TDragonStatue（#1759）。
     */
    ownFrames: Option[MonsterActionTable] = None,
    /** 出手时在目标周围落的一阵特效（火龙神的火雷，#1759） */
    rain: Option[RainFx] = None,
    /** 远程魔法画成喷火球（火龙神，#1759） */
    bolt: Option[BoltLook] = None
):
  /** 攻击时放的那套帧 */
  def attackAction(t: MonsterActionTable): ActionInfo = attackAnim match
    case AttackAnim.Normal   => t.attack
    case AttackAnim.Critical => t.critical
  /** 施法（ActKind.Spell，喷火球）放的那套帧：有喷火球画法的放 ActCritical，否则同攻击 */
  def castAction(t: MonsterActionTable): ActionInfo = if bolt.isDefined then t.critical else attackAction(t)

object MonsterLook:
  private val Plain = MonsterLook()

  /** 火龙神殿的图库（原版 Data\Dragon.wil，外观 800–809 用它：Actor.pas aGetMonImg 80 → WDragonImg；素材来自 1.80 客户端，#1759） */
  val DragonLib = "dragon"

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
    78 -> MonsterLook(attackFx = Some(AttackFx("mon22", 3440))),
    // 火龙神（TFireDragon race 83，#1759，AxeMon.pas CalcActorFrame/LoadSurface）：只有一个朝向；站着 0–9；出手 SM_HIT 身子 40–59、
    // 身上叠 Dragon 60–79 的火圈，都是 20 帧、每帧 150ms；挨打原版放 0–9 每帧 300ms（3 秒），本服只放前两帧（挨打硬直跟动作时长走，3 秒会被打得出不了手）
    83 -> MonsterLook(fixedDir = true, attackFx = Some(AttackFx(DragonLib, 60, frames = Some(20), frameTime = Some(150))),
      rain = Some(RainFx(DragonLib, Vector(230, 240, 250, 260, 270), 5, 80, 8, 15, 7, 1000)),
      // 喷火球（Crystal EvilMir：SetDirection 目标在右、右下 → 姿势 0，左、左上 → 姿势 2，其余 → 姿势 1；身子 Dragon 10/20/30 起各 6 帧，
      // 身上叠 90/100/110 起 10 帧；火球 60 + 16 方向 × 10、方向夹在 7～12（130–189）；炸开 Dragon 200 起 20 帧 600ms）
      bolt = Some(BoltLook(
        poses = Map(Dir.DownRight -> Dir.Up, Dir.Right -> Dir.Up, Dir.Left -> Dir.Right, Dir.UpLeft -> Dir.Right,
          Dir.Up -> Dir.UpRight, Dir.UpRight -> Dir.UpRight, Dir.Down -> Dir.UpRight, Dir.DownLeft -> Dir.UpRight),
        castFx = AttackFx(DragonLib, 90, frames = Some(10), frameTime = Some(150)), launchFrame = 4,
        missile = MissileFx(DragonLib, 60, 10, 10), missileFrameMs = 50, dir16Lo = 7, dir16Hi = 12,
        impact = GroundFx(DragonLib, 200, 20, 30, blend = true))),
      ownFrames = Some(MonsterActionTable(
      stand = ActionInfo(0, 10, 0, 300, 0), walk = ActionInfo(0, 0, 0, 0, 0), attack = ActionInfo(40, 20, 0, 150, 0), critical = ActionInfo(10, 6, 4, 150, 0),
      struck = ActionInfo(0, 2, 8, 150, 0), die = ActionInfo(30, 6, 4, 150, 0), death = ActionInfo(0, 0, 0, 0, 0)))),
    // 火龙守护兽（TDragonStatue race 84–89，#1759）：不转身，站着只有一帧；出手 SM_LIGHTING 身子放外观起 10 帧（只有头几帧有图）、每帧 100ms，
    // 身上叠喷火雕像：race 84–86 是 Dragon 310 起、87–89 是 330 起，各 10 帧
    84 -> statue(310),
    87 -> statue(330)
  )

  private def statue(fire: Int): MonsterLook =
    val still = ActionInfo(0, 1, 9, 300, 0)
    MonsterLook(fixedDir = true, attackFx = Some(AttackFx(DragonLib, fire, frames = Some(10), frameTime = Some(100))), ownFrames = Some(MonsterActionTable(
      stand = still, walk = ActionInfo(0, 0, 0, 0, 0), attack = ActionInfo(0, 10, 0, 100, 0), critical = ActionInfo(0, 10, 0, 100, 0),
      struck = still, die = still, death = still)))

  /**
   * 同一种画法里个别外观另有的特效（按 Appr）。1.80 魔龙巨蛾 GeeM2 里是弓箭手的画法（RaceImg 45），
   * 但射出去的不是箭，是它自己图库里的毒刺（Mon22 350 + 10×方向，8 方向各 6 帧）。
   */
  private val byAppr: Map[Int, MonsterLook] = Map(
    210 -> MonsterLook(missile = Some(MissileFx("mon22", 350, 10, 6, eightDirs = true)))
  )

  /**
   * 出招格子里能写的特效（#1759）：地钉（赤月恶魔，spike：范围攻击时每个挨打的人脚下冒）；龙火（火龙守护兽：远程魔法打中时罩在目标身上，
   * Dragon 350 起 35 帧共 1.2 秒，原版客户端 MagicEff.pas magic 74 ExplosionFrame 35、LOMCN Crystal 客户端 DragonStatue 同此）。
   */
  def groundMarks(spike: GroundFx): Map[String, GroundFx] = Map(
    "地钉" -> spike,
    "龙火" -> GroundFx(DragonLib, 350, 35, 34, blend = true)
  )

  def of(raceImg: Int): MonsterLook = table.getOrElse(raceImg, Plain)
  def of(raceImg: Int, appr: Int): MonsterLook = byAppr.getOrElse(appr, of(raceImg))
  def of(d: MonsterDef): MonsterLook = of(d.raceImg, d.appr)

  /** 外观 → 图库（原版 Actor.pas aGetMonImg：每 10 个外观一个图库）。素材管线 tools/monsters.py monster_lib 同一条规则，按它导出图库。 */
  def lib(appr: Int): String = if appr / 10 == 80 then DragonLib else s"mon${appr / 10 + 1}"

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
    22 -> Map(0 -> 0, 1 -> 430, 2 -> 1290, 3 -> 1810),
    // 火龙神殿（Dragon 图库，#1759）：800 火龙神，802–804、805–807 两种朝向的火龙守护兽（原版 GetOffset 80）
    80 -> Map(0 -> 0, 1 -> 80, 2 -> 300, 3 -> 301, 4 -> 302, 5 -> 320, 6 -> 321, 7 -> 322)
  )
