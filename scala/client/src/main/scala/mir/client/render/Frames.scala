package mir.client.render

import mir.core.*
import mir.data.{ActionInfo, GateLook, MonsterActionTable, MonsterLook}
import mir.model.{ActKind, Cover, HitStyle, Sex}
import mir.protocol.ActionView

/** 动作 → 图库帧号，动作表照原版客户端 Actor.pas（HA、MA*）。 */
object Frames:
  /** 人物动作表 HA（每套衣服 600 帧）。 */
  object HA:
    val stand    = ActionInfo(0, 4, 4, 200, 0)
    val walk     = ActionInfo(64, 6, 2, 90, 2)
    val run      = ActionInfo(128, 6, 2, 120, 3)
    val hit      = ActionInfo(200, 6, 2, 85, 0)
    val heavyHit = ActionInfo(264, 6, 2, 90, 0)
    val bigHit   = ActionInfo(328, 8, 0, 70, 0)
    val spell    = ActionInfo(392, 6, 2, 60, 0)
    val struck   = ActionInfo(472, 3, 5, 70, 0)
    val die      = ActionInfo(536, 4, 4, 120, 0)

  val HumanFrames = 600

  /**
   * 武器外观（物品表「外观」）→ 图库和库里第几套（每套 600 帧，男女各一套）。外观 0～99 在 weapon（1.76 原版 GetWWeaponImg 只有这一个库）；
   * 100 起在 weapon2（之后版本客户端的第二个武器库，100 对应它的第 0 套：火龙神殿三灵器 102–104、龙炎之刃 109，#1759 按图标逐件对过）。
   */
  def weaponSet(shape: Int, sex: Int): (String, Int) =
    if shape >= Weapon2From then ("weapon2", (shape - Weapon2From) * 2 + sex) else ("weapon", shape * 2 + sex)

  private val Weapon2From = 100

  /**
   * 门那格补画的图（#1322）：(图库, 帧号)，按格子左上角加图自带偏移画（同原版 TClEvent.DrawEvent）。
   * 尸王的坑：原版 ClEvent.pas ET_DIGOUTZOMBI 画 WMon6 第 ZOMBIDIGUPDUSTBASE(420)+方向 帧，门上没有方向，固定用 0。
   */
  def gateLook(l: GateLook): (String, Int) = l match
    case GateLook.ZombiePit => ("mon6", 420)

  def finished(a: ActionView, now: Millis): Boolean = now - a.startedAt >= a.duration

  /** 动作的第几帧：循环动作按每帧时长循环，一次性动作按动作时长摊到各帧。 */
  private def frameOf(info: ActionInfo, a: ActionView, now: Millis, loop: Boolean): Int =
    if info.frames <= 1 then 0
    else
      val elapsed = math.max(0L, now - a.startedAt)
      if loop then ((elapsed / info.frameTime) % info.frames).toInt
      else
        val per = if a.duration > 0 then a.duration.toDouble / info.frames else info.frameTime.toDouble
        math.min(info.frames - 1, (elapsed / per).toInt)

  private def pick(info: ActionInfo, dir: Int, f: Int): Int = info.start + dir * (info.frames + info.skip) + f

  private def once(info: ActionInfo, a: ActionView, dir: Dir, now: Millis): Int = pick(info, dir.code, frameOf(info, a, now, loop = false))
  private def looped(info: ActionInfo, a: ActionView, dir: Int, now: Millis): Int = pick(info, dir, frameOf(info, a, now, loop = true))

  /** 野蛮冲撞：每冲一格放半圈跑步帧，左右脚轮流（原版 ActRushLeft / ActRushRight）。 */
  private def rush(a: ActionView, dir: Dir, now: Millis): Int =
    val per = mir.rules.Pace.RushStepMs / 3.0
    pick(HA.run, dir.code, ((math.max(0L, now - a.startedAt) / per).toInt) % HA.run.frames)

  /** 被推倒退：走路帧倒着放（原版 SM_BACKSTEP）。 */
  private def backstep(info: ActionInfo, a: ActionView, dir: Dir, now: Millis): Int =
    pick(info, dir.code, info.frames - 1 - frameOf(info, a, now, loop = false))

  /** 人物当前帧（0..599）。 */
  def human(a: ActionView, dir: Dir, now: Millis, dead: Boolean): Int =
    if dead && (a.kind != ActKind.Die || finished(a, now)) then pick(HA.die, dir.code, HA.die.frames - 1)
    else if finished(a, now) && a.kind != ActKind.Die then looped(HA.stand, a, dir.code, now)
    else
      a.kind match
        case ActKind.Walk   => once(HA.walk, a, dir, now)
        case ActKind.Run    => once(HA.run, a, dir, now)
        case ActKind.Rush   => rush(a, dir, now)
        case ActKind.Backstep => backstep(HA.walk, a, dir, now)
        case ActKind.Attack => once(HA.hit, a, dir, now)
        case ActKind.Heavy  => once(heavyPose(a), a, dir, now)
        case ActKind.Spell                => once(HA.spell, a, dir, now)
        case ActKind.Struck               => once(HA.struck, a, dir, now)
        case ActKind.Die | ActKind.Dead   => once(HA.die, a, dir, now)
        case ActKind.Stand | ActKind.DigUp | ActKind.DigDown => looped(HA.stand, a, dir.code, now)

  /**
   * Heavy 动作的身子：剑术（攻杀/刺杀/半月/烈火）和普通攻击一样用 ActHit（原版 HumActor.pas 把 SM_POWERHIT/LONGHIT/WIDEHIT/FIREHIT
   * 和 SM_HIT 归在一起），刀光贴图的偏移是按这个姿势做的；没带剑术的 Heavy（挖矿，原版 SM_HEAVYHIT）用 ActHeavyHit（#1361）。
   */
  private def heavyPose(a: ActionView): ActionInfo =
    a.hit.flatMap(swordLight).fold(HA.heavyHit)(_ => HA.hit)

  /**
   * 剑术刀光的图库和起始帧（原版 MagicEff.pas HitEffectBase[m_nHitEffectNumber-1]）。
   * 烈火原版 m_nHitEffectNumber=4 → 下标 3 = 3480（火焰爆发）；源码注释把 3480 标成 Prepared、3390 标成 Trigger 是反的，
   * 3390 是蓄火时剑上的小火团，原版只在注释掉的代码里用（#1361）。
   * 逐日剑法（#1764）在 magic6 库：GxxM2 客户端 MagicImageOffset.pas HitEffectBase[0, 13] = 512（注释：原来 510，为了帧数一致改 512），
   * 人物动作同普通一刀（Actor.pas SM_SWORDHIT 用 ActHit）。
   */
  def swordLight(style: HitStyle): Option[(String, Int)] = style match
    case HitStyle.Power  => Some("magic" -> 800)
    case HitStyle.Long   => Some("magic" -> 1410)
    case HitStyle.Wide   => Some("magic" -> 1700)
    case HitStyle.Fire   => Some("magic" -> 3480)
    case HitStyle.Sun    => Some("magic6" -> 512)
    case HitStyle.Normal => None

  /** 当前该画的刀光（图库、帧）：起始帧 + 方向×10 + 身子动作的同一帧序号（原版 HumActor.pas `idx + m_btDir*10 + (m_nCurrentFrame-m_nStartFrame)`）。 */
  def swordLightFrame(a: ActionView, dir: Dir, now: Millis): Option[(String, Int)] =
    if a.kind != ActKind.Heavy || finished(a, now) then None
    else a.hit.flatMap(swordLight).map((lib, base) => lib -> (base + dir.code * 10 + frameOf(HA.hit, a, now, loop = false)))

  /** 怪物当前帧（相对该怪的起始帧），画法差别按外观查 MonsterLook（和服务端共用）。石像状态（祖玛雕像没醒时）停在 ActDeath 第一帧。 */
  def monster(t: MonsterActionTable, style: MonsterLook, a: ActionView, dir: Dir, now: Millis, dead: Boolean, cover: Cover): Int =
    val deathDir = if style.deathNoDir then 0 else dir.code
    def stand    = looped(t.stand, a, if style.herb then 0 else dir.code, now)
    if dead then
      if a.kind == ActKind.Die && !finished(a, now) then once(t.die, a, dir, now)
      else pick(t.die, dir.code, t.die.frames - 1)
    else if cover == Cover.Stone then pick(t.death, deathDir, 0)
    else if finished(a, now) then stand
    else
      a.kind match
        case ActKind.Walk | ActKind.Run | ActKind.Rush =>
          if t.walk.frames > 0 then once(t.walk, a, dir, now) else pick(t.stand, dir.code, 0)
        case ActKind.Backstep =>
          if t.walk.frames > 0 then backstep(t.walk, a, dir, now) else pick(t.stand, dir.code, 0)
        case ActKind.Attack | ActKind.Heavy =>
          once(style.attackAction(t), a, dir, now)
        case ActKind.Spell => once(style.castAction(t), a, dir, now)
        case ActKind.Struck => if t.struck.frames > 0 then once(t.struck, a, dir, now) else stand
        case ActKind.DigUp =>
          if style.herb then pick(t.walk, 0, frameOf(t.walk, a, now, loop = false))
          else pick(t.death, deathDir, frameOf(t.death, a, now, loop = false))
        case ActKind.DigDown if style.digDownReversed =>
          pick(t.critical, dir.code, t.critical.frames - 1 - frameOf(t.critical, a, now, loop = false))
        case ActKind.DigDown => pick(t.death, if style.herb then 0 else deathDir, frameOf(t.death, a, now, loop = false))
        case ActKind.Stand | ActKind.Die | ActKind.Dead => stand

  /** 武器画在身体前还是后（原版 WORDER 表，按性别、帧号）。 */
  private val WOrder: Vector[String] = Vector(
    "000000001111111111111111111111110000000000001111000011110000111100000000111111111111111111111111000000000000000100000001000000010000000011111111111111111111111100111111001110010000000100000001011100001110001111100000111000001111111111111111111000000000000011110011011000110110001111100000111001111111111101111111000111000111101111010000110000001111100011001000111000010110000000001110111110000000001100000011000000111000011111111111011111110011001100010011001011111100010000011111111111111111111111111111000111110001111100011111000111110011111101111111111111111111111100011111000111110001111100011111",
    "000000001111111111111111111111110000000000001111000011110000111100000000111111111111111111111111000000000000000100000001000000010000000011111111111111111111111100111111001110010000000100000001111100001110001111100000111000001111111111111111111000000000000011110011011000110110001111100000111001111111111101111111000111000111101111010000110000001111100011001000111000010110000000001110111110000000001100000011000000111000011111111111011111110011001100010011001011111100010000011111111111111111111111111111000111110001111100011111000111110011111101111111111111111111111100011111000111110001111100011111"
  )

  /**
   * 身上特效（翅膀，#1769）在 humeffect 库的帧号，照原版 HumActor.pas：套号 n 从 (n-1)×600 起；
   * 站着时（身子帧 < 64）不跟身子走，按站立每帧时长自己在 方向×8 起的 8 帧里循环，其余动作和身子同一帧。
   */
  def humEffect(set: Int, bodyFrame: Int, dir: Dir, now: Millis): Int =
    val base = (set - 1) * HumanFrames
    if bodyFrame < HA.walk.start then base + dir.code * HumEffectStandFrames + ((now.value / HA.stand.frameTime) % HumEffectStandFrames).toInt
    else base + bodyFrame

  private val HumEffectStandFrames = 8

  /** 身上特效画在身子后面的方向（原版 DrawChr：朝下的 3、4、5 先画特效再画身子，其余方向身子画完再叠）。 */
  def humEffectBehind(dir: Dir): Boolean = BehindDirs(dir.code)

  private val BehindDirs: Set[Int] = Set(3, 4, 5)

  def weaponInFront(sex: Sex, frame: Int): Boolean =
    val row = WOrder(sex.code)
    frame >= 0 && frame < row.length && row.charAt(frame) == '1'

  /** 金币在地上的图：按数量换图（原版 GetGoldLooks）。 */
  def goldLook(n: Int): Int =
    if n >= 1000 then 116 else if n >= 500 then 115 else if n >= 300 then 114 else if n >= 100 then 113 else 112

  /** NPC 外观 → npc 库起始帧（原版 GetNpcOffset）。 */
  def npcOffset(appr: Int): Int = appr match
    case a if a <= 22                     => a * 60
    case 23                               => 1380
    case 24 | 25                          => (appr - 24) * 60 + 1470
    case 27 | 32                          => (appr - 26) * 60 + 1620 - 30
    case a if a == 26 || (a >= 28 && a <= 41) => (a - 26) * 60 + 1620
    case 42 | 43                          => 2580
    case a if a >= 44 && a <= 47          => 2640
    case a if a >= 48 && a <= 50          => (a - 48) * 60 + 2700
    case 51                               => 2880
    case 52                               => 2960
    case _                                => 0
