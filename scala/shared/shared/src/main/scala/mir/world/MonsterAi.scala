package mir.world

import mir.core.*
import mir.model.*
import mir.protocol.Anchor
import mir.rules.{PetBody, Rng, SpellRules}
import mir.data.{Behavior, Hiding, Retarget, ShiftWhen, Strike, Venom}
import mir.terrain.{Path, Sight}
import mir.tuning.{MonsterAiParams as Ai, Tuning}

/**
 * 怪物每次思考做什么：按 Behavior 出招、藏身、附加本领、追人、闲逛。
 * 出处见 Behavior；多人时「目标」可以是任何一个玩家或宝宝。
 */
object MonsterAi:
  import Sounds.MonsterCry

  /** 怪物行为表 monster-ai.tsv（#1577），每次现查 */
  private def ai = Tuning.current.monsterAi

  /**
   * 怪的动作时长（也是这段时间里不能再动，#1582 搬进 monster-ai.tsv）：按动作表（素材）的帧数 × 帧间隔算，
   * 这种怪没有动作表时取 actionFallbackMs；挨打、钻地钻出、走路各有最短时长。
   */
  def ActionFallbackMs: Int = ai(Ai.actionFallbackMs)
  /** 怪挨打的最短硬直（没有动作表时就是它） */
  def StruckMinMs: Int = ai(Ai.struckMinMs)
  /** 怪走一步的最短时长 */
  def WalkMinMs: Int = ai(Ai.walkMinMs)

  /** 刚刷出来：按行为设好藏身状态、各项本领的初始状态。 */
  def init(w: World, m: Monster): Unit =
    given Rng = w.rngOf
    if m.style.fixedDir then w.grid.face(m, Dir.Up)
    m.behavior.hiding match
      case Hiding.Burrow(_, _) | Hiding.DigOut | Hiding.Centipede => m.cover = Cover.Buried
      case Hiding.Statue(_) =>
        m.cover = Cover.Stone
        m.style.statueDir.foreach(w.grid.face(m, _))
      case Hiding.Never => m.cover = Cover.Open
    m.extras = m.behavior.extras.flatMap(ExtraState.initial(_, m.defn.name, w.now)).toVector
    m.bornAt = w.now
    // 神兽出现时从地下钻出来（TElfMonster / TElfWarriorMonster 第一次 Run 发 RM_DIGUP）
    if m.extras.exists(_.isInstanceOf[ExtraState.Shapeshift]) then
      shinsuPace(m)
      digAnim(w, m, ActKind.DigUp): Unit

  def think(w: World, m: Monster): Unit =
    val rng = w.rngOf
    if w.now >= m.nextThink && w.now >= m.busyUntil then
      if m.dead then updateExtras(m)(deadTick(w, m, _))
      else if m.statuses.has(StatusKind.Seized) then
        // 被定住（诱惑之光、困魔咒）：站着不动不打
        m.nextThink = w.now + ai(Ai.thinkSeizedMs)
        if m.action.kind != ActKind.Stand && w.now >= m.action.startedAt + m.action.duration then w.grid.setAction(m, ActKind.Stand, 0)
      else
        m.nextThink = w.now + ai(Ai.thinkBaseMs) + rng.random(ai(Ai.thinkJitterMs))
        if m.action.kind != ActKind.Stand && w.now >= m.action.startedAt + m.action.duration then w.grid.setAction(m, ActKind.Stand, 0)
        val b = m.behavior
        if updateCover(w, m, b) then
          updateExtras(m)(extraTick(w, m, _))
          // 本领处理里放了动作（变身钻出、钻下）的，这回合不再出手走动
          if !m.dead && w.now >= m.busyUntil then
            b.strike match
              case Strike.Explode if w.now - m.bornAt > ai(Ai.explodeAfterMs) => explode(w, m)
              case s: Strike.Spawn                           => spawnTick(w, m, s)
              case _                                         => hunt(w, m, b)

  /**
   * 离主人太远就瞬移回去（拴绳和宝宝、人机随从共用，Retinue.leash），瞬移了就丢掉目标；返回是否瞬移了。
   * 主人换图、同图传送时宝宝跟着走在 Roster.transfer 里。
   */
  private def recall(w: World, m: Monster): Boolean =
    val moved = w.retinue.leash(m)
    if moved then m.target = None
    moved

  /**
   * 主人让宝宝休息时（#1386，ObjMon.pas TMonster.Run：m_boSlaveRelax 时不 SpaceMove、不 GotoTargetXY，
   * Think 里 IsProperTarget 不过就丢掉目标）：丢掉目标、原地站着，不追主人、不瞬移回去。
   */
  private def hunt(w: World, m: Monster, b: Behavior): Unit =
    val master = m.master.flatMap(w.actor)
    if w.hostility.resting(m) then m.target = None
    else if !(master.isDefined && recall(w, m)) then chase(w, m, b, master)

  private def chase(w: World, m: Monster, b: Behavior, master: Option[Actor]): Unit =
    // 追着的目标不看隐身（#2089 照原版：隐身只管找目标 SearchTarget；IsProperTarget 不看隐身，挨了打照样 SetTargetCreat 还手。
    // 隐身术放出时已把盯着他的怪的目标清掉（Taoist.makeInvisible），出手又会现身，所以只有戴隐身戒指的人打了怪会被还手）
    val kept = m.target.flatMap(w.actor).filter { t =>
      !t.dead && w.isEnemy(m, t) && w.hostility.seeks(m, t) && m.cell.chebyshev(t.cell) <= ai(Ai.keepTargetRange)
    }
    // 没目标时每回合找；有目标时按 retarget 定时重找，找到更近的就换，没找到继续追原来的（原版 SearchTarget 只在找到时 SetTargetCreat）
    val seeks = !(b.passive && master.isEmpty)
    val found =
      if seeks && (kept.isEmpty || searchDue(w, m, b.retarget)) then
        m.lastSearch = w.now
        val range = if m.isGuard then ai(Ai.guardSearch) else if master.isDefined then ai(Ai.petSearch) else b.strike match
          case s => reach(s).getOrElse(ai(Ai.monsterSearch))
        w.hostility.nearestEnemy(m, range)
      else None
    val target = found.orElse(kept)
    m.target = target.map(_.id)
    target match
      case Some(t) =>
        if !attack(w, m, b, t) && !m.isGuard && !b.rooted then stepToward(w, m, t.cell)
      case None =>
        master match
          case Some(ms) =>
            if m.cell.chebyshev(ms.cell) > ai(Ai.petFollowGap) then
              val pace = SpellRules.catchUpMs(m.defn.name).fold(m.walkInterval)(math.min(_, m.walkInterval))
              stepToward(w, m, ms.cell, pace)
          case None if m.isGuard || b.rooted => ()
          case None =>
            // 闲逛
            if w.rngOf.random(100) < ai(Ai.wanderPct) && w.grid.move(m, Dir.fromCode(w.rngOf.random(8)), run = false) then
              m.busyUntil = w.now + m.defn.walkSpeed + w.rngOf.random(ai(Ai.wanderPauseJitterMs))

  /** 已有目标时该不该重找最近的敌人。 */
  private def searchDue(w: World, m: Monster, r: Retarget): Boolean = r match
    case Retarget.Every(ms)  => w.now - m.lastSearch >= ms
    case Retarget.EachAttack => ready(w, m)
    case Retarget.Never      => false

  /**
   * 挨了 by 的打要不要改打它（AnimalObject.Struck）：没目标、当前目标就贴在身边一格（GetAttackDir）、
   * 或者 1/6 的机会，就改打 by（by 得是它能打的敌人，IsProperTarget）。所以怪贴身砸玩家时，宝宝一打就把它拉走。
   * 野怪、宝宝、发狂的怪都是这条；守卫原版是 SuperGuard（不走 AnimalObject.Struck），不进这里。
   */
  def struck(w: World, m: Monster, by: Actor): Unit =
    val current  = m.target.flatMap(w.actor).filter(!_.dead)
    val switches = current.forall(t => m.cell.chebyshev(t.cell) == 1) || w.rngOf.random(ai(Ai.struckSwitchOdds)) == 0
    if switches && w.isEnemy(m, by) then m.target = Some(by.id)

  // ---------------- 藏身 ----------------

  /** 先处理藏身状态。返回 false 表示这回合还藏着、不做别的。 */
  private def updateCover(w: World, m: Monster, b: Behavior): Boolean =
    def near(r: Int, strict: Boolean = false): Option[Actor] =
      w.hostility.nearestEnemy(m, r).filter(e => !strict || m.cell.chebyshev(e.cell) < r)
    (m.cover, b.hiding) match
      case (Cover.Stone, Hiding.Statue(wakeAll)) =>
        near(ai(Ai.statueWakeRange)).foreach { _ =>
          surface(w, m)
          if wakeAll then
            val r = ai(Ai.statueWakeAllRange)
            w.monsters.filter(o => o.cover == Cover.Stone && o.cell.chebyshev(m.cell) <= r && o.behavior.hiding.isInstanceOf[Hiding.Statue])
              .foreach(surface(w, _))
        }
        false
      case (Cover.Buried, h) =>
        val tooSoon = h == Hiding.Centipede && w.now - m.coverAt < ai(Ai.centipedeRestMs)
        if !tooSoon then
          // 食人花、触龙神：距离 < 4 格钻出（食人花的写在怪物表）；僵尸：≤ 3 格
          val e = h match
            case Hiding.Burrow(comeOut, _) => near(comeOut, strict = true)
            case Hiding.Centipede          => near(ai(Ai.centipedeOutRange), strict = true)
            case _                         => near(ai(Ai.buriedOutRange))
          e.foreach { _ =>
            surface(w, m)
            if h == Hiding.Centipede then w.vitals.heal(m, m.maxHp): Unit
          }
        false
      case (_, Hiding.Burrow(_, reach)) =>
        val t = m.target.flatMap(w.actor).filter(t => !t.dead && m.cell.chebyshev(t.cell) <= reach)
        t.orElse(w.hostility.nearestEnemy(m, reach)) match
          case None =>
            burrow(w, m)
            false
          case Some(e) =>
            m.target = Some(e.id)
            true
      case (_, Hiding.Centipede) =>
        if w.now - m.coverAt < ai(Ai.centipedeUpMinMs) then false
        else if w.hostility.nearestEnemy(m, ai(Ai.centipedeHideRange)).isEmpty && w.now - m.coverAt > ai(Ai.centipedeHideAfterMs) then
          burrow(w, m)
          false
        else true
      case _ => true

  private def digAnim(w: World, m: Monster, kind: ActKind): Int =
    val info = w.actTable(m).map(t => if kind == ActKind.DigDown || !m.style.herb then t.death else t.walk)
    val dur  = info.fold(ActionFallbackMs)(i => math.max(ai(Ai.digMinMs), i.frames * i.frameTime))
    w.grid.setAction(m, kind, dur)
    m.busyUntil = w.now + dur
    dur

  /** 钻出地面、石像醒来。 */
  private def surface(w: World, m: Monster): Unit =
    m.cover = Cover.Open
    m.coverAt = w.now
    digAnim(w, m, ActKind.DigUp)
    w.out.sound(m.cell, Sounds.monster(m.defn.appr, MonsterCry.Appear))

  private def burrow(w: World, m: Monster): Unit =
    m.target = None
    m.coverAt = w.now
    val dur = digAnim(w, m, ActKind.DigDown)
    w.afterOn(m, dur)(_.cover = Cover.Buried)

  // ---------------- 出招 ----------------

  private def power(w: World, m: Monster): Int = m.dc.lo + w.rngOf.random(math.max(0, m.dc.hi - m.dc.lo) + 1)

  /** 物理一下：扣防御；checkHit 时按怪的准确判命中。 */
  private def physical(w: World, m: Monster, t: Actor, pw: Int, checkHit: Boolean = true): StrikeResult =
    w.vitals.strike(Some(m), t, Blow(Defence.Armor, pw, accuracy = Option.when(checkHit)(m.hit)))

  /** 魔法一下：扣魔防；checkHit 时按怪的准确判命中（毒液、毒气）。 */
  private def magical(w: World, m: Monster, t: Actor, pw: Int, checkHit: Boolean = false): StrikeResult =
    w.vitals.strike(Some(m), t, Blow(Defence.MagicArmor, pw, accuracy = Option.when(checkHit)(m.hit)))

  /** 找目标的范围由出招定的（范围、远程魔法，两种出手取远的）；其余照 monster-ai.tsv 的 monsterSearch */
  private def reach(s: Strike): Option[Int] = s match
    case Strike.Area(r, _, _)    => Some(r)
    case Strike.Bolt(r, _, _, _) => Some(r)
    case Strike.Mix(u, r, _, _)  => (reach(u) ++ reach(r)).maxOption
    case _                       => None

  /** 攻击动作：按动作表放动画，播声音和特效。返回动画时长。只有一个朝向的怪摆回正向（火龙神喷火球时转过身）。 */
  private def swing(w: World, m: Monster, t: Option[Actor]): Int =
    if !m.style.fixedDir then t.foreach(t => w.grid.face(m, m.cell.dirTo(t.cell))) else w.grid.face(m, Dir.Up)
    val info = w.actTable(m).map(m.style.attackAction)
    val anim = info.fold(ActionFallbackMs)(i => i.frames * i.frameTime)
    w.grid.setAction(m, ActKind.Attack, anim)
    m.busyUntil = w.now + anim
    m.lastAttack = w.now
    w.out.sound(m.cell, Sounds.monster(m.defn.appr, MonsterCry.Attack))
    attackFx(w, m, t, info.fold(6)(_.frames), info.fold(100)(_.frameTime))
    anim

  /** 攻击时身上的特效（按外观查 MonsterLook）。 */
  private def attackFx(w: World, m: Monster, t: Option[Actor], frames: Int, frameTime: Int): Unit =
    m.style.attackFx.foreach { f =>
      val dir = (f.dir16, t) match
        case (true, Some(t)) => m.cell.dir16(t.cell)
        case (true, None)    => m.dir.code * 2
        case (false, _)      => m.dir.code
      val n  = f.frames.getOrElse(frames + f.extra)
      val ft = f.frameTime.getOrElse(frameTime)
      def show(m: Monster): Unit = w.out.effect(f.lib, f.base + dir * 10, n, ft, Anchor.OnActor(m.id))
      if f.atFrame > 0 then w.afterOn(m, f.atFrame.toLong * frameTime)(show) else show(m)
    }

  private def ready(w: World, m: Monster): Boolean = w.now - m.lastAttack >= m.attackInterval

  /** 能打就打（含冷却中原地等）；返回 false 表示够不着，要走近。两种出手的（Strike.Mix）能出手时按几率挑一种。 */
  private def attack(w: World, m: Monster, b: Behavior, t: Actor): Boolean = b.strike match
    case Strike.Mix(usual, rare, num, den) =>
      strikeWith(w, m, if ready(w, m) && w.rngOf.random(den) < num then rare else usual, t)
    case s => strikeWith(w, m, s, t)

  private def strikeWith(w: World, m: Monster, strike: Strike, t: Actor): Boolean =
    val rng = w.rngOf
    val d   = m.cell.chebyshev(t.cell)
    strike match
      case Strike.Melee | Strike.Magic | Strike.Split(_) | Strike.Gas | Strike.Explode =>
        if d > 1 then false
        else
          if !m.style.fixedDir then w.grid.face(m, m.cell.dirTo(t.cell))
          if ready(w, m) then
            strike match
              case Strike.Explode => explode(w, m)
              case s =>
                swing(w, m, Some(t))
                val pw = power(w, m)
                s match
                  case Strike.Melee => physical(w, m, t, pw): Unit
                  case Strike.Magic => magical(w, m, t, pw): Unit
                  case Strike.Split(ratio) =>
                    val ph = math.round(pw * ratio).toInt
                    if ph > 0 then physical(w, m, t, ph, checkHit = false): Unit
                    magical(w, m, t, pw - ph): Unit
                  case _ => gas(w, m, t, pw)
          true
      case Strike.Hold => true
      case Strike.Spit(poison) =>
        val dir = m.cell.dirTo(t.cell)
        val reach = ai(Ai.spitReach)
        if d > reach || m.cell.step(dir, d) != t.cell then false
        else
          w.grid.face(m, dir)
          if ready(w, m) then
            swing(w, m, Some(t))
            val pw = power(w, m)
            for k <- 1 to reach do
              w.occupants(m.cell.step(dir, k)).foreach { a =>
                if magical(w, m, a, pw, checkHit = true).connected && poison && !a.dead && rng.random(ai(Ai.spitPoisonOdds)) == 0 then
                  poisonGreen(w, a, m, ai(Ai.spitPoisonMs), ai(Ai.spitPoisonPower))
              }
          true
      case Strike.Missile(range, fly, poison) =>
        // 隔着墙不射，走近绕过去（用户 11-28 定，原版不看墙）
        if d < 1 || d > range || !Sight.clear(m.cell, t.cell, w.terrain.walkable) then false
        else
          if ready(w, m) then
            swing(w, m, Some(t))
            val delay = d * ai(Ai.missileDelayPerCellMs) + ai(Ai.missileDelayBaseMs)
            fly.foreach { f =>
              w.out.effect(f.lib, f.frameFrom(m.cell, t.cell), f.frames, 60, Anchor.OnActor(t.id),
                from = Some(m.cell), blend = false, duration = Some(delay))
            }
            val pw = power(w, m)
            w.afterOn(t, delay) { t =>
              if physical(w, m, t, pw, checkHit = false).connected && poison && !t.dead && rng.random(ai(Ai.missilePoisonOdds)) == 0 then
                poisonGreen(w, t, m, ai(Ai.missilePoisonMs), ai(Ai.missilePoisonPower))
            }
          true
      case Strike.Lightning =>
        if d <= ai(Ai.boltFleeRange) && rng.random(ai(Ai.boltFleeOdds)) == 0 && stepAway(w, m, t.cell) then true
        else if d >= ai(Ai.boltReach) then false
        else
          if ready(w, m) then
            swing(w, m, Some(t))
            val dir = m.cell.dirTo(t.cell)
            val pw  = power(w, m)
            (1 to ai(Ai.boltLength)).flatMap(k => w.occupants(m.cell.step(dir, k))).distinctBy(_.id).foreach(magical(w, m, _, pw): Unit)
          true
      case Strike.Area(range, venom, mark) =>
        if d < range && ready(w, m) then
          swing(w, m, Some(t))
          m.style.rain.foreach(rain(w, m, t.cell, _))
          val pw    = power(w, m)
          val delay = if venom.contains(Venom.Green) then ai(Ai.areaPoisonDelayMs) else ai(Ai.areaDelayMs)
          w.actorsNow.filter(a => w.isEnemy(m, a) && m.cell.chebyshev(a.cell) < range).foreach { a =>
            mark.foreach(f => w.out.effect(f.lib, f.start, f.frames, f.frameTime, Anchor.OnCell(a.cell), blend = f.blend))
            w.afterOn(a, delay) { a =>
              if magical(w, m, a, pw).connected && !a.dead then venom.foreach(afflict(w, m, a, _))
            }
          }
        true // 不动的怪：够不着就等人走近
      case Strike.Bolt(range, mark, splash, scale) =>
        if d >= range then false
        else
          if ready(w, m) then
            val pw = math.round(power(w, m) * scale).toInt
            m.style.bolt match
              case Some(look) => fireball(w, m, t, look, pw, splash)
              case None =>
                // 出手动作放完，魔法落到目标身上（罩在身上的特效跟着人走），再过 magicShotDelayMs 扣血
                val anim = swing(w, m, Some(t))
                w.afterOn(t, anim.toLong) { t =>
                  mark.foreach(f => w.out.effect(f.lib, f.start, f.frames, f.frameTime, Anchor.OnActor(t.id), blend = f.blend))
                  w.afterOn(t, ai(Ai.magicShotDelayMs).toLong)(t => splashed(w, m, t, splash).foreach(magical(w, m, _, pw): Unit))
                }
          true
      case Strike.Warp =>
        if ready(w, m) then
          swing(w, m, Some(t))
          physical(w, m, t, power(w, m)): Unit
        true
      case Strike.Spawn(_, _) => true
      case Strike.Mix(usual, _, _, _) => strikeWith(w, m, usual, t) // 表里不许套两层，走不到

  /** 出手时在目标周围随机几格落一阵特效（只是画面，火龙神的火雷，#1759）：个数、位置、种类、推迟都随机 */
  private def rain(w: World, m: Monster, at: Cell, r: mir.data.RainFx): Unit =
    val rng = w.rngOf
    val n   = r.least + rng.random(r.most - r.least + 1)
    (0 until n).foreach { _ =>
      val c     = Cell(at.x + rng.random(r.spread + r.spread + 1) - r.spread, at.y + rng.random(r.spread + r.spread + 1) - r.spread)
      val start = r.starts(rng.random(r.starts.size))
      w.afterOn(m, rng.random(r.maxDelayMs + 1).toLong)(_ => w.out.effect(r.lib, start, r.frames, r.frameTime, Anchor.OnCell(c), blend = true))
    }

  /** 范围魔法打到身上后附带的毒：带毒的一部分是麻痹、其余绿毒（触龙神），红毒只上红毒（火龙神，#1759）。 */
  private def afflict(w: World, m: Monster, a: Actor, v: Venom): Unit =
    val rng = w.rngOf
    v match
      case Venom.Green =>
        if rng.random(ai(Ai.areaPoisonOdds)) == 0 then
          if rng.random(ai(Ai.areaParalyzeOdds)) != 0 then poisonGreen(w, a, m, ai(Ai.areaPoisonMs), ai(Ai.areaPoisonPower))
          else paralyze(w, a, ai(Ai.areaParalyzeMs))
      case Venom.Red =>
        if rng.random(ai(Ai.areaRedPoisonOdds)) == 0 && w.conditions.poison(a, PoisonKind.Red, ai(Ai.areaRedPoisonMs).toLong, ai(Ai.areaRedPoisonPower), m.id) then
          a match
            case p: Player => w.out.notice(p, "你中了红毒（挨打加深）", mir.protocol.Tone.Bad)
            case _         => ()

  /** 目标和它身边 splash 格内同样是敌人的（溅射），目标在最前 */
  private def splashed(w: World, m: Monster, t: Actor, splash: Int): List[Actor] =
    t :: (if splash <= 0 then Nil else w.actorsNow.filter(a => a.id != t.id && !a.dead && w.isEnemy(m, a) && a.cell.chebyshev(t.cell) <= splash).toList)

  /**
   * 喷火球（#1759 火龙神，画法 MonsterLook.bolt）：转成对着目标的姿势、身上喷火，动作放到 launchFrame 帧火球飞出去，
   * 飞到时在目标身上炸开、目标和身边 splash 格内的敌人挨魔法（飞的时长同「远程」出招：每格 missileDelayPerCellMs + missileDelayBaseMs）。
   */
  private def fireball(w: World, m: Monster, t: Actor, look: mir.data.BoltLook, pw: Int, splash: Int): Unit =
    val pose = look.pose(m.cell.dirTo(t.cell))
    w.grid.face(m, pose)
    val info = w.actTable(m).map(m.style.castAction)
    val ft   = info.fold(MonsterAi.ActionFallbackMs)(_.frameTime)
    val anim = info.fold(ActionFallbackMs)(i => i.frames * i.frameTime)
    w.grid.setAction(m, ActKind.Spell, anim)
    m.busyUntil = w.now + anim
    m.lastAttack = w.now
    w.out.sound(m.cell, Sounds.monster(m.defn.appr, MonsterCry.Attack))
    val c = look.castFx
    w.out.effect(c.lib, look.castFrame(pose), c.frames.getOrElse(info.fold(1)(_.frames)), c.frameTime.getOrElse(ft), Anchor.OnActor(m.id))
    w.afterOn(m, look.launchFrame.toLong * ft) { m =>
      w.actor(t.id).filter(!_.dead).foreach { t =>
        val delay = m.cell.chebyshev(t.cell) * ai(Ai.missileDelayPerCellMs) + ai(Ai.missileDelayBaseMs)
        val f     = look.missile
        w.out.effect(f.lib, look.missileFrame(m.cell, t.cell), f.frames, look.missileFrameMs, Anchor.OnActor(t.id),
          from = Some(m.cell), blend = true, duration = Some(delay))
        w.afterOn(t, delay.toLong) { t =>
          val i = look.impact
          w.out.effect(i.lib, i.start, i.frames, i.frameTime, Anchor.OnActor(t.id), blend = i.blend)
          splashed(w, m, t, splash).foreach(magical(w, m, _, pw): Unit)
        }
      }
    }

  /** 毒气：判命中的魔法一下，打到身上有 1/20 麻痹。 */
  private def gas(w: World, m: Monster, t: Actor, pw: Int): Unit =
    if magical(w, m, t, pw, checkHit = true).connected && !t.dead && w.rngOf.random(ai(Ai.gasParalyzeOdds)) == 0 then paralyze(w, t, ai(Ai.gasParalyzeMs))

  private def poisonGreen(w: World, t: Actor, m: Monster, ms: Int, pw: Int): Unit =
    if w.conditions.poison(t, PoisonKind.Green, ms, pw, m.id) then
      t match
        case p: Player => w.out.notice(p, "你中毒了", mir.protocol.Tone.Bad)
        case _         => ()

  /** 麻痹（原版 STONE 状态）：这段时间不能动；被毒物躲避躲开就不提示（#1688）。 */
  private[world] def paralyze(w: World, t: Actor, ms: Int): Unit =
    if w.conditions.paralyze(t, ms) then
      t match
        case p: Player => w.out.notice(p, s"你被麻痹了（${ms / 1000} 秒）", mir.protocol.Tone.Bad)
        case _         => ()

  private def explode(w: World, m: Monster): Unit =
    val pw = power(w, m)
    w.actorsNow.filter(a => m.cell.chebyshev(a.cell) <= ai(Ai.explodeRange)).foreach(a => w.vitals.strike(Some(m), a, Blow(Defence.Blast, pw)): Unit)
    w.vitals.killWithoutReward(m)

  private def spawnTick(w: World, m: Monster, s: Strike.Spawn): Unit =
    m.minions.filterInPlace(id => w.actor(id).exists(!_.dead))
    if ready(w, m) then
      m.lastAttack = w.now
      w.hostility.nearestEnemy(m, ai(Ai.minionSearch)).filter(_ => m.minions.size < ai(Ai.minionMax)).foreach { t =>
        swing(w, m, None)
        w.catalog.monster(s.child).foreach { d =>
          w.afterOn(m, ai(Ai.minionDelayMs)) { m =>
            val at = if s.below then m.cell.step(Dir.Down) else m.cell
            w.spawner.spawnMonster(d, None, at, 1).foreach { c =>
              c.target = Some(t.id)
              m.minions += c.id
            }
          }
        }
      }

  // ---------------- 附加本领 ----------------
  // 每项本领的处理拿着它的旧状态、返回新状态；加一种本领在这几个 match 里各加一个分支。

  private def updateExtras(m: Monster)(f: ExtraState => ExtraState): Unit =
    val before = m.extras
    val after  = before.map(f)
    // 处理中变了身的，extras 已换成新形态的初始状态，不拿旧形态的结果盖掉
    if m.extras eq before then m.extras = after

  /** 活着时每回合 */
  private def extraTick(w: World, m: Monster, s: ExtraState): ExtraState = s match
    case r: ExtraState.Revive     => r
    case z: ExtraState.SummonZuma => summonZuma(w, m, z)
    case c: ExtraState.CowKing    => cowKing(w, m, c)
    case s: ExtraState.Shapeshift => shapeshift(w, m, s)

  /** 死了以后每回合 */
  private def deadTick(w: World, m: Monster, s: ExtraState): ExtraState = s match
    case r: ExtraState.Revive => tryRevive(w, m, r)
    case other                => other

  /** 刚死时 */
  def onDeath(w: World, m: Monster): Unit = updateExtras(m) {
    // 会复活的定好复活时间，尸体留到复活
    case r: ExtraState.Revive if r.left > 0 =>
      val at = w.now + (w.rngOf.random(ai(Ai.reviveDelayRandS)) + ai(Ai.reviveDelayMinS)) * 1000L
      val keep = at + ai(Ai.reviveCorpseExtraMs)
      if m.removeAt < keep then m.removeAt = keep
      r.copy(at = Some(at))
    case other => other
  }

  /**
   * 祖玛教主：每秒看一次血，比上次召唤时掉了一档（20%）就召 6~11 只祖玛怪；回满血档位复原（数在 monster-ai.tsv 的 zuma*）。
   * 换表改了档数（#1581）：按当前血量重定档位、这次不召（不然 5 档改 10 档会一口气补召、10 档改 5 档会漏召）。
   */
  private def summonZuma(w: World, m: Monster, z: ExtraState.SummonZuma): ExtraState =
    if w.now - z.lastCheck < ai(Ai.zumaCheckMs) then z
    else
      val steps   = ai(Ai.zumaHpSteps)
      val hpLevel = m.hp * steps / m.maxHp
      val level   = if m.hp >= m.maxHp then steps else if z.steps != steps then hpLevel else z.level
      if level > hpLevel && level > 0 && m.target.isDefined then
        m.minions.filterInPlace(id => w.actor(id).exists(!_.dead))
        val at = m.cell.step(m.dir)
        val n  = w.rngOf.random(ai(Ai.zumaBatchRand)) + ai(Ai.zumaBatchMin)
        val kinds = Ai.zumaMinionNames(ai)
        (0 until n).foreach { _ =>
          if m.minions.size < ai(Ai.zumaMaxMinions) then
            val kind = kinds(w.rngOf.random(kinds.size))
            w.catalog.monster(kind).flatMap(w.spawner.spawnMonster(_, None, at, ai(Ai.zumaSpawnRadius))).foreach { c =>
              c.cover = Cover.Open
              c.target = m.target
              m.minions += c.id
            }
        }
        ExtraState.SummonZuma(level - 1, steps, w.now)
      else ExtraState.SummonZuma(level, steps, w.now)

  /** 沃玛教主 CowKingMonster.Run：每 30 秒检查一次。被围住（8 格里 5 格走不了）就瞬移到目标身后，否则按血量狂暴。 */
  private def cowKing(w: World, m: Monster, c: ExtraState.CowKing): ExtraState =
    if w.now - c.lastCheck < ai(Ai.cowCheckMs) then c
    else
      val jumped = m.target.flatMap(w.actor).filter(!_.dead).exists { t =>
        val blocked = Dir.values.count(d => !w.canEnter(m.cell.step(d)))
        blocked >= ai(Ai.cowBlockedMin) && {
          val back = t.cell.step(t.dir.opposite)
          val to   = if w.canEnter(back) then Some(back) else w.freeCellNear(t.cell, ai(Ai.cowJumpRadius))
          to.foreach(w.grid.teleportActor(m, _))
          to.isDefined
        }
      }
      if jumped then c.copy(lastCheck = w.now)
      else
        val steps = ai(Ai.cowRageSteps)
        val level = steps - m.hp / math.max(1, m.maxHp / steps)
        // 换表改了档数（#1581）：档位按新档数重算，不算「变了一档」，这次不狂暴
        val was   = if c.steps != steps then level else c.level
        val (rage, rageAt) =
          if level >= ai(Ai.cowRageFromLevel) && level != was then advanceRage(w, m, Rage.Ready, w.now)
          else advanceRage(w, m, c.rage, c.rageAt)
        ExtraState.CowKing(level, steps, rage, rageAt, w.now)

  /** 狂暴阶段往前走：准备 8 秒（几乎不出手）→ 狂暴 8 秒（攻速、移速变快；boss 平时已比 400 毫秒快的不减速）→ 平静（恢复平时速度）。 */
  private def advanceRage(w: World, m: Monster, rage: Rage, since: Millis): (Rage, Millis) = rage match
    case Rage.Ready if w.now - since < ai(Ai.rageReadyMs) =>
      m.attackInterval = ai(Ai.rageReadyHitMs)
      (Rage.Ready, since)
    case Rage.Ready => advanceRage(w, m, Rage.Crazy, w.now)
    case Rage.Crazy if w.now - since < ai(Ai.rageCrazyMs) =>
      m.attackInterval = ai(Ai.rageCrazyHitMs)
      m.walkInterval = math.min(ai(Ai.rageCrazyWalkMs), m.baseWalkMs)
      (Rage.Crazy, since)
    case Rage.Crazy =>
      m.attackInterval = m.defn.attackSpeed
      m.walkInterval = m.baseWalkMs
      (Rage.Calm, since)
    case Rage.Calm => (Rage.Calm, since)

  /**
   * 神兽变身（TElfMonster.Run / TElfWarriorMonster.Run）：小神兽一有仗打就原地变大、从地里钻出；
   * 大神兽连续 Calm 那么久没仗打就钻下去，钻完变回小神兽。
   */
  private def shapeshift(w: World, m: Monster, s: ExtraState.Shapeshift): ExtraState =
    shinsuPace(m)
    val engaged = inFight(w, m)
    s.when match
      case ShiftWhen.Engaged =>
        if engaged then morph(w, m, s.into, emerge = true)
        s
      case ShiftWhen.Calm if engaged => s.copy(engagedAt = w.now)
      case ShiftWhen.Calm if w.now - s.engagedAt > SpellRules.ShinsuCalmMs =>
        m.target = None
        val dur = digAnim(w, m, ActKind.DigDown)
        w.afterOn(m, dur)(morph(w, _, s.into, emerge = false))
        s.copy(engagedAt = w.now)
      case ShiftWhen.Calm => s

  /**
   * 认了主的宝宝按宝宝等级定走路、出手间隔：召唤时、诱惑收服时、跟主人换图重新放出来时、换数值表时（World.retune）都调。
   * 召唤骷髅按 WhiteSkeleton 公式定走路（出手照数据表）；神兽、白虎（#1336）按 shinsuPace；
   * 收服的按 petWalkCap / petAttackCap 压到上限以内。
   */
  def petPace(m: Monster): Unit = SpellRules.breedOf(m.defn.name) match
    case Some(PetBreed.Skeleton) =>
      m.walkInterval = SpellRules.skeletonWalkMs(m.petLevel)
      m.attackInterval = SpellRules.skeletonHitMs(m.petLevel)
    case Some(PetBreed.Shinsu | PetBreed.WhiteTiger) => shinsuPace(m)
    case None =>
      m.walkInterval = math.min(m.defn.walkSpeed, SpellRules.petWalkCap(m.petLevel))
      m.attackInterval = math.min(m.defn.attackSpeed, SpellRules.petAttackCap(m.petLevel))

  /** 神兽按宝宝等级定走路、出手间隔（ResetElfMon）。 */
  private def shinsuPace(m: Monster): Unit =
    m.walkInterval = SpellRules.shinsuWalkMs(m.petLevel)
    m.attackInterval = SpellRules.shinsuHitMs(m.petLevel)

  /**
   * 有没有仗打：自己有活着的目标，或主人正按住攻击打着谁、Grudge.Ms 内挨过别的真人（或他的宝宝）打（原版 Master.TargetCret / LastHiter；
   * 主人挨打查挨打的账 Actor.assaults，#1542 起和守卫、人机共用一份；只认真人和他的宝宝打的，怪、人机打的不算）。
   */
  private def inFight(w: World, m: Monster): Boolean =
    def alive(id: ActorId) = w.actor(id).exists(!_.dead)
    val mine = m.target.exists(alive)
    val masters = m.master.flatMap(w.player).exists { p =>
      p.foe(w.now).exists(alive) ||
        p.recentHitter(w.now).flatMap(w.actor).flatMap(w.retinue.personOf).exists(_.id != p.id)
    }
    mine || masters

  /**
   * 原地变成 into 那种怪（MakeClone）：主人、宝宝等级、目标、身上状态都留着；召唤的按召唤加成和新形态底数重算身板，
   * 血量按比例换算；emerge 时放钻出动作。
   */
  private def morph(w: World, m: Monster, into: MonsterName, emerge: Boolean): Unit =
    w.catalog.monster(into).foreach { d =>
      given Rng = w.rngOf
      val ratio = m.hp.toDouble / math.max(1, m.maxHp)
      m.morph(d)
      val body = m.summoning.fold(PetBody.of(d))(_.body(d))
      w.vitals.shape(m, body, Some(math.max(1, math.round(body.hp * ratio).toInt)))
      m.extras = m.behavior.extras.flatMap(ExtraState.initial(_, m.defn.name, w.now)).toVector
      shinsuPace(m)
      if emerge then
        digAnim(w, m, ActKind.DigUp): Unit
        w.out.sound(m.cell, Sounds.monster(d.appr, MonsterCry.Appear))
    }

  /** 死了的僵尸过几秒爬起来（ZilKinZombi.Run）：血上限减半，再打死经验也减半。 */
  private def tryRevive(w: World, m: Monster, r: ExtraState.Revive): ExtraState =
    r.at.filter(at => r.left > 0 && w.now >= at) match
      case None                         => r
      case Some(_) if !w.canEnter(m.cell) => r.copy(at = Some(w.now + ai(Ai.reviveRetryMs)))
      case Some(_) =>
        w.vitals.setMaxHp(m, math.max(1, m.maxHpNow / ai(Ai.reviveHpDiv)))
        w.vitals.reviveMonster(m)
        digAnim(w, m, ActKind.DigUp)
        ExtraState.Revive(r.left - 1, None, r.times + 1)

  // ---------------- 移动 ----------------

  /** 朝 t 走一格，走成了歇 pace 毫秒（默认自己的走路间隔）。 */
  def stepToward(w: World, m: Monster, t: Cell, pace: Int): Unit =
    if w.grid.move(m, m.cell.dirTo(t), run = false) then m.busyUntil = w.now + pace
    else
      Path.find(w.walkableFor(m), m.cell, t, ai(Ai.pathMaxSteps), adjacent = true).flatMap(_.headOption) match
        case Some(d) if w.grid.move(m, d, run = false) => m.busyUntil = w.now + pace
        case _                                    => m.busyUntil = w.now + ai(Ai.stepFailPauseMs)

  def stepToward(w: World, m: Monster, t: Cell): Unit = stepToward(w, m, t, m.walkInterval)

  private def stepAway(w: World, m: Monster, t: Cell): Boolean =
    val away = m.cell.dirTo(t).opposite
    List(away, away.turn(1), away.turn(-1)).exists { d =>
      val ok = w.grid.move(m, d, run = false)
      if ok then m.busyUntil = w.now + m.walkInterval
      ok
    }
