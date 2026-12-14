package mir.world.skills

import mir.core.*
import mir.protocol.Anchor
import mir.protocol.Tone
import mir.rules.{Pace, RandomMove, SpellRules, Watch}
import mir.rules.Rng
import mir.world.*
import mir.world.Sounds.SpellPhase

/** 法师技能。公式出处 ref/Mir176 MagicManager.cs，特效照 MagicEff.pas。 */
object Wizard:
  private def fx(start: Int): Option[CastFx] = Some(CastFx("magic", start, 10, 60))

  /** 单体飞弹：火球术、大火球（飞过去炸开）、雷电术（从天而降）。打不死系加成等照技能伤害比例表（hitMagic）。 */
  final class Bolt(fly: Option[Int], override val castFx: Option[CastFx]) extends SkillHandler:
    def cast(c: SpellCtx)(using Rng): Effect =
      import c.*
      run(enemy.flatMap { t =>
        if !w.terrain.flyable(t.cell) then Left(Effect.Fail("被挡住了"))
        else
          val power = mcPower()
          val delay = fly.fold(SpellRules.StrikeDelayMs)(_ => SpellRules.flyMs(p.cell.chebyshev(t.cell)))
          sound(p.cell, SpellPhase.Fly)
          w.afterOn(t, delay) { t =>
            sound(t.cell, SpellPhase.Burst)
            hitMagic(t, power)
            fly.foreach(base => c.fx("magic", base + 170, 10, 50, Anchor.OnActor(t.id))) // 炸开
          }
          fly match
            case Some(base) => c.fx("magic", base + 10 + p.cell.dir16(t.cell) * 10, 6, 50, Anchor.OnActor(t.id), from = Some(p.cell), duration = Some(delay))
            case None       => c.fx("magic2", 10, 5, 80, Anchor.OnActor(t.id))
          Right(())
      })

  val FireBall      = Bolt(fly = Some(0), fx(0))
  val GreatFireBall = Bolt(fly = Some(400), fx(400))
  val Thunder       = Bolt(fly = None, Some(CastFx("magic2", 20, 3, 60)))

  /**
   * 寒冰掌（#1765，照 GxxM2 服务端 MagHbFireBall）：单体，冰掌飞过去 frostPalmDelayMs 后打中（不按远近）；
   * 打比自己等级低的有机会把它往后推（3 级才推得动，SpellRules.frostPalmPush），原地不动的怪、推不动的人机跳过（Shove）。
   * 打中玩家（含人机）按技能等级有机会减速他（#1773，官服公告；SpellRules.frostPalmSlows），被魔法躲避躲开、没打到的不减。
   * 特效照 GxxM2 客户端：起手 magic2 400（Effect 39），飞行 410 起每个 16 方向 10 帧取 4 帧，炸开 570 起 8 帧。
   */
  object FrostPalm extends SkillHandler:
    override val castFx = Some(CastFx("magic2", 400, 10, 60))
    def cast(c: SpellCtx)(using Rng): Effect =
      import c.*
      run(enemy.flatMap { t =>
        if !w.terrain.flyable(t.cell) then Left(Effect.Fail("被挡住了"))
        else
          val power = mcPower()
          val delay = SpellRules.FrostPalmDelayMs
          val dir   = p.cell.dirTo(t.cell)
          val push  = Option.unless(Shove.anchored(w, t))(SpellRules.frostPalmPush(p.level, levelOf(t), lv)).flatten
          sound(p.cell, SpellPhase.Fly)
          w.afterOn(t, delay) { t =>
            sound(t.cell, SpellPhase.Burst)
            c.fx("magic2", 570, 8, 50, Anchor.OnActor(t.id))
            val landed = strikeMagic(t, power) match
              case StrikeResult.Ignored | StrikeResult.Dodged => false
              case _                                          => !t.dead
            t match
              case victim: Player if landed && SpellRules.frostPalmSlows(lv) => w.conditions.slow(victim, SpellRules.FrostPalmSlowMs)
              case _                                                         => ()
            // 打着了才推（GxxM2 MagHbFireBall 推人在伤害生效之后；被魔法躲避躲开、停战挡下的不推，#1775）
            push.filter(_ => landed).foreach(n => w.grid.pushBack(t, dir, n): Unit)
          }
          c.fx("magic2", 410 + p.cell.dir16(t.cell) * 10, 4, 50, Anchor.OnActor(t.id), from = Some(p.cell), duration = Some(delay))
          Right(())
      })

  /**
   * 灭天火（#1765，照 GxxM2 服务端 MagMakeFireDay）：单体，heavenFireDelayMs 后打中；打不死系 ×1.5 在技能伤害比例表；
   * 打中玩家另烧掉他的魔法值 = 实际打掉的血 × heavenFireDrainPct%（扣魔防、乘伤害系数表之后，魔法盾之前；躲开、全被防住的不烧）。
   * 不按原版的扣魔防前威力：伤害系数（PK 减半等）自然带上（用户 12-14 #1968 定）。
   * 特效照 GxxM2 客户端：起手 magic2 130 起 6 帧（Effect 34），目标身上 140 起 10 帧。
   */
  object HeavenFire extends SkillHandler:
    override val castFx = Some(CastFx("magic2", 130, 6, 60))
    def cast(c: SpellCtx)(using Rng): Effect =
      import c.*
      run(enemy.map { t =>
        val power = mcPower()
        c.fx("magic2", 140, 10, 80, Anchor.OnActor(t.id))
        w.afterOn(t, SpellRules.HeavenFireDelayMs) { t =>
          sound(t.cell, SpellPhase.Burst)
          strikeMagic(t, power) match
            case StrikeResult.Wounded(dmg)                                       => w.vitals.burnMp(t, SpellRules.heavenFireDrain(dmg))
            case StrikeResult.Ignored | StrikeResult.Dodged | StrikeResult.Blocked => ()
        }
      })

  /**
   * 流星火雨（#1765，照 GxxM2 服务端 MagMeteoriteRain）：砸目标格（没选目标就是点的格）周围 meteorRadius 格内打得到的，
   * 放的那一下圈定挨砸的、算好威力，按 meteorHitsMs 的时刻各砸一下（原版两下各整份威力）；打不死系 ×1.5 在技能伤害比例表。
   * 特效照 GxxM2 客户端：起手 magic6 630（Effect 51），火雨 640 起 40 帧 × 55 毫秒落在目标格。
   */
  object MeteorRain extends SkillHandler:
    override val castFx = Some(CastFx("magic6", 630, 10, 60))
    def cast(c: SpellCtx)(using Rng): Effect =
      import c.*
      run(inReach(aim).map { _ =>
        val power = mcPower()
        val hit   = enemiesAround(aim, SpellRules.MeteorRadius)
        c.fx("magic6", 640, 40, 55, Anchor.OnCell(aim))
        SpellRules.meteorHitsMs.foreach { ms =>
          w.afterOn(p, ms)(_ => sound(aim, SpellPhase.Burst))
          hit.foreach(w.afterOn(_, ms)(hitMagic(_, power)))
        }
      })

  /** 直线穿透（MagPassThroughMagic）：地狱火 5 格、疾光电影 8 格。 */
  object HellFire extends SkillHandler:
    override val castFx = fx(920)
    def cast(c: SpellCtx)(using Rng): Effect =
      val cells = (1 to SpellRules.HellFireLength).map(c.p.cell.step(c.aimDir, _))
      cells.foreach(cell => c.fx("magic", 930, 6, 70, Anchor.OnCell(cell)))
      lineHit(c, cells)

  object Lightning extends SkillHandler:
    def cast(c: SpellCtx)(using Rng): Effect =
      val cells = (1 to SpellRules.LightningLength).map(c.p.cell.step(c.aimDir, _))
      c.fx("magic", 970 + c.aimDir16 * 10, 6, 50, Anchor.OnActor(c.p.id)) // TLightingThunder：在施法者身上按 16 方向画光束
      lineHit(c, cells)

  private def lineHit(c: SpellCtx, cells: Seq[Cell])(using Rng): Effect =
    import c.*
    val power = mcPower()
    cells.flatMap(w.occupants).distinctBy(_.id).filter(w.harms(p, _)).foreach(w.afterOn(_, SpellRules.StrikeDelayMs)(hitMagic(_, power)))
    Effect.Cast

  /** 目标周围 1 格（MagBigExplosion）：爆裂火焰、冰咆哮。 */
  final class Blast(burst: Int, override val castFx: Option[CastFx]) extends SkillHandler:
    def cast(c: SpellCtx)(using Rng): Effect =
      import c.*
      run(inReach(aim).map { _ =>
        val power = mcPower()
        val hit   = enemiesAround(aim, SpellRules.BlastRadius)
        c.fx("magic", burst, 20, 80, Anchor.OnCell(aim))
        hit.foreach(w.afterOn(_, SpellRules.BurstDelayMs)(hitMagic(_, power)))
      })

  val FireBang = Blast(1660, fx(1650))
  val IceStorm = Blast(3850, fx(3840))

  /** 地狱雷光：自己周围 2 格（MagElecBlizzard；不死系全额、其余十分之一写在技能伤害比例表）。 */
  object ThunderStorm extends SkillHandler:
    override val castFx = fx(1680)
    def cast(c: SpellCtx)(using Rng): Effect =
      import c.*
      val power = mcPower()
      enemiesAround(p.cell, SpellRules.ThunderStormRadius).foreach(w.afterOn(_, SpellRules.BurstDelayMs)(hitMagic(_, power)))
      Effect.Cast

  /** 火墙：目标格和上下左右共 5 格烧一阵（MagMakeFireCross / FireBurnEvent）。 */
  object FireWall extends SkillHandler:
    override val castFx = fx(1620)
    def cast(c: SpellCtx)(using Rng): Effect =
      import c.*
      run(inReach(aim).map { _ =>
        val damage = mcPower()
        val secs   = SpellRules.fireWallSecs(d, lv, mc)
        val cells  = List(aim.step(Dir.Up), aim.step(Dir.Left), aim, aim.step(Dir.Right), aim.step(Dir.Down))
        cells.filter(w.terrain.walkable).foreach(cell => w.conditions.addField(cell, FieldEffect.Fire(p.id, damage), secs * 1000L))
      })

  /** 抗拒火环：推开身边比自己等级低的（MagPushArround）；钉在原地的（原地不动的怪、推不动的人机，Shove）跳过。 */
  object Repel extends SkillHandler:
    override val castFx = fx(900)
    def cast(c: SpellCtx)(using Rng): Effect =
      pushAround(c)
      c.fx("magic", 900, 6, 80, Anchor.OnActor(c.p.id))
      Effect.Cast

  /** 推开身边一圈比自己等级低的（MagPushArround，抗拒火环和道士的气功波共用，#1766）；钉在原地的跳过。 */
  private[skills] def pushAround(c: SpellCtx)(using Rng): Unit =
    import c.*
    enemiesAround(p.cell, 1).filterNot(Shove.anchored(w, _)).foreach { a =>
      SpellRules.repelPush(p.level, levelOf(a), lv).foreach(n => w.grid.pushBack(a, p.cell.dirTo(a.cell), n): Unit)
    }

  /**
   * 瞬息移动：成功时传到当前地图的随机位置。
   * 有意偏离原版（MagSaceMove → MapRandomMove(HomeMap) 是传回回城点那张图，用户 11-24 定，#1177）；
   * 哪些图不许用见 RandomMove（带 NORANDOMMOVE 的图照原版、试炼房 #1560），不扣蓝（#1481 放开的只是随机传送卷，这里不跟）。
   */
  object SpaceMove extends SkillHandler:
    override val castFx = fx(1590)
    def cast(c: SpellCtx)(using rng: Rng): Effect =
      import c.*
      RandomMove.spaceMoveRefusal(c.w.mapDef).fold {
        if SpellRules.spaceMoveWorks(lv) then
          w.afterOn(p, Pace.SpellAnimMs) { p =>
            w.randomSpot.foreach(cell => w.roster.transfer(p, Place(w.mapId, cell)))
          }
        else w.out.notice(p, "瞬息移动失败", Tone.Bad)
        Effect.Cast
      }(Effect.Fail(_))

  object MagicShield extends SkillHandler:
    override val castFx = Some(CastFx("magic", 3880, 10, 60))
    def cast(c: SpellCtx)(using Rng): Effect =
      import c.*
      // 没有时限，只按挡伤上限破；开着再放一次就换成新盾（已挡量从 0 算）（用户 12-14 #1970 定；原版按 GetPower(魔法+15) 秒到期）
      w.conditions.addLasting(p, Status.Shielded(lv))
      w.out.notice(p, "魔法盾开启", Tone.System)
      Effect.Cast

  /** 诱惑之光（MagTamming）。 */
  object Tame extends SkillHandler:
    override val castFx = fx(1560)
    def cast(c: SpellCtx)(using Rng): Effect =
      import c.*
      (SpellRules.tamedBan(w.mapDef), target) match
        case (Some(ban), _) => Effect.Fail(ban.castRefusal)
        case (_, Some(m: Monster)) if m.master.contains(p.id) => Effect.Fail("已经是你的宝宝了")
        case (_, Some(m: Monster)) if w.isEnemy(p, m) =>
          val t     = SpellRules.TameTarget.of(m.defn, m.maxHp)
          val tamed = w.retinue.petsOf(p).count(pet => !pet.dead && !SpellRules.isSummoned(pet.defn.name))
          val blocker = SpellRules.tameCapBlocker(tamed).orElse(SpellRules.tameBlocker(t))
          run(inReach(m.cell).flatMap(_ => blocker.map(Effect.Fail(_)).toLeft(())).map { _ =>
            c.fx("magic", 1570, 10, 80, Anchor.OnActor(m.id))
            val name = displayName(m)
            SpellRules.tame(lv, t) match
              case SpellRules.TameOutcome.Tamed =>
                makePet(c, m)
                w.out.notice(p, s"$name 成了你的宝宝", Tone.Good)
              case SpellRules.TameOutcome.Seized(secs) =>
                w.conditions.seize(m, secs)
                w.out.notice(p, s"$name 被定住了 $secs 秒（挨打会醒），再试一次", Tone.System)
              case SpellRules.TameOutcome.Crazy(secs) =>
                w.conditions.enrage(m, secs)
                w.out.notice(p, s"$name 发狂了，$secs 秒内见谁打谁", Tone.Bad)
              case SpellRules.TameOutcome.Killed =>
                w.vitals.damage(m, m.hp, Some(p.id))
                w.out.notice(p, s"$name 被诱惑之光打死了", Tone.System)
              case SpellRules.TameOutcome.NoEffect =>
                w.out.notice(p, s"诱惑 $name 没有成功", Tone.System)
          })
        case _ => Effect.Fail("需要选中一只怪")

    /** 诱惑成功：认主、不再算刷怪点的、解除定住发狂、按技能等级加快走路出手。 */
    private def makePet(c: SpellCtx, m: Monster): Unit =
      if Watch(m.defn.name) then
        c.w.out.chronicle(Chronicle.BossTamed(m.defn.name, m.cell, c.p.charName, m.spawn.flatMap(c.w.spawner.nextRefill)))
      c.w.retinue.bind(m, c.p)
      m.target = None
      m.spawn = None
      m.statuses.remove(StatusKind.Seized)
      m.statuses.remove(StatusKind.Crazy)
      m.petLevel = c.lv
      MonsterAi.petPace(m)

  /** 圣言术：有机会直接打死不死系（MagTurnUndead）。 */
  object TurnUndead extends SkillHandler:
    override val castFx = Some(CastFx("magic", 3920, 10, 60))
    def cast(c: SpellCtx)(using Rng): Effect =
      import c.*
      run(enemyMonster.flatMap { m =>
        if !isUndead(m) then Left(Effect.Fail("圣言术只对不死系的怪有效"))
        else
          c.fx("magic", 3930, 16, 80, Anchor.OnActor(m.id))
          val name = displayName(m)
          if SpellRules.turnUndeadKills(p.level, m.defn.level, lv) then
            w.vitals.damage(m, m.hp, Some(p.id))
            w.out.notice(p, s"圣言术超度了 $name", Tone.Good)
          else
            provoke(m)
            w.out.notice(p, s"圣言术没有超度 $name", Tone.System)
          Right(())
      })
