package mir.world.skills

import mir.core.*
import mir.protocol.{Anchor, Tone}
import mir.rules.SpellRules
import mir.data.Ward
import mir.model.Skill
import mir.rules.Rng
import mir.world.*
import mir.world.Sounds.SpellPhase

/** 道士技能。公式出处 ref/Mir176 MagicManager.cs，特效照 MagicEff.pas。 */
object Taoist:
  private def fx(start: Int): Option[CastFx] = Some(CastFx("magic", start, 10, 60))

  /** 放出去的治疗有没有人收到（都满血就不加熟练度） */
  private def healed(any: Boolean): Effect = if any then Effect.Cast else Effect.Spent

  /** 治愈术：选中的是自己人就治它，否则治自己；血慢慢回（SpellCtx.mend）。 */
  object Healing extends SkillHandler:
    override val castFx = fx(200)
    def cast(c: SpellCtx)(using Rng): Effect =
      import c.*
      val who = friendOrSelf
      c.fx("magic", 200, 10, 60, Anchor.OnActor(who.id))
      healed(mend(who, SpellRules.heal(d, lv, sc, luck)))

  /** 群体治疗术：中心周围 1 格的自己人（MagBigHealing）。 */
  object GroupHealing extends SkillHandler:
    override val castFx = fx(1790)
    def cast(c: SpellCtx)(using Rng): Effect =
      import c.*
      val heal   = SpellRules.heal(d, lv, sc, luck)
      val center = friendCenter
      val any    = friendsAround(center, SpellRules.GroupRadius).map(mend(_, heal)).foldLeft(false)(_ || _)
      c.fx("magic", 1800, 10, 80, Anchor.OnCell(center))
      healed(any)

  /**
   * 施毒术：灰色药粉绿毒、黄色药粉红毒；两种都带着时每次换一种。
   * 怪物表「免疫 中毒」的怪（火龙神）先回「毒不了」，不扣药粉、不耗蓝、不出手（#1775）。
   */
  object Poisoning extends SkillHandler:
    override val castFx = fx(600)
    def cast(c: SpellCtx)(using Rng): Effect =
      import c.*
      run(enemy.filterOrElse(!w.conditions.warded(_, Ward.Poison), Effect.Fail("这个目标毒不了")).flatMap { t =>
        poisonPowder(t).map { (a, kind) =>
          consume(a)
          p.lastPoison = Some(kind)
          val dose = SpellRules.poisonDose(d, lv, sc, kind)
          w.conditions.poison(t, kind, dose.secs * 1000L, dose.power, p.id)
          c.fx("magic", 610, 10, 60, Anchor.OnActor(t.id))
        }
      })

  /** 灵魂火符：要护身符。飞符 1160 起每方向 10 帧取 3 帧，命中炸开 1360 起 10 帧（PlayScn.pas mtExploBujauk 10 号；1320 是幽灵盾的落地光）。 */
  object SoulFireBall extends SkillHandler:
    def cast(c: SpellCtx)(using Rng): Effect =
      import c.*
      run(enemy.flatMap { t =>
        charm.map { a =>
          consume(a)
          val power = SpellRules.scDamage(d, lv, sc, luck)
          val delay = SpellRules.flyMs(p.cell.chebyshev(t.cell))
          c.fx("magic", 1160 + p.cell.dir16(t.cell) * 10, 3, 60, Anchor.OnActor(t.id), from = Some(p.cell), duration = Some(delay))
          sound(p.cell, SpellPhase.Fly)
          w.afterOn(t, delay) { t =>
            sound(t.cell, SpellPhase.Burst)
            hitMagic(t, power)
            c.fx("magic", SoulFireBurst, 10, 50, Anchor.OnActor(t.id))
          }
        }
      })

  /** 幽灵盾（魔防）、神圣战甲术（防御）：中心周围 3 格的自己人（MagMakeDefenceArea）。 */
  final class DefenceUp(magic: Boolean, burst: Int) extends SkillHandler:
    def cast(c: SpellCtx)(using Rng): Effect =
      import c.*
      run(charm.map { a =>
        consume(a)
        val secs   = SpellRules.defenceUpSecs(d, lv, sc, luck)
        val center = friendCenter
        friendsAround(center, SpellRules.DefenceRadius).foreach { a =>
          w.conditions.defenceUp(a, magic = magic, SpellRules.defenceUpAmount(levelOf(a)), secs)
        }
        charmFly(center, burst, 16, 50)
      })

  /** 灵魂火符命中的炸开帧（原版 MagExplosionBase 1360） */
  val SoulFireBurst = 1360

  val SoulShield = DefenceUp(magic = true, burst = 1320)
  val HolyArmor  = DefenceUp(magic = false, burst = 1340)

  /** 困魔咒：目标周围 1 格等级够低的怪定住，四周围一圈光（MagMakeHolyCurtain）。 */
  object HolyCurtain extends SkillHandler:
    override val castFx = fx(1380)
    def cast(c: SpellCtx)(using Rng): Effect =
      import c.*
      run(inReach(aim).flatMap(_ => charm).map { a =>
        consume(a)
        val secs   = SpellRules.holyCurtainSecs(d, lv, sc)
        val caught = enemiesAround(aim, SpellRules.GroupRadius).collect {
          // 只困野怪（原版 MagMakeHolyCurtain：m_Master = nil）
          case m: Monster if m.master.isEmpty && SpellRules.holyCurtainCatches(p.level, m.defn.level) => m
        }
        caught.foreach(w.conditions.seize(_, secs))
        if caught.nonEmpty then
          List((-1, -2), (1, -2), (-2, -1), (2, -1), (-2, 1), (2, 1), (-1, 2), (1, 2)).foreach { (dx, dy) =>
            w.conditions.addField(Cell(aim.x + dx, aim.y + dy), FieldEffect.HolyCurtain, secs * 1000L)
          }
          w.out.notice(p, s"困住 ${caught.size} 只怪 $secs 秒（挨打会醒）", Tone.System)
        else w.out.notice(p, "没有困住怪（要比你低几级的怪才困得住）", Tone.System)
      })

  /**
   * 召唤宝宝：召出哪种、占谁的名额按宝宝表 pets.tsv 查（召唤骷髅 48 级起是白虎、占骷髅的名额，#1539），
   * 一个名额最多 SpellRules.SummonsEach 只；按技能等级和主人道术上限加成（SpellRules.summonedBody）。
   */
  final class Summon(summon: Skill, override val castFx: Option[CastFx]) extends SkillHandler:
    def cast(c: SpellCtx)(using Rng): Effect =
      import c.*
      val breed = SpellRules.summonBreed(summon, p.level)
      val pet   = SpellRules.petOf(breed)
      val slot  = SpellRules.slotOf(breed)
      val have = w.roster.summoned(p).count(_ == slot) // 变了身的大神兽也算神兽，白虎算骷髅
      charm match
        case Left(fail) => fail
        case Right(_) if have >= SpellRules.SummonsEach =>
          Effect.Fail(if pet == slot then s"${pet.value}最多 ${SpellRules.SummonsEach} 只" else s"${slot.value}和${pet.value}一共最多 ${SpellRules.SummonsEach} 只")
        case Right(a) =>
          w.catalog.monster(pet) match
            case None => Effect.Fail("召唤失败")
            case Some(md) =>
              consume(a)
              w.roster.conjure(p, md, lv, p.cell.step(p.dir)).foreach(m => c.fx("magic", 1500, 10, 60, Anchor.OnActor(m.id)))
              Effect.Cast

  val SummonSkeleton = Summon(Skill.SummonSkeleton, fx(1500))
  val SummonShinsu   = Summon(Skill.SummonShinsu, None)

  /** 隐身：盯着他的怪（看不穿隐身的）丢掉目标。 */
  private def makeInvisible(w: World, a: Actor, secs: Int): Unit =
    w.conditions.addStatus(a, Status.Invisible, secs * 1000L)
    w.monsters.filter(m => m.target.contains(a.id) && !m.defn.seesInvisible).foreach(_.target = None)
    a match
      case q: Player => w.out.notice(q, s"隐身 $secs 秒（打怪或被打会现身）", Tone.System)
      case _         => ()

  object Invisible extends SkillHandler:
    override val castFx         = fx(1520)
    override val keepsInvisible = true
    def cast(c: SpellCtx)(using Rng): Effect =
      import c.*
      run(charm.map { a =>
        consume(a)
        makeInvisible(w, p, SpellRules.invisibleSecs(d, lv, sc))
      })

  /** 集体隐身术：中心周围 1 格还没隐身的自己人（MagMakeGroupTransparent）。 */
  object GroupInvisible extends SkillHandler:
    def cast(c: SpellCtx)(using Rng): Effect =
      import c.*
      run(charm.map { a =>
        consume(a)
        val secs   = SpellRules.invisibleSecs(d, lv, sc)
        val center = friendCenter
        friendsAround(center, SpellRules.GroupRadius).filterNot(_.statuses.has(StatusKind.Invisible)).foreach(makeInvisible(w, _, secs))
        charmFly(center, 1540, 10, 60)
      })

  /**
   * 气功波（#1766，照 GxxM2 服务端 SKILL_48 → MagPushArround）：和抗拒火环同一个推法（不推同级，boQigongPushSameLevel 默认关），不耗护身符。
   * 起手特效照 GxxM2 客户端 EffectBase Effect 36 = magic2 190（素材里有 6 帧）。
   */
  object EnergyWave extends SkillHandler:
    override val castFx = Some(CastFx("magic2", 190, 6, 60))
    def cast(c: SpellCtx)(using Rng): Effect =
      Wizard.pushAround(c)
      Effect.Cast

  /**
   * 无极真气（#1766，照 GxxM2 服务端 SKILL_50 → AbilityUp(…, 2)）：只给自己加道术上限，不耗护身符；
   * 加多少、多久见 SpellRules.ultEnhancerAmount / ultEnhancerMs，冷却在技能表的间隔。
   * 起手特效 Effect 35 = magic2 160，15 帧（GxxM2 Actor.pas 35 号 m_nSpellFrame 15）。
   */
  object UltEnhancer extends SkillHandler:
    override val castFx = Some(CastFx("magic2", 160, 15, 60))
    def cast(c: SpellCtx)(using Rng): Effect =
      c.w.conditions.ultEnhance(c.p, c.lv)
      Effect.Cast

  /**
   * 噬血术（#1766，照 GxxM2 服务端 MagAbsorbBlood）：用 1 张护身符打一个目标，bloodBiteDelayMs 后打中（魔法，判魔法躲避、扣魔防）；
   * 打掉了血就在 bloodBiteHealMs 时给自己回 实际打掉的血 × bloodBiteHealPct%，一下回上。按实际打掉的（扣魔防、乘伤害系数表之后，
   * 魔法盾之前）算，不按原版的扣魔防前威力：伤害系数（PK 减半等）自然带上，全被防住的不回（用户 12-14 #1968 定）。
   * 特效照 GxxM2 客户端：起手 magic2 1040（Effect 48），打中目标 1060 起 20 帧 × 50 毫秒（画在目标当时所在的格子上、不跟人，#1775），自己身上吸血光 1090 起 10 帧（RM_10205）。
   */
  object BloodBite extends SkillHandler:
    override val castFx = Some(CastFx("magic2", 1040, 7, 60))
    def cast(c: SpellCtx)(using Rng): Effect =
      import c.*
      run(enemy.flatMap { t =>
        charm.map { a =>
          consume(a)
          val power = SpellRules.bloodBiteDamage(d, lv, sc, luck)
          val hitMs = SpellRules.BloodBiteDelayMs
          w.afterOn(t, hitMs) { t =>
            sound(t.cell, SpellPhase.Burst)
            c.fx("magic2", 1060, 20, 50, Anchor.OnCell(t.cell))
            strikeMagic(t, power) match
              case StrikeResult.Wounded(dmg) =>
                w.afterOn(p, math.max(0, SpellRules.BloodBiteSuckMs - hitMs))(p => c.fx("magic2", 1090, 10, 50, Anchor.OnActor(p.id)))
                w.afterOn(p, math.max(0, SpellRules.BloodBiteHealMs - hitMs))(w.vitals.heal(_, SpellRules.bloodBiteHeal(dmg)): Unit)
              case StrikeResult.Ignored | StrikeResult.Dodged | StrikeResult.Blocked => ()
          }
        }
      })

  /** 心灵启示：看穿目标的血量（ShowHp）；20 帧、帧时减半（HumActor.pas）。 */
  object ShowHp extends SkillHandler:
    override val castFx = Some(CastFx("magic", 3960, 20, 30))
    def cast(c: SpellCtx)(using Rng): Effect =
      import c.*
      target.filter(a => !a.isInstanceOf[Npc]) match
        case None => Effect.Fail("需要选中一个目标")
        case Some(a) =>
          run(inReach(a.cell).map { _ =>
            c.fx("magic", 3990, 10, 80, Anchor.OnActor(a.id))
            val name = displayName(a)
            if SpellRules.showHpWorks(lv) then
              val secs = SpellRules.showHpSecs(d, lv, sc)
              w.out.notice(p, s"$name 血量 ${a.hp}/${a.maxHp}（看穿 $secs 秒）", Tone.System)
            else w.out.notice(p, "心灵启示失败", Tone.System)
          })
