package mir.world.skills

import mir.protocol.{Anchor, SwordArt, Tone}
import mir.rules.{Rng, SpellRules}
import mir.world.*

/** 战士技能里要「放」的：剑术开关、烈火和逐日蓄力、野蛮冲撞、狮子吼（攻杀、刺杀、半月、烈火、逐日的出刀效果在 Combat.attack）。 */
object Warrior:
  /** 刺杀剑术：被动，默认开着，放一下是开关。 */
  object LongHit extends SkillHandler:
    def cast(c: SpellCtx)(using Rng): Effect =
      Combat.setSword(c.w, c.p, SwordArt.LongHit, !c.p.longHitOn)
      Effect.Instant

  /** 半月弯刀：开关。 */
  object WideHit extends SkillHandler:
    def cast(c: SpellCtx)(using Rng): Effect =
      Combat.setSword(c.w, c.p, SwordArt.WideHit, !c.p.wideHitOn)
      Effect.Instant

  /** 烈火剑法：蓄力，下一刀生效（不进施法动作）。 */
  object FireSword extends SkillHandler:
    def cast(c: SpellCtx)(using Rng): Effect =
      import c.*
      if p.fireReady then Effect.Fail("烈火已经准备好了")
      else
        p.fireReady = true
        w.out.sound(p.cell, Sounds.fireHitReady)
        w.out.notice(p, "烈火剑法准备好了", Tone.System)
        Effect.Instant

  /**
   * 逐日剑法（#1764）：蓄力，下一刀朝面向打一条直线（不进施法动作，出招在 Combat.attack）。
   * 和烈火一样蓄好了一直留着，冷却从蓄力那一刻算（skills.tsv sunSwordCooldownMs）。
   */
  object SunSword extends SkillHandler:
    def cast(c: SpellCtx)(using Rng): Effect =
      import c.*
      if p.sunReady then Effect.Fail("逐日剑法已经准备好了")
      else
        p.sunReady = true
        // 提示照 GxxM2 sZhuRiJianSummoned
        w.out.notice(p, "逐日剑气凝聚成功", Tone.System)
        Effect.Instant

  /**
   * 狮子吼（#1764，照 GxxM2 服务端 MagGroupMb）：吓住（麻痹）自己周围方框内等级不比自己高的敌人一阵，挨一下打就醒。
   * 范围、时长按技能等级查 skills.tsv（lionRoar*）；吓不吓别的玩家、宝宝看开关，玩家照 PK 规则（enemiesAround 只取打得到的）。
   * 毒物躲避、怪物表「免疫 麻痹」的照常躲开（Conditions.paralyze）。周围有怪才涨熟练度（原版范围内有怪就算练到）。
   */
  object LionRoar extends SkillHandler:
    def cast(c: SpellCtx)(using Rng): Effect =
      import c.*
      val ms     = SpellRules.lionRoarMs(lv)
      val around = enemiesAround(p.cell, SpellRules.lionRoarRadius(lv)).filter(a => a.id != p.id && roarable(w, a))
      around.filter(a => SpellRules.lionRoarCows(p.level, levelOf(a))).foreach { a =>
        if w.conditions.scare(a, ms, p) then
          a match
            case q: Player => w.out.notice(q, s"你被 ${p.charName} 的狮子吼震住了（${ms / 1000} 秒，挨打就醒）", Tone.Bad)
            case _         => ()
      }
      fx("magic2", 710, 20, 80, Anchor.OnActor(p.id))
      if around.exists(_.isInstanceOf[Monster]) then Effect.Cast else Effect.Spent

    /**
     * 吓不吓得住（用户 12-08 #1775 定）：只看人机档表「推不动」列（现在只有卧龙那 5 档；判断同 Shove，Bots.unpushable）的人机吓不住；
     * 有主人的人机（雇佣兵）按宝宝算、看宝宝开关；其余玩家看玩家开关。
     */
    private def roarable(w: World, a: Actor): Boolean = a match
      case b: Bot if w.bots.unpushable(b)                => false
      case p: Player if p.master.isDefined               => SpellRules.LionRoarPets
      case _: Player                                     => SpellRules.LionRoarPlayers
      case m: Monster if m.master.isDefined              => SpellRules.LionRoarPets
      case _                                             => true

  /** 野蛮冲撞：朝目标（没有就朝面向）冲。 */
  object Rush extends SkillHandler:
    def cast(c: SpellCtx)(using Rng): Effect = Effect.Acted(trained = mir.world.Rush(c.w, c.p, c.aimDir, c.lv).succeeded)
