package mir.rules

import mir.data.SkillDef
import mir.model.{Skill, SkillUse}

/** 放技能的代价：耗多少魔法、放完多久才能再放（技能本身是什么见 mir.model.Skill）。 */
object SkillCost:
  /** 魔法耗蓝：spell/4×(等级+1) + defSpell/4×(等级+1)（4 = 技能共几级），取整为 0 时用 spell。 */
  def mana(d: SkillDef, level: Int): Int =
    val levels = (Skill.MaxLevel + 1).toDouble
    val v      = math.floor(d.spell / levels * (level + 1) + d.defSpell / levels * (level + 1) + 0.5).toInt
    if v == 0 then d.spell else v

  /**
   * 放成功后同一个技能多久才能再放（毫秒）；None 不用等。蓄力、动作类按技能查 skills.tsv。
   * 两种都再按攻速缩短 skillCutPct%（Stats.skillCutPct；#1809 改按百分比、战士的蓄力动作类也缩）。
   * 魔法按数据表里的间隔，至少一个基础施法间隔，缩完不低于 spellIntervalMinMs（#1668）；
   * 蓄力、动作类表里写 0 = 没有冷却，其余只按百分比缩、不设下限（#1832：原来套魔法的下限，写 0 会被抬到 600）。
   */
  def cooldownMs(s: Skill, d: SkillDef, skillCutPct: Int): Option[Int] = s.use match
    case SkillUse.Passive | SkillUse.Toggle => None
    case SkillUse.Charge | SkillUse.Act     => ownCooldownMs(s).filter(_ > 0).map(SpellRules.skillCut(_, skillCutPct))
    case SkillUse.Spell                     =>
      Option.when(d.delay > 0)(SpellRules.spellCut(math.max(SpellRules.SpellIntervalMs, d.delay), skillCutPct))

  /** 蓄力、动作类技能各自的冷却（skills.tsv，每次现查）；别的技能没有自己的冷却 */
  private def ownCooldownMs(s: Skill): Option[Int] = s match
    case Skill.FireSword => Some(SwordRules.FireCooldownMs)
    case Skill.SunSword  => Some(SwordRules.SunCooldownMs)
    case Skill.Rush      => Some(SpellRules.RushCooldownMs)
    case _               => None
