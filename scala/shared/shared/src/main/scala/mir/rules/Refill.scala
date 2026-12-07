package mir.rules

import mir.data.DrugRule
import mir.tuning.{CombatParams, SkillParams, Tuning}

/**
 * 待回的血蓝（原版 ObjBase.pas 2335–2391 的回复节拍：m_nIncHealth / m_nIncSpell / m_nIncHealing）。
 *  - 喝普通药把药量加进血池、蓝池（原版 ObjPlay.pas 吃药；那份源码里「池里不到 500 才许加」的写法被注释掉了，即不封顶）；
 *  - 治愈术、群体治疗术把治疗量加进待回治疗量（封顶见 SpellRules.addHealing）。
 * 三样共用一个节拍：池子由空变有时从那一刻起过一拍才回第一下，之后每拍（tickMs，看等级）从血池、蓝池各取 drugPerTick 点、
 * 从待回治疗量取 healingPerTick 点。连喝几瓶只是攒在池里，不会回得更快（用户 12-07 #1728 定照原版，修狂按红药等于一口回满）。
 * 回完一拍血满了就清掉血池和待回治疗量、蓝满了就清掉蓝池（多喝的作废）；死了全清。
 * 原版按「这一拍晚到了多少（最多 200 毫秒）」再把下一拍往后推（dwC）；本服服务端按固定节拍补齐到点的拍，不照抄这个误差。
 * 数：节拍在 skills.tsv 的 healTick*（治愈术和药共用），每拍回多少在 combat.tsv 的 potionPerTick*、skills.tsv 的 healPerTick。
 */
object Refill:
  /** 三个池子：普通药的血、蓝，治愈术的待回治疗量 */
  final case class Pools(hp: Int, mp: Int, healing: Int):
    def isEmpty: Boolean = hp <= 0 && mp <= 0 && healing <= 0

  object Pools:
    val empty: Pools = Pools(0, 0, 0)

  /** 一拍回的血（药 + 治疗）、蓝，以及取走之后剩下的池子 */
  final case class Step(hp: Int, mp: Int, rest: Pools)

  /** 一拍的间隔（毫秒）：healTickBaseMs − min(healTickMaxCutMs, 等级 × healTickPerLevelMs)，原版 600 − min(400, 等级×10)，40 级起 200 毫秒 */
  def tickMs(level: Int): Int =
    val s = Tuning.current.skills
    s(SkillParams.healTickBaseMs) - math.min(s(SkillParams.healTickMaxCutMs), level * s(SkillParams.healTickPerLevelMs))

  /** 节拍从哪一级起不再变快（maxCut ÷ perLevel 向上取整，说明用）；每级不缩短（perLevel 为 0）时为 None */
  def fastestLevel: Option[Int] =
    val s   = Tuning.current.skills
    val per = s(SkillParams.healTickPerLevelMs)
    Option.when(per > 0)(-Math.floorDiv(-s(SkillParams.healTickMaxCutMs), per))

  /** 普通药每拍从血池、蓝池各取几点：等级 ÷ potionPerTickLevelDiv + potionPerTickBase（原版 等级 div 10 + 5） */
  def drugPerTick(level: Int): Int =
    val c = Tuning.current.combat
    level / c(CombatParams.potionPerTickLevelDiv) + c(CombatParams.potionPerTickBase)

  /** 待回治疗量每拍回几点（原版 5） */
  def healingPerTick: Int = Tuning.current.skills(SkillParams.healPerTick)

  /** 到点的一拍：各池取走这一拍的量 */
  def step(p: Pools, level: Int): Step =
    val d    = drugPerTick(level)
    val hp   = math.min(p.hp, d)
    val mp   = math.min(p.mp, d)
    val heal = math.min(p.healing, healingPerTick)
    Step(hp + heal, mp, Pools(p.hp - hp, p.mp - mp, p.healing - heal))

  /** 回完一拍之后：血满了清血池和待回治疗量，蓝满了清蓝池 */
  def settle(p: Pools, hpFull: Boolean, mpFull: Boolean): Pools =
    Pools(if hpFull then 0 else p.hp, if mpFull then 0 else p.mp, if hpFull then 0 else p.healing)

  /** 换到许喝药规矩是 rule 的图：不许喝的那一样药池作废（治疗量不是药，照留） */
  def admitted(p: Pools, rule: DrugRule): Pools =
    Pools(if rule.permits(p.hp, 0) then p.hp else 0, if rule.permits(0, p.mp) then p.mp else 0, p.healing)

  /** 药池快回完了（不到一拍的量）：人机、自动喝药这时才续下一瓶，接得上又不白攒 */
  def runningLow(pool: Int, level: Int): Boolean = pool < drugPerTick(level)
