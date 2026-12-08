package mir.rules

import mir.tuning.{Percent, Tuning}
import mir.tuning.SkillParams as K
import mir.model.Skill
import mir.core.Dir

/**
 * 战士剑术（和道士精神力战法）的数值：出处 ref/Mir176 PlayObject.Attack.cs、PlayObject.RecalcHitSpeed。
 * 技能等级 level 为 0–3；世界结算和技能说明都从这里取（#1165）。数在技能参数表 skills.tsv（#1574，原版值和出处写在表的备注列），每次现查。
 */
object SwordRules:
  private def round(x: Double): Int = math.floor(x + 0.5).toInt
  private def k = Tuning.current.skills

  /** 基本剑术：准确 +等级×3。 */
  def oneSwordHit(level: Int): Int = round(k(K.oneSwordHitPerLevel).toDouble * level)

  /** 精神力战法：准确 +等级×8/3（四舍五入）。 */
  def spiritSwordHit(level: Int): Int = round(k(K.spiritSwordHitNum).toDouble / k(K.spiritSwordHitDen) * level)

  /** 攻杀剑术：准确 +等级。 */
  def powerHitHit(level: Int): Int = level

  /** 攻杀剑术：拿着武器每砍 (7 - 等级) 刀，其中随机一刀是攻杀。 */
  def powerHitEvery(level: Int): Int = k(K.powerHitEveryBase) - level

  /** 攻杀那一刀的威力：+ (5 + 等级)（HitPlus）。 */
  def powerHitPower(power: Int, level: Int): Int = power + k(K.powerHitBonus) + level

  /** 刺杀隔一格那下的威力 = 这一刀 ÷(最高等级+偏移)×(等级+偏移)：偏移 2 时 0 级 40%、3 级 100%（PlayObject.Attack.cs:150，最高等级即原版 TrainLv）。 */
  def longPower(power: Int, level: Int): Int =
    val off = k(K.longHitLevelOffset)
    round(power / (Skill.MaxLevel + off.toDouble) * (level + off))

  /** 半月弯刀打哪几个方向、按什么先后结算：从正前方顺时针转几个方向（skills.tsv 的 wideHitTurns，#1582） */
  def WideHitTurns: Vector[Int] = k(K.wideHitTurns)

  /** 朝 facing 砍一刀半月时旁边砍到的方向（不含正前方），按结算先后 */
  def wideFlanks(facing: Dir): Vector[Dir] = WideHitTurns.map(facing.turn)

  /** 朝 facing 砍一刀半月能打到的全部方向（正前方 + wideFlanks）：「该不该出半月」数这些格子（#1586） */
  def wideReach(facing: Dir): Vector[Dir] = (facing +: wideFlanks(facing)).distinct

  /** 半月弯刀每刀耗的魔法。 */
  def WideHitMp: Int = k(K.wideHitMp)

  /** 智能半月（#1273）：身边至少几只怪才自动出半月。 */
  def SmartWideHitMin: Int = k(K.smartWideHitMin)

  /** 半月弯刀：身边另外 7 格每格的威力 = 这一刀威力 ×(等级+1)/4 + 1。 */
  def widePower(power: Int, level: Int): Int = round(power * wideShare(level)) + 1

  /** 半月弯刀旁边那几下占这一刀威力的比例：(等级+1)/(最高等级+1)，0~3 级 25%/50%/75%/100%。 */
  def wideShare(level: Int): Double = (level + 1) / (Skill.MaxLevel + 1).toDouble

  /** 烈火剑法那一刀的威力：多加 (40 + 等级×40)%（HitDouble 的 ×(1 + (4 + 等级×4)/10)）。 */
  def firePower(power: Int, level: Int): Int = power + round(power / Percent.Whole.toDouble * (k(K.fireBasePct) + level * k(K.firePerLevelPct)))

  /** 烈火剑法放完后多久才能再蓄力（毫秒）。 */
  def FireCooldownMs: Int = k(K.fireCooldownMs)

  // ---------------- 逐日剑法（#1764，照 GxxM2 服务端 SkillSWordAttack 与官服资料，数在 skills.tsv sunSword*） ----------------

  /** 逐日剑法朝面向打一条直线，最远到第几格 */
  def SunReach: Int = k(K.sunSwordReach)

  /** 逐日剑法放完（蓄力那一刻起）多久才能再蓄（毫秒） */
  def SunCooldownMs: Int = k(K.sunSwordCooldownMs)

  /**
   * 逐日剑法打到第 n 格（1 = 贴身）那下的威力：第一格 = 这一刀 × (1 + (40 + 等级×40)%)（和烈火同一个式子），
   * 往后每远一格少第一格的 1/sunSwordFalloffDiv，不小于 0。
   */
  def sunPower(power: Int, level: Int, n: Int): Int =
    val first = power + round(power / Percent.Whole.toDouble * (k(K.sunSwordBasePct) + level * k(K.sunSwordPerLevelPct)))
    math.max(0, round(first * (1 - (n - 1) / k(K.sunSwordFalloffDiv).toDouble)))
