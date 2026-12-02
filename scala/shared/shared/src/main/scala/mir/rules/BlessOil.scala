package mir.rules

import mir.data.ItemDef
import mir.model.{ItemBonus, ItemInstance}

/**
 * 祝福油（#1320）：给手上拿着的武器加幸运，用一瓶消耗一瓶；手上没武器用不了、不消耗。
 * 照原版 ObjPlay.pas TPlayObject.WeaptonMakeLuck 和 ObjBase.pas MakeWeaponUnlock，概率本服放宽过（数值和谁哪天定的在数值表：
 * 每个幸运点加 1 点的机会在 bless-oil.tsv，反被诅咒的机会是 economy.tsv 的 blessCurseOdds）：
 * - 先有 1/curseOdds 机会武器被诅咒：武器上有祝福来的幸运就减 1，否则诅咒 +1（诅咒最多 MaxCurse 点，原版）。
 * - 没被诅咒时：武器有诅咒就先去掉 1 点（必成，原版）；没有诅咒就往上加 1 点幸运，机会查 bless-oil.tsv 现在几点那一行（odds），
 *   表里标了乘武器档的再乘 max(1, k)；表的最后一行加到的那一级就是上限（maxLuck）。
 *   k = 武器物品表攻击上限减下限 ÷ 5（economy.tsv 的 blessStepWidth，向下取整）：攻击区间越宽的好武器越难加。
 * - 这里的幸运、诅咒只算祝福油加上去的部分（ItemBonus.Weapon.luck/curse），物品表自带的幸运另算、不占上限（原版同）。
 * - 原版杀人扣幸运、武器 1/5 机会被诅咒不做（用户 11-26 #1320 定暂时不做）。
 */
object BlessOil:
  private def table = mir.tuning.Tuning.current.blessOil
  /** 每次用油先有 1/curseOdds 机会武器被诅咒（表 economy.tsv） */
  def curseOdds: Int = mir.tuning.Tuning.current.economy(mir.tuning.EconomyParams.blessCurseOdds)
  /** 祝福幸运上限（表 bless-oil.tsv 的行数） */
  def maxLuck: Int = table.maxLuck
  private def econ = mir.tuning.Tuning.current.economy
  /** 诅咒上限（原版 10；表 economy.tsv 的 blessMaxCurse） */
  def MaxCurse: Int = econ(mir.tuning.EconomyParams.blessMaxCurse)

  /** outOf 次里中 hits 次 */
  final case class Chance(hits: Int, outOf: Int):
    /** 平均几次中 1 次 */
    def oneIn: Double = outOf.toDouble / hits
    def roll(using rng: Rng): Boolean = rng.random(outOf) < hits

  enum Outcome:
    /** 武器被诅咒了（祝福幸运 −1 或诅咒 +1；诅咒已满时武器不变） */
    case Cursed(weapon: ItemInstance)
    /** 加上了 1 点幸运，或去掉了 1 点诅咒 */
    case Blessed(weapon: ItemInstance)
    /** 这次没加上 */
    case NoEffect

  /** 算武器档 k 时攻击上下限之差除以几（原版 5；表 economy.tsv 的 blessStepWidth） */
  def stepWidth: Int = econ(mir.tuning.EconomyParams.blessStepWidth)

  /** k：武器物品表攻击上限减下限 ÷ stepWidth */
  def steps(d: ItemDef): Int = math.abs(d.dc.hi - d.dc.lo) / stepWidth

  /** 祝福幸运从 luck 加到 luck + 1 的机会（表 bless-oil.tsv）；已到上限为 None。 */
  def odds(luck: Int, k: Int): Option[Chance] =
    table(luck).map { step =>
      val (hits, outOf) = step.chance(k)
      Chance(hits, outOf)
    }

  /** 武器上祝福来的幸运、诅咒 */
  def blessing(weapon: ItemInstance): ItemBonus.Weapon = weapon.bonus match
    case Some(b: ItemBonus.Weapon) => b
    case _                         => ItemBonus.Weapon()

  /**
   * 超级祝福油（#1515，用户 12-01 定）：每瓶必加 1 点、不会被诅咒，上限同祝福油（maxLuck）。
   * 武器有诅咒时先去掉 1 点诅咒（和祝福油一样，幸运减诅咒同样 +1）；已到上限为 None（用不了、不消耗）。
   */
  def surely(weapon: ItemInstance): Option[ItemInstance] =
    val b = blessing(weapon)
    def put(nb: ItemBonus.Weapon): ItemInstance = weapon.copy(bonus = Option.when(nb != ItemBonus.Weapon())(nb))
    if b.curse > 0 then Some(put(b.copy(curse = b.curse - 1)))
    else Option.when(b.luck < maxLuck)(put(b.copy(luck = b.luck + 1)))

  /** 对手上的武器 weapon（物品表定义 d）用一瓶祝福油。 */
  def apply(weapon: ItemInstance, d: ItemDef)(using rng: Rng): Outcome =
    val b = blessing(weapon)
    def put(nb: ItemBonus.Weapon): ItemInstance = weapon.copy(bonus = Option.when(nb != ItemBonus.Weapon())(nb))
    if rng.random(curseOdds) == 0 then
      if b.luck > 0 then Outcome.Cursed(put(b.copy(luck = b.luck - 1)))
      else Outcome.Cursed(put(b.copy(curse = math.min(MaxCurse, b.curse + 1))))
    else if b.curse > 0 then Outcome.Blessed(put(b.copy(curse = b.curse - 1)))
    else
      odds(b.luck, steps(d)).filter(_.roll) match
        case Some(_) => Outcome.Blessed(put(b.copy(luck = b.luck + 1)))
        case None    => Outcome.NoEffect
