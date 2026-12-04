package mir.data

import mir.model.{ItemBonus, ItemInstance}

/**
 * 一件装备带来的全部加成，一个字段一个真实属性（#1655）。物品表 items.tsv 一列一个属性直接写这些值，
 * 极品附加 ItemBonus 也按同样的属性记，两者相加就是这件东西的实际加成；属性计算和物品说明都从这一处取。
 * （#1655 之前照抄原版 1.76 只有防御/魔防/攻击/魔法/道术五栏，含义随原版类型 StdMode 变，例如项链的魔防栏是敏捷；
 * 那套读法只剩旧存档的极品附加换算用，见 ItemBonus.fromLegacyGear。）
 */
final case class ItemEffects(
    ac: Span = Span.zero,
    mac: Span = Span.zero,
    dc: Span = Span.zero,
    mc: Span = Span.zero,
    sc: Span = Span.zero,
    /** 准确：命中率 */
    hit: Int = 0,
    /** 敏捷：闪避率 */
    agility: Int = 0,
    /** 攻击速度档位：每档攻击间隔缩短 60 毫秒（负数是减速） */
    attackSpeed: Int = 0,
    luck: Int = 0,
    curse: Int = 0,
    /** 魔法躲避 */
    magicAvoid: Int = 0,
    /** 毒物躲避 */
    poisonAvoid: Int = 0,
    /** 体力恢复、魔法恢复、中毒恢复 */
    hpRegen: Int = 0,
    mpRegen: Int = 0,
    poisonRegen: Int = 0
):
  /** 加上极品附加：防御、魔防、攻击、魔法、道术加在上限上（原版 GetUpgradeStdItem），其余直接相加。 */
  def +(b: ItemBonus): ItemEffects =
    def up(s: Span, n: Int) = s.copy(hi = s.hi + n)
    ItemEffects(
      ac = up(ac, b.ac),
      mac = up(mac, b.mac),
      dc = up(dc, b.dc),
      mc = up(mc, b.mc),
      sc = up(sc, b.sc),
      hit = hit + b.hit,
      agility = agility + b.agility,
      attackSpeed = attackSpeed + b.attackSpeed,
      luck = luck + b.luck,
      curse = curse + b.curse,
      magicAvoid = magicAvoid + b.magicAvoid,
      poisonAvoid = poisonAvoid + b.poisonAvoid,
      hpRegen = hpRegen + b.hpRegen,
      mpRegen = mpRegen + b.mpRegen,
      poisonRegen = poisonRegen + b.poisonRegen
    )

  /** 两份加成合起来（每一项相加，防御攻击等上下限各自相加）：人机固有属性几行合成一份用（#1663） */
  def ++(o: ItemEffects): ItemEffects =
    def sum(a: Span, b: Span) = Span(a.lo + b.lo, a.hi + b.hi)
    ItemEffects(
      ac = sum(ac, o.ac), mac = sum(mac, o.mac), dc = sum(dc, o.dc), mc = sum(mc, o.mc), sc = sum(sc, o.sc),
      hit = hit + o.hit, agility = agility + o.agility, attackSpeed = attackSpeed + o.attackSpeed, luck = luck + o.luck,
      curse = curse + o.curse, magicAvoid = magicAvoid + o.magicAvoid, poisonAvoid = poisonAvoid + o.poisonAvoid,
      hpRegen = hpRegen + o.hpRegen, mpRegen = mpRegen + o.mpRegen, poisonRegen = poisonRegen + o.poisonRegen
    )

object ItemEffects:
  val none: ItemEffects = ItemEffects()

  /** 物品表写的加成 */
  def of(d: ItemDef): ItemEffects = d.effects

  /** 带极品附加的一件装备。强度不是属性，见 mir.rules.Durability.weaponWears。 */
  def of(d: ItemDef, bonus: Option[ItemBonus]): ItemEffects = bonus.fold(d.effects)(d.effects + _)

  def of(d: ItemDef, it: ItemInstance): ItemEffects = of(d, it.bonus)
