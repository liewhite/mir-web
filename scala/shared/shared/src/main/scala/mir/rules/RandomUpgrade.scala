package mir.rules

import mir.data.ItemDef
import mir.model.{ItemBonus, ItemInstance}
import mir.tuning.{EconomyParams, Tuning}
import mir.tuning.RandomUpgradeTable.{Item, Part}

/**
 * 极品（#1191）：怪物爆出的装备照原版 1.76 随机加属性，不另加倍率（用户 11-24 定）。
 * 原版 WorldServer.MonGen.cs:467：每件爆物 1/MonOdds 的机会进入随机升级；GameItemSystem.cs RandomUpgradeItem
 * 再按部位逐项掷骰（UpgradeRandomWeapon/Dress/Necklace/…）。每项是「机会中了就加 (档 + 起) ÷ 除数 × 每档」，档数由 tier 掷出：
 * 连续掷 Random(ran)==0 最多 count 次，成功几次就几档，所以越高越难。持久另掷，只加持久不算极品（原版也不计数）。
 * 各部位每项的数在极品表 random-upgrade.tsv，总机会、攻速加减、持久封顶在 economy.tsv（#1576），每次现查；这里只定部位和掷的先后（照原版）。
 */
object RandomUpgrade:
  private def econ = Tuning.current.economy

  /** 原版 Config.MonRandomAddValue（表 economy.tsv 的 upgradeMonOdds） */
  def MonOdds: Int = econ(EconomyParams.upgradeMonOdds)

  /** 原版 GetUpgrade(count, ran)。 */
  private def tier(count: Int, ran: Int)(using rng: Rng): Int =
    Iterator.continually(rng.random(ran) == 0).take(count).takeWhile(identity).size

  /** 掷一项：先掷档，再掷机会；中了加 (档 + 起) ÷ 除数 × 每档（持久的每档是点数，换成千分之一点），没中 0。表里没写的项不掷。 */
  private def roll(part: Part, item: Item)(using rng: Rng): Int =
    Tuning.current.randomUpgrade(part, item).fold(0) { r =>
      val t    = tier(r.count, r.ran)
      val unit = item match
        case Item.Dura => Durability.PerPoint
        case _         => 1
      if rng.random(r.den) < r.num then (t + r.from) / r.div * r.step * unit else 0
    }

  /** 防具类：防御、魔防、攻击、魔法、道术、持久（原版的先后） */
  private def gear(part: Part)(using Rng): (ItemBonus, Int) =
    val ac  = roll(part, Item.Ac)
    val mac = roll(part, Item.Mac)
    val dc  = roll(part, Item.Dc)
    val mc  = roll(part, Item.Mc)
    val sc  = roll(part, Item.Sc)
    (ItemBonus.Gear(ac, mac, dc, mc, sc), roll(part, Item.Dura))

  /**
   * 武器（UpgradeRandomWeapon）。攻速掷中时 1/upgradeSpeedUpOdds 的机会是加速、其余是减速。
   * 原版把攻速存成 Desc[6]（≤10 减速、>10 加速），这里直接存真实值。
   */
  private def weapon()(using rng: Rng): (ItemBonus, Int) =
    val dc    = roll(Part.Weapon, Item.Dc)
    val speed = roll(Part.Weapon, Item.Speed) match
      case 0 => 0
      case n => if rng.random(econ(EconomyParams.upgradeSpeedUpOdds)) != 0 then -n else n
    val mc       = roll(Part.Weapon, Item.Mc)
    val sc       = roll(Part.Weapon, Item.Sc)
    val hit      = roll(Part.Weapon, Item.Hit)
    val dura     = roll(Part.Weapon, Item.Dura)
    val strength = roll(Part.Weapon, Item.Strength)
    (ItemBonus.Weapon(dc, mc, sc, hit, speed, strength), dura)

  /** 原版物品类型（StdMode）→ 部位 */
  private def partOf(d: ItemDef): Option[Part] = d.mode match
    case 5 | 6        => Some(Part.Weapon)
    case 10 | 11      => Some(Part.Dress)
    case 19           => Some(Part.Necklace19)
    case 20 | 21 | 24 => Some(Part.Necklace)
    case 26           => Some(Part.Bracelet)
    case 22           => Some(Part.Ring)
    case 23           => Some(Part.Ring23)
    case 15           => Some(Part.Helmet)
    case _            => None

  /** 这件物品按部位掷一次随机升级：附加属性（全 0 为 None）和加的持久。不是装备的返回 None。 */
  def roll(d: ItemDef)(using Rng): Option[(Option[ItemBonus], Int)] =
    partOf(d).map { p =>
      val (b, dura) = if p == Part.Weapon then weapon() else gear(p)
      (Option.when(!isEmpty(b))(b), dura)
    }

  private def isEmpty(b: ItemBonus): Boolean = b match
    case w: ItemBonus.Weapon => w == ItemBonus.Weapon()
    case g: ItemBonus.Gear   => g == ItemBonus.Gear()

  /** 持久上限封顶（原版 65000 千分之一点；表 economy.tsv 写点数） */
  private def duraCap: Int = econ(EconomyParams.upgradeDuraCapPoints) * Durability.PerPoint

  /** 怪物爆出的一件物品：1/MonOdds 的机会随机升级（MonGen.cs:467）。 */
  def monsterDrop(it: ItemInstance, d: ItemDef)(using rng: Rng): ItemInstance =
    if rng.random(MonOdds) != 0 then it
    else
      roll(d).fold(it) { (bonus, dura) =>
        val cap = duraCap
        it.copy(
          bonus = bonus,
          duraMax = math.min(cap, it.duraMax + dura),
          dura = math.min(cap, it.dura + dura)
        )
      }
