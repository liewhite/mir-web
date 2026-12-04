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

  /** 掷中的一项加到附加上（#1655 起一项就是一个真实属性；持久另算、不在这里） */
  private def add(b: ItemBonus, item: Item, n: Int): ItemBonus = item match
    case Item.Ac          => b.copy(ac = b.ac + n)
    case Item.Mac         => b.copy(mac = b.mac + n)
    case Item.Dc          => b.copy(dc = b.dc + n)
    case Item.Mc          => b.copy(mc = b.mc + n)
    case Item.Sc          => b.copy(sc = b.sc + n)
    case Item.Hit         => b.copy(hit = b.hit + n)
    case Item.Agility     => b.copy(agility = b.agility + n)
    case Item.Speed       => b.copy(attackSpeed = b.attackSpeed + n)
    case Item.Luck        => b.copy(luck = b.luck + n)
    case Item.MagicAvoid  => b.copy(magicAvoid = b.magicAvoid + n)
    case Item.PoisonAvoid => b.copy(poisonAvoid = b.poisonAvoid + n)
    case Item.HpRegen     => b.copy(hpRegen = b.hpRegen + n)
    case Item.MpRegen     => b.copy(mpRegen = b.mpRegen + n)
    case Item.PoisonRegen => b.copy(poisonRegen = b.poisonRegen + n)
    case Item.Strength    => b.copy(strength = b.strength + n)
    case Item.Dura        => b

  /**
   * 按部位的项逐项掷（先后照原版，见 RandomUpgradeTable.Part.items）：附加属性和加的持久。
   * 武器（UpgradeRandomWeapon）的攻速掷中时 1/upgradeSpeedUpOdds 的机会是加速、其余是减速
   * （原版把攻速存成 Desc[6]（≤10 减速、>10 加速），这里直接存真实值）。
   */
  private def rollPart(part: Part)(using rng: Rng): (ItemBonus, Int) =
    part.items.foldLeft((ItemBonus.none, 0)) { case ((b, dura), item) =>
      val n = roll(part, item)
      item match
        case Item.Dura           => (b, dura + n)
        case Item.Speed if n > 0 => (add(b, item, if rng.random(econ(EconomyParams.upgradeSpeedUpOdds)) != 0 then -n else n), dura)
        case _                   => (add(b, item, n), dura)
    }

  /** 原版物品类型（StdMode）→ 部位（哪些类型算哪个部位写在 RandomUpgradeTable.Part） */
  private def partOf(d: ItemDef): Option[Part] = Part.ofMode(d.mode)

  /** 这件物品按部位掷一次随机升级：附加属性（全 0 为 None）和加的持久。不是装备的返回 None。 */
  def roll(d: ItemDef)(using Rng): Option[(Option[ItemBonus], Int)] =
    partOf(d).map { p =>
      val (b, dura) = rollPart(p)
      (Option.unless(b.isEmpty)(b), dura)
    }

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
