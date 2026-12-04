package mir.rules

import mir.core.ItemName
import mir.data.{ItemDef, Span}
import mir.model.{ItemBonus, ItemInstance, Job}
import mir.tuning.{EconomyParams, Tuning, UpgradeDuraTable, UpgradePart, UpgradePointsTable, UpgradeStat, UpgradeStatTable}

import scala.annotation.tailrec

/**
 * 极品（#1191 起；#1656 用户 12-04 定新算法，取代原版 UpgradeRandom* 的逐项掷骰）：怪物爆出的装备
 * 1. 按 upgrade-points.tsv 掷「总点数」（现在合计 20% 出极品，越多越难）；
 * 2. 把点数一点一点分给属性：每次在这件能出、且剩下的点数付得起的属性里按权重挑一个，加 1 点、扣它的价格（upgrade-stats.tsv），
 *    花光或一项都付不起为止（等于「付不起就重摇」，不会卡死）；
 * 3. 持久照旧另掷：1/economy.tsv 的 upgradeMonOdds 机会按 upgrade-dura.tsv 加持久，只加持久不算极品。
 * 能出哪些属性：表里这个部位写了「出」的；攻击、魔法、道术另按装备归哪个职业限定（见 jobStats）。
 * 总点数（points）= 各属性 × 价格的合计，小极品门槛、名字里的「(极品+N)」都用它，存档里不另存，按现在的表现算。
 */
object RandomUpgrade:
  private def econ   = Tuning.current.economy
  private def stats  = Tuning.current(UpgradeStatTable)

  /** 原版 Config.MonRandomAddValue（表 economy.tsv 的 upgradeMonOdds）：#1656 起只管加持久的机会 */
  def MonOdds: Int = econ(EconomyParams.upgradeMonOdds)

  /** 掷总点数（upgrade-points.tsv）：0 = 不是极品 */
  def rollPoints()(using rng: Rng): Int =
    val n = rng.random(UpgradePointsTable.Denominator)
    Tuning.current(UpgradePointsTable).chances.scanLeft(0)(_ + _).drop(1).indexWhere(n < _) + 1

  /** 职业属性：哪个职业的装备出哪一项 */
  private def jobStat(j: Job): UpgradeStat = j match
    case Job.Warrior => UpgradeStat.Dc
    case Job.Wizard  => UpgradeStat.Mc
    case Job.Taoist  => UpgradeStat.Sc

  private val JobStats: Set[UpgradeStat] = Job.values.map(jobStat).toSet

  /**
   * 这件装备能出哪几项职业属性（用户 12-04 定）：归哪个职业（GearTiers.jobOf，同自动捡档位那套）就只出那个职业的；
   * 谁都算的看它本身加什么（凤天魔甲三项都加 → 三项都能出），本身三项都不加的（布衣、幽灵手套）三项都能出。
   */
  private def jobStats(d: ItemDef): Set[UpgradeStat] = GearTiers.jobOf(d) match
    case Some(j) => Set(jobStat(j))
    case None =>
      def adds(s: Span): Boolean = s.lo > 0 || s.hi > 0
      val own = Set(UpgradeStat.Dc -> d.effects.dc, UpgradeStat.Mc -> d.effects.mc, UpgradeStat.Sc -> d.effects.sc).collect { case (s, span) if adds(span) => s }
      if own.isEmpty then JobStats else own

  /** 这件装备能分到哪些属性（表里这个部位写了「出」、权重不为 0，职业属性再按 jobStats 限定），按表的属性顺序 */
  def eligible(d: ItemDef, part: UpgradePart): List[UpgradeStat] =
    val t   = stats
    val job = jobStats(d)
    UpgradeStat.values.toList.filter(s => t(s).parts(part) && t(s).weight > 0 && (!JobStats(s) || job(s)))

  /** 按权重挑一个 */
  private def pick(from: List[UpgradeStat])(using rng: Rng): UpgradeStat =
    val t = stats
    val n = rng.random(from.map(t(_).weight).sum)
    from.zip(from.scanLeft(0)(_ + t(_).weight).drop(1)).find((_, upTo) => n < upTo).fold(from.last)(_._1)

  /** 把 budget 点分给 from 里的属性：每次在付得起的里按权重挑一个，加 1 点、扣价格，花光或都付不起为止 */
  def spread(budget: Int, from: List[UpgradeStat])(using Rng): ItemBonus =
    val t = stats
    @tailrec def go(left: Int, b: ItemBonus): ItemBonus =
      from.filter(t(_).price <= left) match
        case Nil        => b
        case affordable =>
          val s = pick(affordable)
          go(left - t(s).price, add(b, s, 1))
    go(budget, ItemBonus.none)

  /** 某项属性在附加里的值 */
  private def valueOf(b: ItemBonus, s: UpgradeStat): Int = s match
    case UpgradeStat.Ac          => b.ac
    case UpgradeStat.Mac         => b.mac
    case UpgradeStat.Dc          => b.dc
    case UpgradeStat.Mc          => b.mc
    case UpgradeStat.Sc          => b.sc
    case UpgradeStat.Hit         => b.hit
    case UpgradeStat.Agility     => b.agility
    case UpgradeStat.Speed       => b.attackSpeed
    case UpgradeStat.Luck        => b.luck
    case UpgradeStat.MagicAvoid  => b.magicAvoid
    case UpgradeStat.PoisonAvoid => b.poisonAvoid
    case UpgradeStat.Strength    => b.strength

  /** 加到附加上 */
  private def add(b: ItemBonus, s: UpgradeStat, n: Int): ItemBonus = s match
    case UpgradeStat.Ac          => b.copy(ac = b.ac + n)
    case UpgradeStat.Mac         => b.copy(mac = b.mac + n)
    case UpgradeStat.Dc          => b.copy(dc = b.dc + n)
    case UpgradeStat.Mc          => b.copy(mc = b.mc + n)
    case UpgradeStat.Sc          => b.copy(sc = b.sc + n)
    case UpgradeStat.Hit         => b.copy(hit = b.hit + n)
    case UpgradeStat.Agility     => b.copy(agility = b.agility + n)
    case UpgradeStat.Speed       => b.copy(attackSpeed = b.attackSpeed + n)
    case UpgradeStat.Luck        => b.copy(luck = b.luck + n)
    case UpgradeStat.MagicAvoid  => b.copy(magicAvoid = b.magicAvoid + n)
    case UpgradeStat.PoisonAvoid => b.copy(poisonAvoid = b.poisonAvoid + n)
    case UpgradeStat.Strength    => b.copy(strength = b.strength + n)

  /**
   * 极品总点数（#1656）：各属性 × upgrade-stats.tsv 的价格相加（稀有属性 1 点算 2 点）；#1656 前原版掷出的体力/魔法/中毒恢复
   * （新算法不出）1 点算 1 点；诅咒 1 点扣 1 点，原版掷出的攻速减速是负数也扣。小极品门槛和名字里的「(极品+N)」都用它。
   */
  def points(b: ItemBonus): Int =
    val t = stats
    UpgradeStat.values.map(s => valueOf(b, s) * t(s).price).sum + b.hpRegen + b.mpRegen + b.poisonRegen - b.curse

  /** 显示用的名字（#1656，用户 12-04 定）：极品写成「名字(极品+N)」，N 是总点数；合计不到 1 点的（被诅咒的武器）写「名字(极品)」。 */
  def shownName(name: ItemName, bonus: Option[ItemBonus]): String =
    bonus.fold(name.value) { b =>
      val n = points(b)
      if n > 0 then s"${name.value}(极品+$n)" else s"${name.value}(极品)"
    }

  /** 一件物品显示的名字，见 shownName */
  def shownName(it: ItemInstance): String = shownName(it.name, it.bonus)

  /** 这件装备掷一次极品属性（不是能出极品的部位为 None；没掷中也是 None） */
  def rollBonus(d: ItemDef)(using Rng): Option[ItemBonus] =
    UpgradePart.ofMode(d.mode).flatMap { part =>
      val n = rollPoints()
      Option.when(n > 0)(spread(n, eligible(d, part))).filterNot(_.isEmpty)
    }

  /** 掷一次加持久（upgrade-dura.tsv）：先掷档，再掷机会；中了加 (档 + 1) × 每档 点，换成千分之一点 */
  private def rollDura(part: UpgradePart)(using rng: Rng): Int =
    val r    = Tuning.current(UpgradeDuraTable)(part)
    val tier = Iterator.continually(rng.random(r.ran) == 0).take(r.count).takeWhile(identity).size
    if rng.random(r.den) < r.num then (tier + 1) * r.step * Durability.PerPoint else 0

  /** 持久上限封顶（原版 65000 千分之一点；表 economy.tsv 写点数） */
  private def duraCap: Int = econ(EconomyParams.upgradeDuraCapPoints) * Durability.PerPoint

  /** 怪物爆出的一件物品：掷极品属性，另有 1/MonOdds 的机会加持久（MonGen.cs:467）。不是能出极品的部位原样返回。 */
  def monsterDrop(it: ItemInstance, d: ItemDef)(using rng: Rng): ItemInstance =
    UpgradePart.ofMode(d.mode).fold(it) { part =>
      val bonus = rollBonus(d)
      val dura  = if rng.random(MonOdds) == 0 then rollDura(part) else 0
      val cap   = duraCap
      it.copy(
        bonus = bonus,
        duraMax = if dura > 0 then math.min(cap, it.duraMax + dura) else it.duraMax,
        dura = if dura > 0 then math.min(cap, it.dura + dura) else it.dura
      )
    }
