package mir.rules

import mir.core.{ItemName, MapId}
import mir.data.{ItemDef, Span}
import mir.model.{ItemBonus, ItemInstance, Job}
import mir.tuning.{EconomyParams, SharedGearJobs, Tuning, UpgradeDuraTable, UpgradePart, UpgradePointsTable, UpgradeStat, UpgradeStatTable}

import scala.annotation.tailrec

/**
 * 极品（#1191 起；#1656 用户 12-04 定新算法，取代原版 UpgradeRandom* 的逐项掷骰）：怪物爆出的装备
 * 1. 按 upgrade-points.tsv 掷「总点数」（现在合计 20% 出极品，越多越难）；
 * 2. 把点数一点一点分给属性：每次在这件能出、且剩下的点数付得起的属性里按权重挑一个，加 1 点、扣它的价格（upgrade-stats.tsv），
 *    花光或一项都付不起为止（等于「付不起就重摇」，不会卡死）；
 * 3. 持久照旧另掷：1/economy.tsv 的 upgradeMonOdds 机会按 upgrade-dura.tsv 加持久，只加持久不算极品。
 * 能出哪些属性：表里这个部位写了「出」的；职业属性（表的「职业」列）另按装备归哪个职业限定（见 jobsOf），谁都能穿的先定一个职业（#2218，见 rollJobs）。
 * 总点数（points）= 各属性 × 价格的合计，小极品门槛、名字里的「(极品+N)」都用它，存档里不另存，按现在的表现算。
 */
object RandomUpgrade:
  private def econ   = Tuning.current.economy
  private def stats  = Tuning.current(UpgradeStatTable)

  /** 原版 Config.MonRandomAddValue（表 economy.tsv 的 upgradeMonOdds）：#1656 起只管加持久的机会 */
  def MonOdds: Int = econ(EconomyParams.upgradeMonOdds)

  /** 掷总点数（upgrade-points.tsv）：0 = 不是极品。怪死在场所的图上（at，#2216 烧钱图）用表里那个场所的列，别处用「普通」列 */
  def rollPoints(at: MapId)(using rng: Rng): Int =
    val n = rng.random(UpgradePointsTable.Denominator)
    Tuning.current(UpgradePointsTable).chances(ManorRules.venueOn(at).map(_.name)).scanLeft(0)(_ + _).drop(1).indexWhere(n < _) + 1

  /**
   * 这件装备算哪些职业的（用户 12-04 定）：归哪个职业（GearTiers.jobOf，同自动捡档位那套）就只算那个；
   * 谁都算的看它本身加什么（加攻击算战士、加魔法算法师、加道术算道士，凤天魔甲三项都加 → 三个职业都算），本身三项都不加的（布衣、幽灵手套）三个职业都算。
   * 职业属性（upgrade-stats.tsv「职业」列：攻击、准确归战士，魔法归法师，道术归道士）只出在算那个职业的装备上。
   */
  private def jobsOf(d: ItemDef): Set[Job] = GearTiers.jobOf(d) match
    case Some(j) => Set(j)
    case None =>
      def adds(s: Span): Boolean = s.lo > 0 || s.hi > 0
      val own = Set(Job.Warrior -> d.effects.dc, Job.Wizard -> d.effects.mc, Job.Taoist -> d.effects.sc).collect { case (j, span) if adds(span) => j }
      if own.isEmpty then Job.values.toSet else own

  /**
   * 这次掷极品职业属性按哪些职业出（#2218，用户 12-21 定）：算好几个职业的装备，economy.tsv 的 upgradeSharedGearJobs 是「先定一个」时
   * 先在这几个职业里随便定一个（各占一份），攻击/准确、魔法、道术只出这一个职业的；「混出」时几个职业的都能出（#1656 原做法）。只算一个职业的装备不掷。
   */
  private def rollJobs(d: ItemDef)(using rng: Rng): Set[Job] =
    val jobs = Job.values.toVector.filter(jobsOf(d))
    econ(EconomyParams.upgradeSharedGearJobs) match
      case SharedGearJobs.PickOne if jobs.size > 1 => Set(jobs(rng.random(jobs.size)))
      case _                                       => jobs.toSet

  /**
   * 这件装备这次能分到哪些属性（表里这个部位写了「出」、权重不为 0，职业属性只出在算那个职业的装备上，谁都能穿的先按 rollJobs 定职业），按表的属性顺序。
   * 每掷一件极品调一次（rollJobs 要掷骰）。
   */
  def eligible(d: ItemDef, part: UpgradePart)(using Rng): List[UpgradeStat] =
    val t    = stats
    val jobs = rollJobs(d)
    UpgradeStat.values.toList.filter(s => t(s).parts(part) && t(s).weight > 0 && t(s).job.forall(jobs))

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

  /** 附加里这项的点数（铁匠强化也用，#1661） */
  def valueOf(b: ItemBonus, s: UpgradeStat): Int = s match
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

  /** 附加里这项加 n 点（铁匠强化也用，#1661） */
  def add(b: ItemBonus, s: UpgradeStat, n: Int): ItemBonus = s match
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

  /**
   * 极品总点数（#1656）：各属性 × upgrade-stats.tsv 的价格相加（稀有属性 1 点算 2 点）；#1656 前原版掷出的体力/魔法/中毒恢复
   * （新算法不出）1 点算 1 点；诅咒 1 点扣 1 点，原版掷出的攻速减速是负数也扣；强度（原版掷出的）不算（用户 12-04 定极品里没有强度）。小极品门槛和名字里的「(极品+N)」都用它。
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

  /** 这件装备在 at 这张图上掷一次极品属性（不是能出极品的部位为 None；没掷中也是 None） */
  def rollBonus(d: ItemDef, at: MapId)(using Rng): Option[ItemBonus] =
    UpgradePart.ofMode(d.mode).flatMap { part =>
      val n = rollPoints(at)
      Option.when(n > 0)(spread(n, eligible(d, part))).filterNot(_.isEmpty)
    }

  /** 掷一次加持久（upgrade-dura.tsv）：先掷档，再掷机会；中了加 (档 + 1) × 每档 点，换成千分之一点 */
  private def rollDura(part: UpgradePart)(using rng: Rng): Int =
    val r    = Tuning.current(UpgradeDuraTable)(part)
    val tier = Iterator.continually(rng.random(r.ran) == 0).take(r.count).takeWhile(identity).size
    if rng.random(r.den) < r.num then (tier + 1) * r.step * Durability.PerPoint else 0

  /** 持久上限封顶（原版 65000 千分之一点；表 economy.tsv 写点数） */
  private def duraCap: Int = econ(EconomyParams.upgradeDuraCapPoints) * Durability.PerPoint

  /**
   * 怪物在 at 这张图上爆出的一件物品（人机刷出时身上的每件也照此掷，#1689）：掷极品属性，另有 1/MonOdds 的机会加持久（MonGen.cs:467）。
   * 不是能出极品的部位原样返回。
   */
  def monsterDrop(it: ItemInstance, d: ItemDef, at: MapId)(using rng: Rng): ItemInstance =
    UpgradePart.ofMode(d.mode).fold(it) { part =>
      val bonus = rollBonus(d, at)
      val dura  = if rng.random(MonOdds) == 0 then rollDura(part) else 0
      val cap   = duraCap
      it.copy(
        bonus = bonus,
        duraMax = if dura > 0 then math.min(cap, it.duraMax + dura) else it.duraMax,
        dura = if dura > 0 then math.min(cap, it.dura + dura) else it.dura
      )
    }
