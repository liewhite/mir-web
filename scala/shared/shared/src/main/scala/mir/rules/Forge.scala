package mir.rules

import mir.core.{ItemName, ItemUid}
import mir.data.{ItemDef, ItemEffects, ItemKind, MerchantDef, MerchantService}
import mir.model.{EquipSlot, ItemBonus, ItemInstance}
import mir.tuning.{EconomyParams as K, ForgeGoldTable, ForgeTable, Percent, Tuning, UpgradeStat}

/**
 * 铁匠强化武器（#1661，用户 12-04 16:04 定，取代 #1286 的武器店升级武器：不要黑铁、失败不碎；20:37 定只强化武器、任意属性）。
 * - 强化手上拿着的武器（用户 12-04 20:44 定，不用另选），选一项属性（极品那 11 项，不限职业）。
 * - 铁匠自动拿走包裹里这项最高的 forgeJewelCount 件首饰（项链、手镯、戒指，这项为 0 的不拿）和金币，成败都收。
 * - 「高出几点」n = 这件装备这项已有的附加（爆出的极品 + 以前强化来的）。成功这项附加 +1（名字里的「极品+N」随之变），失败装备不变。
 * - 成功率（用户 12-04 20:59 定门槛制，数逐点写在 forge.tsv，不按公式推）：查这项「升到第 n+1 点」那一行，首饰点数（收走的首饰这项合计）
 *   不到门槛不能强化，到门槛是门槛成功率，到满额点数及以上是满额成功率，中间线性；没写那一行 = 到头了。金币逐点写在 forge-gold.tsv。
 *   倒退（用户 12-04 21:19 定）：同一行的倒退率同样按点数算，倒退这项 -1，其余不进不退。
 *   按整数算（万分之），客户端和服务端同一套、不会差一点。
 * 确认框给玩家看的就是 Quote；服务端执行时重算，和玩家确认的不一样（包裹变了、换了表）就拒绝。
 */
object Forge:
  private def econ  = Tuning.current.economy
  private def table = Tuning.current(ForgeTable)

  /**
   * 会强化的 NPC：沙巴克铁匠，和各城收购种类全在 economy.tsv 的 forgeShopModes 里的商店（铁匠铺、武器店；#1286 用户 11-25 定全图铁匠都能，
   * #1582 从代码搬进表）；杂货店、仓库不算。
   */
  def offeredBy(m: MerchantDef): Boolean = m.service match
    case MerchantService.WeaponUpgrade => true
    case MerchantService.Shop          => m.itemModes.nonEmpty && m.itemModes.forall(econ(K.forgeShopModes).contains)
    case MerchantService.Storage | MerchantService.Trial | MerchantService.Manor | MerchantService.Guild | MerchantService.Hire | MerchantService.Bounty | MerchantService.Poker | MerchantService.Exchange | MerchantService.Barber => false

  private def slotsOf(d: ItemDef): List[EquipSlot] = d.kind match
    case ItemKind.Equip(s, _) => s
    case _                    => Nil

  /** 能当首饰收走的（部位在 forgeJewelSlots 里） */
  def isJewel(d: ItemDef): Boolean = slotsOf(d).exists(econ(K.forgeJewelSlots).contains)

  /** 一件物品这项的点数（首饰比高低用）：下限-上限的取上限，含极品；负的（攻速减速）算 0 */
  def statOf(e: ItemEffects, s: UpgradeStat): Int = math.max(0, s match
    case UpgradeStat.Ac          => e.ac.hi
    case UpgradeStat.Mac         => e.mac.hi
    case UpgradeStat.Dc          => e.dc.hi
    case UpgradeStat.Mc          => e.mc.hi
    case UpgradeStat.Sc          => e.sc.hi
    case UpgradeStat.Hit         => e.hit
    case UpgradeStat.Agility     => e.agility
    case UpgradeStat.Speed       => e.attackSpeed
    case UpgradeStat.Luck        => e.luck
    case UpgradeStat.MagicAvoid  => e.magicAvoid
    case UpgradeStat.PoisonAvoid => e.poisonAvoid
  )

  /** 高出几点：这件装备这项已有的附加（负的算 0） */
  def over(it: ItemInstance, s: UpgradeStat): Int = math.max(0, it.bonus.fold(0)(RandomUpgrade.valueOf(_, s)))

  /** 收走的一件首饰和它这项的点数 */
  final case class Jewel(item: ItemInstance, points: Int)

  /**
   * 一次强化的报价（用户 12-04 20:59 定门槛制）：level 是这次升到第几点（已有附加 + 1）；step 是 forge.tsv 那一行（None = 到头了）；
   * chance 是成功率、back 是倒退率（万分之，首饰不到门槛为 0；这项没有附加可退时倒退为 0）；gold 取 forge-gold.tsv。
   */
  final case class Quote(stat: UpgradeStat, over: Int, jewels: Vector[Jewel], gold: Int, step: Option[mir.tuning.ForgeStep], chance: Int, back: Int):
    def level: Int          = over + 1
    def jewelPoints: Int    = jewels.map(_.points).sum
    def uids: Set[ItemUid]  = jewels.map(_.item.uid).toSet

  /** 包裹里这项最高的几件首饰（不含要强化的那件；这项为 0 的不拿；一样高按包裹里的先后） */
  def jewels(target: ItemUid, s: UpgradeStat, bag: Iterable[ItemInstance], item: ItemName => Option[ItemDef]): Vector[Jewel] =
    bag.toVector
      .filter(_.uid != target)
      .flatMap(it => item(it.name).filter(isJewel).map(d => Jewel(it, statOf(ItemEffects.of(d, it), s))))
      .filter(_.points > 0)
      .sortBy(-_.points)
      .take(econ(K.forgeJewelCount))

  /** 每个百分点是几个万分之 */
  private def perPct: Int = Percent.Basis / Percent.Whole

  /** 首饰点数对应的成功率：不到门槛 0，门槛到满额之间按点数线性（向下取整），满额及以上取满额成功率 */
  def chanceAt(step: mir.tuning.ForgeStep, points: Int): Int = along(step, points, step.minChance, step.fullChance)

  /** 首饰点数对应的倒退率（同样按点数线性） */
  def backAt(step: mir.tuning.ForgeStep, points: Int): Int = along(step, points, step.minBack, step.fullBack)

  private def along(step: mir.tuning.ForgeStep, points: Int, atMin: Int, atFull: Int): Int =
    if points < step.minPoints then 0
    else if points >= step.fullPoints then atFull
    else atMin + (atFull - atMin) * (points - step.minPoints) / (step.fullPoints - step.minPoints)

  def quote(target: ItemInstance, s: UpgradeStat, bag: Iterable[ItemInstance], item: ItemName => Option[ItemDef]): Quote =
    val n    = over(target, s)
    val js   = jewels(target.uid, s, bag, item)
    val step = table.step(s, n + 1)
    val gold = Tuning.current(ForgeGoldTable).gold.lift(n).getOrElse(0)
    val pts  = js.map(_.points).sum
    Quote(s, n, js, gold, step, step.fold(0)(chanceAt(_, pts)), if n > 0 then step.fold(0)(backAt(_, pts)) else 0)

  /** 手上没拿武器时的提示 */
  val NoWeapon = "手上没有武器：要强化哪把就先拿在手上"

  /** 不能强化的原因（客户端确认前和服务端执行时同一套） */
  def refusal(q: Quote, gold: Long): Option[String] = q.step match
    case None => Some(s"${q.stat.label}最多强化到 +${table.maxLevel(q.stat)}，这把已经 +${q.over}")
    case Some(st) if q.jewelPoints < st.minPoints =>
      Some(s"首饰${q.stat.label}合计 ${q.jewelPoints} 点，升到 +${q.level} 至少要 ${st.minPoints} 点（铁匠收包裹里这项最高的 ${econ(K.forgeJewelCount)} 件项链、手镯、戒指）")
    case Some(_) if q.chance <= 0 => Some(s"这一点的成功率是 0，强化不了")
    case Some(_) if gold < q.gold => Some(s"金币不够，强化一次要 ${q.gold} 金币")
    case Some(_)                  => None

  /** 一次强化的结果 */
  enum Outcome:
    /** 成功：这项 +1 */
    case Up(item: ItemInstance)
    /** 倒退：这项 -1（用户 12-04 21:19 定） */
    case Down(item: ItemInstance)
    /** 不进不退 */
    case Same

  /** 掷一次：先看成功（chance），再看倒退（back），其余不进不退 */
  def attempt(target: ItemInstance, q: Quote)(using rng: Rng): Outcome =
    def moved(by: Int) =
      val b = RandomUpgrade.add(target.bonus.getOrElse(ItemBonus.none), q.stat, by)
      target.copy(bonus = Option.unless(b.isEmpty)(b))
    val r = rng.random(Percent.Basis)
    if r < q.chance then Outcome.Up(moved(1))
    else if r < q.chance + q.back then Outcome.Down(moved(-1))
    else Outcome.Same

  /** 万分之给人看：「17.28%」「80%」 */
  def shownPct(basis: Int): String =
    val whole = basis / perPct
    val frac  = basis % perPct
    if frac == 0 then s"$whole%" else s"$whole.${f"$frac%02d".stripSuffix("0")}%"
