package mir.rules

import mir.core.ItemName
import mir.data.{ItemDef, ItemKind}

/**
 * 挖矿（#1286，照原版 ObjPlay.pas TPlayObject.PileStones / MakeMine、Event.pas TStoneMineEvent，参数是 M2Share.pas 的默认配置）：
 * 带 MINE 标记的地图（1.76 数据里只有比奇的「废矿入口」）上，拿着鹤嘴锄朝挡路的格子（矿壁）攻击就是挖。
 * - 每个矿壁格有一条矿脉，第一次挖时定下还剩几下能挖（Random(VeinMax)），每挖一下少一下；
 *   挖空了，离上次补满过了 RefillMs 再挖就补成这一格固定的补充量（Random(RefillMax)，这一下不出东西）。
 * - 有剩的时候每挖一下：1/chipOdds 敲下碎石（武器磨 Random(15)+5 点持久），敲下就出一块矿石。
 * 本服加快：原版敲下 1/4、敲下时再 1/12 出矿（每下 1/48），这里每下 1/chipOdds 出矿（表 rates.tsv 的 mineOdds，谁哪天定的写在表里）；
 *   出哪种矿、纯度、矿脉仍照原版。
 * 本服改（用户 12-02 定，#1559「挖矿只留黑铁，其他自动变现成金币」）：只有黑铁矿石进包裹（包裹满了不出）；
 *   铜/铁/银/金矿不进包裹，当场按商店收购价（Pricing.sell，表价一半，不看纯度）换成金币，包裹满了照样换。哪种矿怎么处理看 Ore.haul。
 */
object Mining:
  private def econ = mir.tuning.Tuning.current.economy
  import mir.tuning.EconomyParams as K

  /** 鹤嘴锄：武器外观 Shape 19 */
  val PickaxeShape = 19
  /** 矿脉、补充、磨损、出哪种矿、纯度的数在经济表 economy.tsv 的 mine*（#1576），每次现查 */
  def VeinMax: Int   = econ(K.mineVeinMax)
  def RefillMax: Int = econ(K.mineRefillMax)
  def RefillMs: Long = econ(K.mineRefillMs)
  /** 有矿的矿壁每挖一下 1/chipOdds 的机会出一块矿石（表 rates.tsv） */
  def chipOdds: Int = mir.tuning.Tuning.current.rates.mineOdds

  def isPickaxe(d: ItemDef): Boolean = ItemKind.slots(d.kind).contains(mir.model.EquipSlot.Weapon) && d.shape == PickaxeShape

  /** 敲下碎石时武器磨多少（原始持久单位，1000 = 显示的 1 点） */
  def wear()(using rng: Rng): Int = rng.random(econ(K.mineWearRoll)) + econ(K.mineWearBase)

  /** 挖到的矿石怎么处理（#1559）：Keep 进包裹；Cash 不进包裹，当场按商店收购价换成金币 */
  enum Haul:
    case Keep, Cash

  /**
   * 几种矿石（数据表里的名字）和 MakeMine 里 Random(mineOreRoll) 落在哪段出哪种（band：economy.tsv 里这种矿的段起、段止两个键）：
   * 不在任何段里的出铜矿（band 为 None）；haul 见 Haul（用户 12-02 定只留黑铁，#1559）
   */
  enum Ore(val item: ItemName, band: Option[(K.Key[Int], K.Key[Int])], val haul: Haul):
    case Gold      extends Ore(ItemName("金矿"), Some((K.mineGoldFrom, K.mineGoldTo)), Haul.Cash)
    case Silver    extends Ore(ItemName("银矿"), Some((K.mineSilverFrom, K.mineSilverTo)), Haul.Cash)
    case Iron      extends Ore(ItemName("铁矿"), Some((K.mineIronFrom, K.mineIronTo)), Haul.Cash)
    case BlackIron extends Ore(ItemName("黑铁矿石"), Some((K.mineBlackIronFrom, K.mineBlackIronTo)), Haul.Keep)
    case Copper    extends Ore(ItemName("铜矿"), None, Haul.Cash)

    /** 掷出 n 时是不是这种矿 */
    def covers(n: Int): Boolean = band.exists((from, to) => n >= econ(from) && n <= econ(to))

  /** 进包裹的矿石（界面说明用） */
  def kept: List[Ore] = Ore.values.toList.filter(_.haul == Haul.Keep)

  /** 出哪种矿石 */
  def ore()(using rng: Rng): Ore =
    val n = rng.random(econ(K.mineOreRoll))
    Ore.values.find(_.covers(n)).getOrElse(Ore.Copper)

  /** 矿石的纯度（存在持久里，原始单位；显示 ÷1000）：原版 Random(13000)+3000，1/20 机会再加 Random(10000)（数在 economy.tsv 的 minePurity*）。 */
  def purity()(using rng: Rng): Int =
    val base = rng.random(econ(K.minePurityRoll)) + econ(K.minePurityBase)
    if rng.random(econ(K.minePurityBonusOdds)) == 0 then base + rng.random(econ(K.minePurityBonusRoll)) else base

  /** 显示的纯度（原版 Round(Dura/1000)，银行家舍入） */
  def shownPurity(dura: Int): Int = math.rint(dura / Durability.PerPoint.toDouble).toInt

  /** 一条矿脉：还能挖几下、挖空后补成多少、上次补满的时刻。 */
  final case class Vein(left: Int, refill: Int, refilledAt: Long)

  object Vein:
    def fresh(now: Long)(using rng: Rng): Vein = Vein(rng.random(VeinMax), rng.random(RefillMax), now)

  /** 挖一下的结果 */
  enum Strike:
    /** 没敲下东西 */
    case Nothing
    /** 这处矿脉挖空了（还没到补充的时候） */
    case Exhausted
    /** 敲下碎石，同时出一块矿石（哪种、纯度再由 ore()、purity() 定，怎么处理看 Ore.haul） */
    case Chip

  /** 挖矿脉一下：返回挖过后的矿脉和结果。 */
  def strike(v: Vein, now: Long)(using rng: Rng): (Vein, Strike) =
    if v.left <= 0 then
      if now - v.refilledAt > RefillMs then (v.copy(left = v.refill, refilledAt = now), Strike.Nothing)
      else (v, Strike.Exhausted)
    else
      val dug = v.copy(left = v.left - 1)
      if rng.random(chipOdds) != 0 then (dug, Strike.Nothing)
      else (dug, Strike.Chip)
