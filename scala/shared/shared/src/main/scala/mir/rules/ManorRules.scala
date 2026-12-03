package mir.rules

import mir.core.{Cell, Gold, ItemName, MapId}
import mir.data.{DrugRule, MapDef}
import mir.model.{DeathDrop, Job}
import mir.tuning.{BotOutfit, BotParams, ManorOutfitTable, ManorParams as K, ManorRank, ManorRankTable, ManorSpot, ManorSpotTable, Tuning}

/**
 * 卧龙山庄（#1570，用户 12-02 定，原版卧龙山庄的简化版：去掉挖尸体收费那部分）的规矩：谁能进、门票、图里许什么。
 * 数都在 manor.tsv（mir.tuning.ManorParams），每次现查，换表即生效。图里的人机在 mir.world.Manor。
 * - 进门：盟重「卧龙笔记」（MerchantService.Manor）交门票（manorFee 金币）、够 manorMinLevel 级，传到 manorEntry；不限时，出来用回城卷。
 *   开关 manorOpen 关着时只放行 manorTesters 里的账号（用户 12-02 23:44：等他自己试过再开）。
 * - 图里：不许随机传送（manorRandomMove）、诱惑来的宝宝不许进（manorTamedPets，寄存在身上）、许喝的药看 manorDrugs（不能喝一次回满的药）。
 */
object ManorRules:
  private def v = Tuning.current(K)

  def map: MapId     = K.mapId(v)
  def entry: Cell    = v(K.entry)
  def fee: Gold      = Gold(v(K.fee).toInt)
  def minLevel: Int  = v(K.minLevel)
  def drugs: DrugRule = v(K.drugs)
  /** 一个人机挨打，身边几格内的人机一起记仇 */
  def helpRange: Int = v(K.helpRange)

  def isManor(m: MapDef): Boolean = m.id == map

  /** 山庄里不许随机传送（随机卷和瞬息移动都算） */
  def randomMoveBarred: Boolean = !v(K.randomMove)
  def barsRandomMove(m: MapDef): Boolean = isManor(m) && randomMoveBarred

  /** 图里不许诱惑来的宝宝 */
  def barsTamed(m: MapDef): Boolean = isManor(m) && !v(K.tamedPets)

  /** 关着时谁能进：账号在放行名单里（不分大小写）。account 为空（本机模式没有账号）按不在名单算。 */
  def admits(account: Option[String]): Boolean =
    v(K.open) || account.exists(a => v(K.testers).exists(_.equalsIgnoreCase(a)))

  /** 进不了的原因（给玩家看）；None 能进 */
  def refusal(account: Option[String], level: Int, gold: Gold): Option[String] =
    if !admits(account) then Some("卧龙山庄还没开放，请稍后再来")
    else if level < minLevel then Some(s"要 $minLevel 级才能进卧龙山庄")
    else if gold.value < fee.value then Some(s"门票要 ${fee.value} 金币，你的金币不够")
    else None

  // ---------------- 图里的人机（manor-ranks.tsv、manor-outfits.tsv、manor-spots.tsv） ----------------

  /** 各站点（manor-spots.tsv） */
  def spots: Vector[ManorSpot] = Tuning.current(ManorSpotTable).rows

  /** 一档（名号）现在的数 */
  def rank(key: String): Option[ManorRank] = Tuning.current(ManorRankTable)(key)

  /** 这一档列不列进 boss 现状和死亡、补齐日志（manor-ranks.tsv「boss报告」，#1620） */
  def watched(key: String): Boolean = rank(key).exists(_.watched)

  /** 一档一组有哪几个职业（manor-outfits.tsv 写了的，战法道排） */
  def jobs(key: String): List[Job] = Tuning.current(ManorOutfitTable).jobs(key)

  /** 一档一职业穿什么 */
  def outfit(key: String, job: Job): Option[BotOutfit] = Tuning.current(ManorOutfitTable)(key, job)

  /** 头顶的名字：一组几个职业的加职业的第一个字（「卧龙长老【道】」，用户 12-02 定），一个人的就是名字 */
  def nameOf(rk: ManorRank, job: Job, groupSize: Int): String =
    if groupSize > 1 then s"${rk.name}【${job.label.take(1)}】" else rk.name

  /** 包裹里带的（manorSupplyStock 个，喝不完）：慢回的红药、蓝药，道士再带护身符和红绿药粉（哪种物品照 bot-tactics.tsv） */
  def supplies(job: Job): List[(ItemName, Int)] =
    val n = v(K.supplyStock)
    def item(k: BotParams.Key[String]) = ItemName(BotTactics.k(k))
    val potions = List(item(BotParams.hpPotion), item(BotParams.mpPotion))
    val charms  = if job == Job.Taoist then List(item(BotParams.talisman), item(BotParams.greyPowder), item(BotParams.yellowPowder)) else Nil
    (potions ++ charms).map(_ -> n)

  /** 死的时候身上每件按这一档的掉率掉（包裹不掉） */
  def deathDrop(rk: ManorRank): DeathDrop = DeathDrop(bagPerTenThousand = 0, wornPerTenThousand = rk.wornDropPerTenThousand)

  /** 火龙珠是哪件物品 */
  def fireOrb: ItemName = ItemName(v(K.fireOrb))

  /** 这一个死了掉几颗火龙珠：必掉的加上按掉率掷一次 */
  def orbs(rk: ManorRank)(using Rng): Int = rk.orbsSure + (if DeathDrops.hits(rk.orbPerTenThousand) then 1 else 0)
