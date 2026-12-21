package mir.rules

import mir.core.{Cell, Digits, Gold, MapId}
import mir.data.{DrugRule, MapDef}
import mir.tuning.{ManorParams as K, Tuning}

/**
 * 花钱进的场所的规矩：谁能进、门票、图里许什么（#1570 卧龙山庄，用户 12-02 定，原版卧龙山庄的简化版：去掉挖尸体收费那部分；
 * #1759 火龙神殿，用户 12-08 定和卧龙山庄一样花钱进，同一张表、同一套机制）。
 * 数都在宽表 manor.tsv（mir.tuning.ManorParams），一个场所一列，每次现查，换表即生效。图里的人机和别的图一样照人机站点表 bot-spots.tsv 放（mir.world.Outposts，#1626）。
 * - 进门：找场所那一列 manorNpc 写的 NPC（MerchantService.Manor）交门票（manorFee 金币）、够 manorMinLevel 级，传到 manorEntry；不限时，出来用回城卷。
 *   开关 manorOpen 关着时只放行 manorTesters 里的账号（用户 12-02 23:44：等他自己试过再开）。
 * - 图里：随机传送（manorRandomMove）、诱惑来的宝宝（manorTamedPets，不许时寄存在身上）、许喝的药（manorDrugs）。
 */
object ManorRules:
  /** 一个场所：名字（manor.tsv 的列名，给玩家看）和它那一列的值 */
  final class Venue private[ManorRules] (val name: String, v: K.Values):
    def npc: String     = v(K.npc)
    def map: MapId      = K.mapId(v)
    def entry: Cell     = v(K.entry)
    def fee: Gold       = Gold(v(K.fee).toInt)
    def minLevel: Int   = v(K.minLevel)
    def drugs: DrugRule = v(K.drugs)
    def intro: String   = v(K.intro)
    /** 图里不许随机传送（随机卷和瞬息移动都算） */
    def randomMoveBarred: Boolean = !v(K.randomMove)
    /** 图里不许诱惑来的宝宝 */
    def barsTamed: Boolean = !v(K.tamedPets)
    /** 随机传送被拒时给玩家看的话 */
    def randomMoveRefusal: String = s"${name}里不能随机传送"
    /** 交门票后的话（不收门票的场所不提钱） */
    def welcome: String = if fee.value > 0 then s"交了门票 ${fee.value} 金币，进入$name" else s"进入$name"

    /** 在图里每次扣多少金币（#2216）；None = 不扣 */
    def toll: Option[Tolls] = Option.when(v(K.toll) > 0) {
      val (m, c) = tollHome
      Tolls(Gold(v(K.toll)), v(K.tollMs).toLong, m, c)
    }

    /** 钱不够扣时送回哪里：收门票的 NPC 所在的城的那一点（换表时已查过有） */
    private def tollHome: (MapId, Cell) =
      val t = Tuning.current
      t.npcs.rows.iterator.filter(_.name == npc).flatMap(m => t.maps.town(m.map).map(m.map -> _)).nextOption()
        .getOrElse(t.maps.homeMap -> t.maps.homeAt)

    /** 关着时谁能进：账号在放行名单里（不分大小写）。account 为空（本机模式没有账号）按不在名单算。 */
    def admits(account: Option[String]): Boolean =
      v(K.open) || account.exists(a => v(K.testers).exists(_.equalsIgnoreCase(a)))

    /** 进不了的原因（给玩家看）；None 能进 */
    def refusal(account: Option[String], level: Int, gold: Gold): Option[String] =
      if !admits(account) then Some(s"${name}还没开放，请稍后再来")
      else if level < minLevel then Some(s"要 $minLevel 级才能进$name")
      else if gold.value < fee.value then Some(s"门票要 ${fee.value} 金币，你的金币不够")
      else None

  /**
   * 烧钱图的扣钱（#2216，用户 12-21 定）：活着的在线玩家在图里每满 everyMs 扣 gold；不够扣就送回 homeMap 的 homeAt（收门票的 NPC 所在的城）。
   * 进图（含上线、复活后重进）起算，死了、下线、离开就停。规矩在 mir.world.TollKeeper。
   */
  final case class Tolls(gold: Gold, everyMs: Long, homeMap: MapId, homeAt: Cell):
    /** 钱不够时给玩家看的话 */
    def broke(venue: String, homeTitle: String): String = s"金币不够付${venue}的花费（每次 ${Digits.grouped(gold.value)}），送回$homeTitle"

  /** 表里的全部场所（按列的先后） */
  def venues: Vector[Venue] = K.venues(Tuning.current(K)).map((n, v) => Venue(n, v))

  /** 这张图是哪个场所（不是为空） */
  def venueAt(m: MapDef): Option[Venue] = venueOn(m.id)
  def venueOn(id: MapId): Option[Venue] = venues.find(_.map == id)

  /** 这个 NPC（按名字）收哪个场所的门票 */
  def venueOf(npcName: String): Option[Venue] = venues.find(_.npc == npcName)

  def isManor(m: MapDef): Boolean = venueAt(m).isDefined
  def barsRandomMove(m: MapDef): Option[String] = venueAt(m).filter(_.randomMoveBarred).map(_.randomMoveRefusal)
  def barsTamed(m: MapDef): Option[Venue] = venueAt(m).filter(_.barsTamed)
