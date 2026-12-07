package mir.world

import mir.core.*
import mir.model.{GearTier, Job}
import mir.protocol.BountyBoardView
import zio.json.*

/**
 * 一份悬赏的猎人此刻在哪（#1723）：
 *  - Fresh：还没出发（刚下的单），追上来时照现在的表满血刷 alive 个；
 *  - Stowed：目标换图、下线时收起来了，各自此刻的样子（血蓝、剩的药符、它的宝宝），追上来照原样放回（不回满）；
 *  - Afield：在目标所在的图上追着（那张图的 Bots 管着）。
 */
enum Pack:
  case Fresh
  case Stowed(hunters: List[CharacterData])
  case Afield

object Pack:
  given JsonCodec[Pack] = DeriveJsonCodec.gen

/**
 * 一份悬赏（#1723，规则见 mir.rules.BountyRules）：id 认这一份；target 目标、employer 雇主（角色名）；雇了 count 个 tier 档 job 职业的猎人，
 * 还活着 alive 个；leftMs 是上次结算时还剩多久（只算目标在线的时间，结算见 BountyBoard）；placedAt 下单时刻。
 */
final case class Bounty(
    id: Long,
    target: String,
    employer: String,
    tier: GearTier,
    job: Job,
    count: Int,
    alive: Int,
    leftMs: Long,
    pack: Pack,
    placedAt: Millis
)

object Bounty:
  given JsonCodec[Bounty] = DeriveJsonCodec.gen

/**
 * 悬赏在世界这边的样子（#1723）：悬赏跨地图、全服一份（服务端是 mir.social.BountyBoard），世界下单、问「这个人身上有哪几份」，
 * 报告目标进出本图、猎人收起放出、猎人死了、目标被猎人杀了。同一个线程里先后调，人按角色名认。
 * 给玩家的通知（目标、雇主可能在别的图或不在线）由它发，不经世界。
 */
trait BountyDesk:
  /**
   * 下单（世界查过 NPC、档、个数、金币）：再查目标（有这个角色、够等级、不是自己）和上限（目标身上几个、雇主挂了几份），
   * 都过了就登记、告诉目标；返回这一份（世界随后收钱）。
   */
  def place(employer: String, target: String, tier: GearTier, job: Job, count: Int, now: Millis): Either[String, Bounty]

  /** 目标身上还在追的悬赏（先下的在前） */
  def on(target: String): Vector[Bounty]

  /** 这一份还在追 */
  def active(id: Long): Boolean

  /** 目标进了一张图（上线、换图）：counting 为 false 的图（试炼房）不计时 */
  def arrive(target: String, counting: Boolean, now: Millis): Unit

  /** 目标离开了本图（换图、下线）：停表 */
  def depart(target: String, now: Millis): Unit

  /** 猎人从这一份里出发、上图（返回出发前的样子：pack 是 Fresh 或 Stowed）；已在图上、已结束为 None */
  def launch(id: Long): Option[Bounty]

  /** 目标离开本图时，这一份的猎人收起来（各自的样子），等他到了别处再放出 */
  def stow(id: Long, hunters: List[CharacterData]): Unit

  /** 这一份的一个猎人 hunter 死在 at，最后一下是 killer 打的（宝宝算主人；没人为空）：全死了就结束 */
  def fell(id: Long, hunter: String, at: Cell, killer: Option[String], now: Millis): Unit

  /** 目标被猎人 by 杀了：他身上的悬赏全部结束 */
  def caught(target: String, by: String, now: Millis): Unit

  /** 这一份刷不出来了（悬赏表里没这一档了）：作废 */
  def void(id: Long, now: Millis): Unit

  /** 公告板 */
  def board(now: Millis): BountyBoardView

object BountyDesk:
  /** 没有悬赏这回事（测试、没给的场合）：下单一律拒绝 */
  val Closed: BountyDesk = new BountyDesk:
    def place(employer: String, target: String, tier: GearTier, job: Job, count: Int, now: Millis): Either[String, Bounty] = Left("这里不接悬赏")
    def on(target: String): Vector[Bounty]                  = Vector.empty
    def active(id: Long): Boolean                           = false
    def arrive(target: String, counting: Boolean, now: Millis): Unit = ()
    def depart(target: String, now: Millis): Unit           = ()
    def launch(id: Long): Option[Bounty]                    = None
    def stow(id: Long, hunters: List[CharacterData]): Unit = ()
    def fell(id: Long, hunter: String, at: Cell, killer: Option[String], now: Millis): Unit = ()
    def caught(target: String, by: String, now: Millis): Unit = ()
    def void(id: Long, now: Millis): Unit                   = ()
    def board(now: Millis): BountyBoardView                 = BountyBoardView(Nil, Nil)
