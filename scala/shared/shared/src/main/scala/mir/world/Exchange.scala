package mir.world

import mir.core.*
import mir.model.ItemInstance
import mir.protocol.ExchangeView
import zio.json.*

/**
 * 交易所里挂着的一单（#1776，规则见 mir.rules.ExchangeRules）：id 认这一单（全服不重，和待领共用一套编号）；seller 卖家（角色名）；
 * item 原样那件（极品、强化、持久、几个都在里面）；price 标价（金币总价）；feePct 挂单时的手续费百分数；until 到这时没人买就退回卖家仓库。
 */
final case class Lot(id: Long, seller: String, item: ItemInstance, price: Int, feePct: Int, listedAt: Millis, until: Millis)

object Lot:
  given JsonCodec[Lot] = DeriveJsonCodec.gen

/**
 * 交易所欠某个角色的（#1776）：卖家不在线、或身上放不下时攒着，他在线、放得下时由他所在的图收进身上（Consignments）。
 *  - Proceeds：一单卖出了，该给卖家的钱（标价减手续费）；
 *  - Returned：一单到期没人买，退回卖家仓库的东西；
 *  - Credit：别处欠的金币（#1779，德州扑克：离桌时身上放不下的筹码、掉线时全押留在牌局里的那一手分到的），what 说是哪来的。
 * 金币（Proceeds、Credit）在牌桌上坐着时不到账（扑克入座时按身上金币留了赢钱的余量，到账会挤掉它），离座后再收。
 */
enum Due:
  case Proceeds(id: Long, owner: String, lot: Long, label: String, buyer: String, price: Int, fee: Long)
  case Returned(id: Long, owner: String, lot: Long, item: ItemInstance)
  case Credit(id: Long, owner: String, what: String, amount: Long)

  def id: Long
  def owner: String

object Due:
  given JsonCodec[Due] = DeriveJsonCodec.gen

  extension (p: Proceeds) def net: Long = p.price.toLong - p.fee

  extension (d: Due)
    /** 这一笔给多少金币（退回东西的为 0） */
    def gold: Long = d match
      case p: Proceeds => p.net
      case c: Credit   => c.amount
      case _: Returned => 0L

/**
 * 交易所在世界这边的样子（#1776）：交易所全服一份（服务端是 mir.social.ExchangeBoard，存 mir.db），世界查挂单、挂上、卖掉、撤回，
 * 每步给本图在线的人收欠他的（钱进金币、退回的进仓库）。同一个线程里先后调，人按角色名认。
 * 能不能挂、买得起放得下由世界先查（同一线程，中间不会变），这里只记账、存盘。
 */
trait ExchangeDesk:
  /** 全部在卖的（先挂的在前） */
  def lots: Vector[Lot]

  def lot(id: Long): Option[Lot]

  /** 这个人挂着几单 */
  def listedBy(seller: String): Int

  /** 挂上一单（世界已从包裹里拿出 item）：返回这一单；没开交易所为 Left */
  def list(seller: String, item: ItemInstance, price: Int, feePct: Int, now: Millis, until: Millis): Either[String, Lot]

  /** 卖给 buyer（世界已查过钱、包裹）：拿掉这一单、给卖家记一笔待领的钱，返回卖掉的那单；已经没有了为空 */
  def sell(id: Long, buyer: String, now: Millis): Option[Lot]

  /** 卖家撤回：拿掉这一单返回；已经没有了为空 */
  def withdraw(id: Long, now: Millis): Option[Lot]

  /** 欠这个人的（先欠的在前） */
  def dues(owner: String): Vector[Due]

  /** 这几笔已经收进他身上了 */
  def settle(owner: String, ids: Set[Long]): Unit

  /** 这一笔收不进（金币放不下）时要不要告诉他：每笔只说一次（开服后重新说一次） */
  def remind(id: Long): Boolean

  /** 交易所 NPC 那里给 viewer 看的样子 */
  def view(viewer: String): ExchangeView

  /**
   * 记一笔欠 owner 的金币（Due.Credit，#1779）：返回编号；没开交易所为空（调用方自己兜底）。
   * held 为真时先押着：dues 里不出现、不到账，直到 release（德州扑克掉线全押的人：这一手打完才知道分多少）。
   * 押着的不存盘标记：服务端崩溃重启后押着的照常到账（= 这一手作废、退回押进去的）。
   */
  def credit(owner: String, amount: Long, what: String, held: Boolean): Option[Long]

  /** 押着的那笔（credit held）放出去，改成给 pay 金币（0 = 不给了，删掉；和押的一样就原样放出） */
  def release(id: Long, pay: Long): Unit

object ExchangeDesk:
  /** 没有交易所（测试、没给的场合）：挂单一律拒绝 */
  val Closed: ExchangeDesk = new ExchangeDesk:
    def lots: Vector[Lot]                 = Vector.empty
    def lot(id: Long): Option[Lot]        = None
    def listedBy(seller: String): Int     = 0
    def list(seller: String, item: ItemInstance, price: Int, feePct: Int, now: Millis, until: Millis): Either[String, Lot] = Left("这里没有交易所")
    def sell(id: Long, buyer: String, now: Millis): Option[Lot] = None
    def withdraw(id: Long, now: Millis): Option[Lot]            = None
    def dues(owner: String): Vector[Due]  = Vector.empty
    def settle(owner: String, ids: Set[Long]): Unit = ()
    def remind(id: Long): Boolean         = false
    def view(viewer: String): ExchangeView = ExchangeView(Nil, 0L)
    def credit(owner: String, amount: Long, what: String, held: Boolean): Option[Long] = None
    def release(id: Long, pay: Long): Unit = ()
