package mir.social

import mir.core.Millis
import mir.model.ItemInstance
import mir.protocol.{ExchangeView, LotView}
import mir.rules.ExchangeRules
import mir.world.{Due, ExchangeDesk, Lot}
import zio.json.*

import scala.collection.mutable

/** 交易所存盘的一条（#1776）：一单在卖的，或欠某人的一笔；编号全服不重（Lot.id、Due.id 共用一套） */
enum ExchangeEntry:
  case Listed(lot: Lot)
  case Owed(due: Due)

  def id: Long = this match
    case Listed(l) => l.id
    case Owed(d)   => d.id

object ExchangeEntry:
  given JsonCodec[ExchangeEntry] = DeriveJsonCodec.gen

/**
 * 交易所存哪儿（服务端是 mir.db 的 exchange 表，一条一行）：每次改动当场写，放进和拿掉的在同一个事务里
 * （卖掉一单 = 拿掉这单 + 记一笔欠卖家的钱，不会只做一半）。
 */
trait ExchangeLedger:
  def write(put: List[ExchangeEntry], drop: List[Long]): Unit

object ExchangeLedger:
  /** 不存（测试、本机） */
  val Off: ExchangeLedger = (_, _) => ()

/**
 * 全服的交易所（#1776，规则见 mir.rules.ExchangeRules）：在卖的单子和欠各人的（卖出的钱、到期退回的东西）。
 * 世界经 ExchangeDesk 挂单、卖、撤回，给在线的人收欠他的；服务端每步 tick 一次把到期的单子改成「退回仓库」欠卖家。
 * 只在游戏线程里用；每次改动当场写进 ledger，开服时从 saved 接上（编号接着最大的往后发）。
 */
final class ExchangeBoard(ledger: ExchangeLedger = ExchangeLedger.Off, saved: Seq[ExchangeEntry] = Nil) extends ExchangeDesk:
  private val open   = mutable.LinkedHashMap.from(saved.collect { case ExchangeEntry.Listed(l) => l.id -> l }.sortBy(_._1))
  private val owed   = mutable.LinkedHashMap.from(saved.collect { case ExchangeEntry.Owed(d) => d.id -> d }.sortBy(_._1))
  private var nextId = saved.map(_.id).maxOption.fold(1L)(_ + 1)
  /** 告诉过「金币放不下」的那几笔（不存盘：开服后再说一次） */
  private val reminded = mutable.Set.empty[Long]
  private val log      = mutable.ArrayBuffer.empty[String]

  private def newId(): Long =
    val id = nextId
    nextId += 1
    id

  // ---------------- 世界问的（ExchangeDesk） ----------------

  def lots: Vector[Lot] = open.values.toVector

  def lot(id: Long): Option[Lot] = open.get(id)

  def listedBy(seller: String): Int = open.values.count(_.seller == seller)

  def list(seller: String, item: ItemInstance, price: Int, feePct: Int, now: Millis, until: Millis): Either[String, Lot] =
    val l = Lot(newId(), seller, item, price, feePct, now, until)
    open(l.id) = l
    ledger.write(List(ExchangeEntry.Listed(l)), Nil)
    log += s"交易所：${seller}挂出 ${ExchangeRules.label(item)}，标价 $price 金币（第 ${l.id} 单）"
    Right(l)

  def sell(id: Long, buyer: String, now: Millis): Option[Lot] =
    open.remove(id).map { l =>
      val fee = ExchangeRules.fee(l.price, l.feePct)
      val what = ExchangeRules.label(l.item)
      val due  = Due.Proceeds(newId(), l.seller, l.id, what, buyer, l.price, fee)
      owed(due.id) = due
      ledger.write(List(ExchangeEntry.Owed(due)), List(l.id))
      log += s"交易所：${buyer}买了${l.seller}的 $what，${l.price} 金币，手续费 $fee（第 ${l.id} 单）"
      l
    }

  def withdraw(id: Long, now: Millis): Option[Lot] =
    open.remove(id).map { l =>
      ledger.write(Nil, List(l.id))
      log += s"交易所：${l.seller}撤回 ${ExchangeRules.label(l.item)}（第 ${l.id} 单）"
      l
    }

  def dues(owner: String): Vector[Due] =
    if owed.isEmpty then Vector.empty else owed.values.filter(_.owner == owner).toVector

  def settle(owner: String, ids: Set[Long]): Unit =
    val done = ids.toList.filter(id => owed.get(id).exists(_.owner == owner))
    if done.nonEmpty then
      done.foreach { id =>
        owed.remove(id)
        reminded -= id
      }
      ledger.write(Nil, done)

  def remind(id: Long): Boolean = owed.contains(id) && reminded.add(id)

  def view(viewer: String): ExchangeView =
    val waiting = owed.values.collect { case p: Due.Proceeds if p.owner == viewer => p.net }.sum
    ExchangeView(open.values.toList.map(l => LotView(l.id, l.seller, l.item, l.price, l.feePct, l.until)), waiting)

  // ---------------- 服务端每步调 ----------------

  /** 到期没人买的单子：拿掉，改成「退回仓库」欠卖家（他在线时由他所在的图放进仓库） */
  def tick(now: Millis): Unit =
    val due = open.values.filter(_.until <= now).toList
    if due.nonEmpty then
      val back = due.map { l =>
        open.remove(l.id)
        val d = Due.Returned(newId(), l.seller, l.id, l.item)
        owed(d.id) = d
        log += s"交易所：${l.seller}的 ${ExchangeRules.label(l.item)} 到期没卖出，退回仓库（第 ${l.id} 单）"
        d
      }
      ledger.write(back.map(ExchangeEntry.Owed(_)), due.map(_.id))

  /** 有没有这个人的东西（在卖的、欠他的）：删角色前问，有就不让删 */
  def holds(name: String): Boolean = open.values.exists(_.seller == name) || owed.values.exists(_.owner == name)

  /** 取走要写进服务端日志的行 */
  def drain(): Vector[String] =
    val out = log.toVector
    log.clear()
    out
