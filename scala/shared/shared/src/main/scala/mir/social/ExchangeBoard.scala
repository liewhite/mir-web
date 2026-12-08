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
 * （卖掉一单 = 拿掉这单 + 记一笔欠卖家的钱，不会只做一半）。put 的都是新编号（一条写下后不改，只会被拿掉）。
 * 写不进去就抛错（ExchangeBoard 先写库、成了再改内存，抛错时内存和库都照旧）。
 */
trait ExchangeLedger:
  def write(put: List[ExchangeEntry], drop: List[Long]): Unit

object ExchangeLedger:
  /** 不存（测试、本机） */
  val Off: ExchangeLedger = (_, _) => ()

/**
 * 全服的交易所（#1776，规则见 mir.rules.ExchangeRules）：在卖的单子和欠各人的（卖出的钱、到期退回的东西）。
 * 世界经 ExchangeDesk 挂单、卖、撤回，给在线的人收欠他的；服务端每步 tick 一次把到期的单子改成「退回仓库」欠卖家。
 * 只在游戏线程里用；每次改动先写进 ledger、写成了再改内存（#1779：写库抛错时两边都照旧，不会内存里退了、库里还在，重启再退一次）。
 * 开服时从 saved 接上，编号从 lastId（库里最大的编号，含解不开的行）往后发，不会重用到库里已有的编号。
 * 角色存档不在这个事务里（存档是游戏线程之外一批批写的）：买家付了钱、东西进包的存档要等下一次 checkpoint，
 * 这中间崩溃是「买家钱没扣、东西也没到、卖家记了一笔钱」，全服多了一笔卖价；和交易、扑克结算一样按「立刻 checkpoint」缩小窗口，没做成同一事务。
 */
final class ExchangeBoard(ledger: ExchangeLedger = ExchangeLedger.Off, saved: Seq[ExchangeEntry] = Nil, lastId: Long = 0L) extends ExchangeDesk:
  private val open   = mutable.LinkedHashMap.from(saved.collect { case ExchangeEntry.Listed(l) => l.id -> l }.sortBy(_._1))
  private val owed   = mutable.LinkedHashMap.from(saved.collect { case ExchangeEntry.Owed(d) => d.id -> d }.sortBy(_._1))
  private var nextId = (lastId +: saved.map(_.id)).max + 1
  /** 告诉过「金币放不下」的那几笔（不存盘：开服后再说一次） */
  private val reminded = mutable.Set.empty[Long]
  /** 押着、还不给的几笔（credit held，不存盘：重启后照常到账） */
  private val held     = mutable.Set.empty[Long]
  private val log      = mutable.ArrayBuffer.empty[String]

  /** nextId 这个编号已经写进库了：下一个往后挪 */
  private def used(): Unit = nextId += 1

  // ---------------- 世界问的（ExchangeDesk） ----------------

  def lots: Vector[Lot] = open.values.toVector

  def lot(id: Long): Option[Lot] = open.get(id)

  def listedBy(seller: String): Int = open.values.count(_.seller == seller)

  def list(seller: String, item: ItemInstance, price: Int, feePct: Int, now: Millis, until: Millis): Either[String, Lot] =
    val l = Lot(nextId, seller, item, price, feePct, now, until)
    ledger.write(List(ExchangeEntry.Listed(l)), Nil)
    used()
    open(l.id) = l
    log += s"交易所：${seller}挂出 ${ExchangeRules.label(item)}，标价 $price 金币（第 ${l.id} 单）"
    Right(l)

  def sell(id: Long, buyer: String, now: Millis): Option[Lot] =
    open.get(id).map { l =>
      val fee  = ExchangeRules.fee(l.price, l.feePct)
      val what = ExchangeRules.label(l.item)
      val due  = Due.Proceeds(nextId, l.seller, l.id, what, buyer, l.price, fee)
      ledger.write(List(ExchangeEntry.Owed(due)), List(l.id))
      used()
      open.remove(id)
      owed(due.id) = due
      log += s"交易所：${buyer}买了${l.seller}的 $what，${l.price} 金币，手续费 $fee（第 ${l.id} 单）"
      l
    }

  def withdraw(id: Long, now: Millis): Option[Lot] =
    open.get(id).map { l =>
      ledger.write(Nil, List(l.id))
      open.remove(id)
      log += s"交易所：${l.seller}撤回 ${ExchangeRules.label(l.item)}（第 ${l.id} 单）"
      l
    }

  def dues(owner: String): Vector[Due] =
    if owed.isEmpty then Vector.empty else owed.values.filter(d => d.owner == owner && !held(d.id)).toVector

  def settle(owner: String, ids: Set[Long]): Unit =
    val done = ids.toList.filter(id => owed.get(id).exists(_.owner == owner) && !held(id))
    if done.nonEmpty then
      ledger.write(Nil, done)
      done.foreach { id =>
        owed.remove(id)
        reminded -= id
      }

  def remind(id: Long): Boolean = owed.contains(id) && reminded.add(id)

  def view(viewer: String): ExchangeView =
    val waiting = owed.values.filter(d => d.owner == viewer && !held(d.id)).map(_.gold).sum
    ExchangeView(open.values.toList.map(l => LotView(l.id, l.seller, l.item, l.price, l.feePct, l.until)), waiting)

  def credit(owner: String, amount: Long, what: String, held: Boolean): Option[Long] =
    Option.when(amount > 0) {
      val d = Due.Credit(nextId, owner, what, amount)
      ledger.write(List(ExchangeEntry.Owed(d)), Nil)
      used()
      owed(d.id) = d
      if held then this.held += d.id
      log += s"待领：${what}欠${owner} $amount 金币${if held then "（押着，这一手打完再定）" else ""}（第 ${d.id} 笔）"
      d.id
    }

  def release(id: Long, pay: Long): Unit =
    if held(id) then
      owed.get(id).collect { case c: Due.Credit => c }.foreach { c =>
        if pay == c.amount then log += s"待领：第 $id 笔（${c.owner} ${c.amount} 金币）原样放出"
        else
          val next = Option.when(pay > 0)(c.copy(id = nextId, amount = pay))
          ledger.write(next.map(ExchangeEntry.Owed(_)).toList, List(id))
          next.foreach { n =>
            used()
            owed(n.id) = n
          }
          owed.remove(id)
          log += s"待领：第 $id 笔（${c.owner} 押 ${c.amount}）改成 ${next.fold("不给")(n => s"给 ${n.amount} 金币（第 ${n.id} 笔）")}"
      }
      held -= id

  // ---------------- 服务端每步调 ----------------

  /** 到期没人买的单子：拿掉，改成「退回仓库」欠卖家（他在线时由他所在的图放进仓库） */
  def tick(now: Millis): Unit =
    val due = open.values.filter(_.until <= now).toList
    if due.nonEmpty then
      val back = due.zipWithIndex.map((l, i) => Due.Returned(nextId + i, l.seller, l.id, l.item))
      ledger.write(back.map(ExchangeEntry.Owed(_)), due.map(_.id))
      due.zip(back).foreach { (l, d) =>
        used()
        open.remove(l.id)
        owed(d.id) = d
        log += s"交易所：${l.seller}的 ${ExchangeRules.label(l.item)} 到期没卖出，退回仓库（第 ${l.id} 单）"
      }

  /** 有没有这个人的东西（在卖的、欠他的）：删角色前问，有就不让删 */
  def holds(name: String): Boolean = open.values.exists(_.seller == name) || owed.values.exists(_.owner == name)

  /** 取走要写进服务端日志的行 */
  def drain(): Vector[String] =
    val out = log.toVector
    log.clear()
    out
