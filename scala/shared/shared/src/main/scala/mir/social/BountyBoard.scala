package mir.social

import mir.core.{Cell, Millis, OnlineClock}
import mir.model.{GearTier, Job}
import mir.protocol.{BountyBoardView, BountyDone, BountyOpen, BountyOutcome, ServerMsg, Tone}
import mir.rules.BountyRules
import mir.world.{Bounty, BountyDesk, CharacterData, Pack}
import zio.json.*

import scala.collection.mutable

/** 悬赏登记存盘的样子（#1723）：还在追的、最近结束的（新的在前）、下一份的编号 */
final case class BountyState(open: List[Bounty] = Nil, done: List[BountyDone] = Nil, nextId: Long = 1L)

object BountyState:
  given JsonCodec[BountyState] = DeriveJsonCodec.gen

/** 悬赏登记存哪儿（服务端是 mir.db 的 bounty_board 表）：每次改了整份存（份数少，一份很小） */
trait BountyLedger:
  def save(state: BountyState): Unit

object BountyLedger:
  /** 不存（测试、本机） */
  val Off: BountyLedger = _ => ()

/** 下单时查目标：按名字（不分大小写）找已有的角色，给出真名字和等级；没有为空（服务端查数据库） */
type BountyLookup = String => Option[(String, Int)]

/**
 * 全服的悬赏登记和公告板（#1723，规则见 mir.rules.BountyRules）：世界经 BountyDesk 下单、报告目标进出、猎人收起放出和死活；
 * 这里管计时（只算目标在线、不在试炼房的时间）、上限、结束和通知（目标、雇主可能在别的图或不在线，通知只发给在线的），
 * 公告板（还在追的 + 最近 bountyHistory 条结果）。只在游戏线程里用；每次改了整份存进 ledger，开服时从 saved 接上
 * （崩溃时在图上的猎人没收起来，按还活着的个数满血重来）。
 */
final class BountyBoard(lookup: BountyLookup, ledger: BountyLedger = BountyLedger.Off, saved: BountyState = BountyState()) extends BountyDesk:
  /** 还在追的，按下单先后 */
  private val open = mutable.LinkedHashMap.from(saved.open.map { b =>
    b.id -> (b.pack match
      case Pack.Afield => b.copy(pack = Pack.Fresh)
      case _           => b)
  })
  private var done   = saved.done.toVector
  private var nextId = saved.nextId
  /** 在线的目标：名字 → 从几时起在计时（None = 在线但不计时，如在试炼房里） */
  private val clocks = mutable.Map.empty[String, Option[Millis]]
  /** 已经告诉过目标的悬赏（下单时他不在线的，上线时再告诉） */
  private val told    = mutable.Set.empty[Long]
  private val letters = mutable.ArrayBuffer.empty[Letter]
  private val log     = mutable.ArrayBuffer.empty[String]

  // ---------------- 世界问的（BountyDesk） ----------------

  def place(employer: String, target: String, tier: GearTier, job: Job, count: Int, now: Millis): Either[String, Bounty] =
    for
      row        <- BountyRules.open(tier)
      (name, lv) <- lookup(target).toRight(s"没有叫「$target」的角色")
      _          <- Either.cond(name != employer, (), "不能悬赏自己")
      _          <- Either.cond(lv >= BountyRules.minLevel, (), s"${name}还不到 ${BountyRules.minLevel} 级，不能悬赏")
      chasing     = on(name).map(_.alive).sum
      _          <- Either.cond(chasing + count <= BountyRules.maxOnTarget, (), s"${name}身上已经有 $chasing 个赏金猎人，最多 ${BountyRules.maxOnTarget} 个")
      mine        = open.values.count(_.employer == employer)
      _          <- Either.cond(mine < BountyRules.maxOrders, (), s"你已经挂了 $mine 份悬赏，最多同时 ${BountyRules.maxOrders} 份")
    yield
      settle(name, now)
      val b = Bounty(nextId, name, employer, tier, job, count, count, row.termMs, Pack.Fresh, now)
      nextId += 1
      open(b.id) = b
      if clocks.contains(name) then announce(b)
      log += s"悬赏：${employer}悬赏${name}，$count 个${BountyRules.nameOf(tier, job)}，${BountyRules.termText(row)}（第 ${b.id} 份）"
      persist()
      b

  def on(target: String): Vector[Bounty] = open.values.filter(_.target == target).toVector

  def active(id: Long): Boolean = open.contains(id)

  def arrive(target: String, counting: Boolean, now: Millis): Unit =
    settle(target, now)
    clocks(target) = Option.when(counting)(now)
    on(target).filterNot(b => told(b.id)).foreach(announce)

  def depart(target: String, now: Millis): Unit =
    settle(target, now)
    clocks.remove(target)
    persist()

  def launch(id: Long): Option[Bounty] =
    open.get(id).filter(_.pack != Pack.Afield).map { b =>
      open(id) = b.copy(pack = Pack.Afield)
      persist()
      b
    }

  def stow(id: Long, hunters: List[CharacterData]): Unit =
    open.get(id).foreach { b =>
      // 一个都没收到（不该有：活着的都在图上）就按还活着的个数满血重来
      open(id) = if hunters.isEmpty then b.copy(pack = Pack.Fresh) else b.copy(pack = Pack.Stowed(hunters), alive = hunters.size)
      persist()
    }

  def fell(id: Long, hunter: String, at: Cell, killer: Option[String], now: Millis): Unit =
    open.get(id).foreach { b =>
      val left = b.copy(alive = b.alive - 1)
      log += s"悬赏：第 ${b.id} 份（${b.employer}悬赏${b.target}）的猎人${hunter}死在 (${at.x},${at.y})，${killer.fold("没人打死（跟着死、自爆等）")(k => s"杀它的是$k")}，还剩 ${math.max(0, left.alive)} 个"
      if left.alive <= 0 then finish(left, BountyOutcome.Routed, now)
      else
        open(id) = left
        persist()
    }

  def caught(target: String, by: String, now: Millis): Unit = on(target).foreach(finish(_, BountyOutcome.Caught(by), now))

  def void(id: Long, now: Millis): Unit = open.get(id).foreach(finish(_, BountyOutcome.Void, now))

  def board(now: Millis): BountyBoardView =
    BountyBoardView(
      open.values.toList.map(b => BountyOpen(b.target, b.employer, b.tier, b.job, b.count, b.alive, left(b, now), running(b.target))),
      done.toList
    )

  // ---------------- 服务端每步调 ----------------

  /** 到时间的结束（只算目标在线、在计时的时间） */
  def tick(now: Millis): Unit =
    open.values.toVector.filter(b => clockOf(b).over(now)).foreach(finish(_, BountyOutcome.Expired, now))

  /** 取走攒下的通知（发给在线的目标、雇主）和要写进服务端日志的行 */
  def drain(): (Vector[Letter], Vector[String]) =
    val out = (letters.toVector, log.toVector)
    letters.clear()
    log.clear()
    out

  // ---------------- 内部 ----------------

  private def running(target: String): Boolean = clocks.get(target).exists(_.isDefined)

  /** 一份的倒计时：存的是上次结算时还剩多久，走不走、从几时起走看目标（同一目标身上各份一起走、一起停，算法同雇佣兵的契约，OnlineClock） */
  private def clockOf(b: Bounty): OnlineClock = OnlineClock(b.leftMs, clocks.get(b.target).flatten)

  /** 此刻还剩多久 */
  private def left(b: Bounty, now: Millis): Long = clockOf(b).left(now)

  /** 把目标身上各份从上次结算到 now 的在线时间扣掉，从 now 重新起算 */
  private def settle(target: String, now: Millis): Unit =
    if running(target) then
      on(target).foreach(b => open(b.id) = b.copy(leftMs = left(b, now)))
      clocks(target) = Some(now)

  /** 告诉目标有人悬赏他 */
  private def announce(b: Bounty): Unit =
    told += b.id
    tell(b.target, s"${b.employer}出钱悬赏你！${b.alive} 个${BountyRules.nameOf(b.tier, b.job)}要来追杀你：撑过 ${BountyRules.leftText(b.leftMs)}（只算你在线的时间）或把他们都打死就没事了；被他们杀死一次悬赏就结束", Tone.Bad)

  private def tell(to: String, text: String, tone: Tone): Unit = letters += Letter(to, ServerMsg.Notice(text, tone))

  /** 一份结束：从还在追的里拿掉，记进公告板的结果，告诉雇主和目标，记日志 */
  private def finish(b: Bounty, outcome: BountyOutcome, now: Millis): Unit =
    settle(b.target, now)
    open.remove(b.id)
    told -= b.id
    done = (BountyDone(b.target, b.employer, b.tier, b.job, b.count, outcome, now) +: done).take(BountyRules.history)
    val (toEmployer, toTarget) = outcome match
      case BountyOutcome.Caught(by) => (s"你悬赏的${b.target}被赏金猎人${by}杀了，悬赏完成" -> Tone.Good, s"你被赏金猎人${by}杀了，身上的悬赏都结束了" -> Tone.Bad)
      case BountyOutcome.Routed     => (s"你雇去追杀${b.target}的赏金猎人都死了，悬赏失败" -> Tone.Bad, s"${b.employer}雇来追杀你的赏金猎人都死了，这份悬赏结束了" -> Tone.Good)
      case BountyOutcome.Expired    => (s"你对${b.target}的悬赏到时间了，他活了下来" -> Tone.Bad, s"${b.employer}的悬赏到时间了，赏金猎人走了" -> Tone.Good)
      case BountyOutcome.Void       => (s"你对${b.target}的悬赏作废了（这一档现在不雇了）" -> Tone.System, s"${b.employer}的悬赏作废了" -> Tone.System)
    tell(b.employer, toEmployer._1, toEmployer._2)
    tell(b.target, toTarget._1, toTarget._2)
    log += s"悬赏结束：${b.employer}悬赏${b.target}（第 ${b.id} 份，${b.count} 个${BountyRules.nameOf(b.tier, b.job)}）——${b.target}${outcome.label}"
    persist()

  private def persist(): Unit = ledger.save(BountyState(open.values.toList, done.toList, nextId))
