package mir.client.net

import mir.protocol.{Device, DisplayInfo, NetReport, RttStats, SessionCmd}

/**
 * 记这一页的网络和页面状况，攒成报告发给服务端记日志（#1401）：服务端只知道「30 秒没收到消息」，
 * 分不清是网络断了、手机切了后台，还是页面卡死了，所以由页面自己报。
 * - 对时（Ping/Pong）的往返和没回应的次数：网络好坏；
 * - 页面在前台时两帧隔了超过 1 秒：设备卡（主线程忙、手机发热降频等）；
 * - 页面在后台的时长：切 App、锁屏（iOS 会把整页冻住，连协议层的 pong 都不回）；
 * - 断线时：断前最后收到服务端消息隔了多久、那段里在不在后台、有没有卡住，重连上后补报；
 * - 帧率和每帧耗时（#1905，见 FrameMeter），每次连上后的第一份报告另带画面环境（画布大小、显卡）。
 *
 * 不碰 DOM：时刻都由调用方给（本地单调时钟 performance.now，毫秒），画面环境由 display 现取，在测试里能直接跑。
 */
final class NetWatch(device: Device, start: Double, visible: Boolean, display: () => Option[DisplayInfo] = () => None):
  import NetWatch.*

  /** 连接现在通不通（断开时发的对时会被丢掉，不算没回应） */
  private var up = false
  /** 本段统计从什么时候算起 */
  private var since = start
  private var rtts  = Vector.empty[Long]
  /** 发出还没回应的对时（发出时刻，也是 Ping 里带的 clientMs） */
  private var waiting = Vector.empty[Long]
  private var stalls  = 0
  private var longestStall = 0L

  /** 页面开始在后台的时刻（在前台为空） */
  private var hiddenSince: Option[Double] = Option.unless(visible)(start)
  /** 打开页面以来在后台的总时长（不含正在进行的这一段） */
  private var hiddenBefore = 0.0
  /** 本段开始时的后台总时长 */
  private var hiddenAtSince = 0.0
  /** 上一帧的时刻：在后台、刚回前台时为空（跨后台的间隔不算卡） */
  private var lastFrame: Option[Double] = None

  /** 最后收到服务端消息的时刻、当时的后台总时长；从那以后在前台最长卡住多久 */
  private var heardAt: Option[Heard] = None
  private var stallSinceHeard = 0L
  /** 断开了、等重连上补报的经过 */
  private var drop: Option[Drop] = None
  /** 这段在前台画的帧 */
  private val frames = FrameMeter()
  /** 下一份报告要带画面环境（连上后第一份：服务器重启后日志里也有） */
  private var displayDue = false

  // ---------------- 连接 ----------------

  def linkUp(now: Double): Option[SessionCmd] =
    up = true
    displayDue = true
    waiting = Vector.empty
    heard(now)
    val report = drop.map(d => d.report(math.round(now - d.at)))
    drop = None
    report.map(SessionCmd.Net(device, _))

  /** 发现连接断了（code 是关闭码，网络断时一般是 1006） */
  def linkDown(now: Double, code: Int): Unit =
    if up then
      up = false
      waiting = Vector.empty
      // 页面整个冻住时，冻住的这段要等下一帧才看得到，这里先按「上一帧到现在」算上
      val ongoing = lastFrame.fold(0L)(f => math.round(now - f)).max(0L)
      drop = heardAt.map { h =>
        Drop(
          at = now,
          silentMs = math.round(now - h.at),
          hiddenMs = math.round(hiddenTotal(now) - h.hidden),
          stallMs = math.max(stallSinceHeard, if ongoing > NetReport.StallMs then ongoing else 0L),
          hiddenAtDrop = hiddenSince.isDefined,
          code = code
        )
      }

  /** 收到服务端的一条消息 */
  def heard(now: Double): Unit =
    heardAt = Some(Heard(now, hiddenTotal(now)))
    stallSinceHeard = 0L

  def pinged(sent: Long): Unit = if up then waiting :+= sent

  def ponged(sent: Long, now: Double): Unit =
    if waiting.contains(sent) then
      waiting = waiting.filterNot(_ == sent)
      rtts :+= math.max(0L, math.round(now - sent))

  // ---------------- 页面 ----------------

  /** 画了一帧（requestAnimationFrame 的时刻），workMs 这帧脚本用了多久 */
  def frame(now: Double, workMs: Double = 0.0): Unit =
    if hiddenSince.isEmpty then
      lastFrame.foreach { prev =>
        val gap = math.round(now - prev)
        if gap > NetReport.StallMs then
          stalls += 1
          longestStall = math.max(longestStall, gap)
          stallSinceHeard = math.max(stallSinceHeard, gap)
      }
      frames.frame(workMs, lastFrame.map(now - _))
      lastFrame = Some(now)

  /** 页面切到前台 / 后台 */
  def visibility(visible: Boolean, now: Double): Unit =
    lastFrame = None
    (visible, hiddenSince) match
      case (true, Some(h)) =>
        hiddenBefore += now - h
        hiddenSince = None
      case (false, None) => hiddenSince = Some(now)
      case _             => ()

  // ---------------- 报告 ----------------

  /** 每分钟调一次：连着的话给出这一段的报告，并从现在起重新统计；断着不报（发不出去），接着攒 */
  def minute(now: Double): Option[SessionCmd] =
    Option.when(up) {
      val (late, fresh) = waiting.partition(now - _ >= NetReport.AnswerWithinMs)
      waiting = fresh
      val hidden = hiddenTotal(now)
      val report = NetReport.Minute(
        spanMs = math.round(now - since),
        rtt = RttStats.of(rtts),
        unanswered = late.size,
        stalls = stalls,
        longestStallMs = longestStall,
        hiddenMs = math.round(hidden - hiddenAtSince),
        frames = frames.take(now - since - (hidden - hiddenAtSince)),
        display = if displayDue then display() else None
      )
      displayDue = false
      since = now
      hiddenAtSince = hidden
      rtts = Vector.empty
      stalls = 0
      longestStall = 0L
      SessionCmd.Net(device, report)
    }

  private def hiddenTotal(now: Double): Double = hiddenBefore + hiddenSince.fold(0.0)(now - _)

object NetWatch:
  /** 每隔多久报一次 */
  val ReportEveryMs = 60_000

  private final case class Heard(at: Double, hidden: Double)

  private final case class Drop(at: Double, silentMs: Long, hiddenMs: Long, stallMs: Long, hiddenAtDrop: Boolean, code: Int):
    def report(outageMs: Long): NetReport = NetReport.Rejoined(silentMs, hiddenMs, stallMs, hiddenAtDrop, outageMs, code)
