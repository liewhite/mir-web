package mir.client.net

/**
 * 收到看不懂的服务端消息（帧在路上坏了、被截断，#1393）后断开重连的次数额度。
 * 丢掉的可能是包裹、属性这类状态，只丢不补界面会一直和服务端对不上；重连后服务端重发完整状态。
 * 同一原因反复出现（页面和服务端版本对不上、某条消息编解码有 bug）时重连也治不好，
 * 所以 Window 内最多重连 MaxInWindow 次，额度用完只上报、丢掉这条，不再断开。
 *
 * spentAt：最近几次因此重连的本地时刻（毫秒）。
 */
final case class Resync(spentAt: Vector[Double]):
  /** 现在（now）再坏一条：还有额度就返回扣过额度的新状态，该断开重连；没额度返回 None，只丢掉这条 */
  def take(now: Double): Option[Resync] =
    val live = spentAt.filter(now - _ < Resync.WindowMs)
    Option.when(live.size < Resync.MaxInWindow)(Resync(live :+ now))

object Resync:
  val WindowMs    = 5 * 60_000
  val MaxInWindow = 3
  val fresh: Resync = Resync(Vector.empty)
  /** 客户端主动断开时带的关闭码（4000–4999 是应用自定义段），服务端只当普通断开 */
  val CloseCode = 4000
