package mir.server.game

/**
 * 游戏一步耗时的分布（#1869）：每 `windowMs` 记一行，看服务器忙不忙、卡顿是偶发还是成片。
 * 主循环每 StepMs（50 毫秒）一步，一步超过它，这一步之后的怪和人就晚了（玩家看到停顿、瞬移）；SlowSteps 只记超过 500 毫秒的大卡，
 * 这里把每一步都算进分位数：中位、九成、99%、最长，超过一步时长的步数，和游戏线程忙的时间占比。
 * 行首「游戏步耗时」由 server-health.sh 按正则解析，改写法要跟着改那边（DiagnosticsSpec 里有例句）。只在游戏线程里用。
 */
final class StepTimes(stepMs: Long, windowMs: Long = 60_000):
  private val took    = scala.collection.mutable.ArrayBuffer.empty[Long]
  private var startAt = Option.empty[Long]

  /** 这一步用了 tookMs（结束时刻 nowMs）；满一个统计窗口就给出那一行并重新开始。 */
  def observe(tookMs: Long, nowMs: Long, online: => Int): Option[String] =
    val start = startAt.getOrElse { startAt = Some(nowMs - tookMs); nowMs - tookMs }
    took += tookMs
    val span = nowMs - start
    if span < windowMs then None
    else
      val line = StepTimes.line(took.toVector, span, stepMs, online)
      took.clear()
      startAt = Some(nowMs)
      Some(line)

object StepTimes:
  /** 一个窗口的那一行：steps 各步耗时（毫秒），spanMs 窗口实际长度 */
  def line(steps: Vector[Long], spanMs: Long, stepMs: Long, online: Int): String =
    val sorted = steps.sorted
    def pct(p: Int): Long = sorted(math.min(sorted.size - 1, (sorted.size * p) / 100))
    val over = steps.count(_ > stepMs)
    val busy = if spanMs > 0 then steps.sum * 100 / spanMs else 0
    s"游戏步耗时（近 ${spanMs / 1000} 秒）：${steps.size} 步，中位 ${pct(50)}、九成 ${pct(90)}、99% ${pct(99)}、最长 ${sorted.last} 毫秒；" +
      s"超过 $stepMs 毫秒 $over 步；游戏线程忙 $busy%（在线 $online 人）"
