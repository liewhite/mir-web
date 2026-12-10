package mir.client.net

import mir.protocol.{FrameStats, NetReport}

import scala.collection.mutable.ArrayBuffer

/**
 * 攒一段时间里在前台画的帧（#1905）：每帧耗时和相邻两帧的间隔，报告时算成帧率、耗时分布、掉帧次数和估计的刷新率。
 * 「电脑配置高还卡」时看是画不动（耗时长、帧率低）、浏览器没开硬件加速，还是主线程被别的东西占了（耗时短但掉帧多）。
 * 只管数，不管前后台：跨后台的间隔由调用方（NetWatch）不传进来。
 */
final class FrameMeter:
  private val work = ArrayBuffer.empty[Double]
  private val gaps = ArrayBuffer.empty[Double]

  /** 画了一帧：workMs 这帧脚本用了多久；gapMs 和上一帧隔了多久（前一帧在后台或刚开始时没有） */
  def frame(workMs: Double, gapMs: Option[Double]): Unit =
    work += workMs.max(0.0)
    gapMs.foreach(g => gaps += g)

  /** 这段的统计，并清空重新攒；visibleMs 这段里在前台的时长（算帧率）。一帧都没画为空 */
  def take(visibleMs: Double): Option[FrameStats] =
    val stats = Option.when(work.nonEmpty) {
      val w = work.toVector.sorted
      val g = gaps.toVector.sorted
      FrameStats(
        count = w.size,
        fps = tenth(if visibleMs > 0 then w.size * 1000.0 / visibleMs else 0.0),
        workP50Ms = tenth(FrameMeter.rank(w, 0.5)),
        workP90Ms = tenth(FrameMeter.rank(w, 0.9)),
        workMaxMs = tenth(w.last),
        hitches = g.count(_ > NetReport.HitchMs),
        refreshHz = if g.isEmpty then 0 else math.round(1000.0 / FrameMeter.rank(g, 0.1).max(1.0)).toInt
      )
    }
    work.clear()
    gaps.clear()
    stats

  private def tenth(x: Double): Double = math.round(x * 10) / 10.0

object FrameMeter:
  /** 排好序的一组数里排第 ⌈p×个数⌉ 的那个（同 RttStats.of，不插值） */
  def rank(sorted: Vector[Double], p: Double): Double =
    sorted(math.min(sorted.size - 1, math.ceil(p * sorted.size).toInt - 1).max(0))
