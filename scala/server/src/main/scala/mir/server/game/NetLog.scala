package mir.server.game

import mir.protocol.{CloseCode, Device, NetReport}

/**
 * 页面报来的网络和页面状况写成一行日志（#1401）：分清卡是网络还是设备。
 * 行首「网络统计」「断线经过」「上线」和各数字的写法 deploy/jvm/netstats.py 按正则解析，改这里要跟着改那边（GameServerSpec 里有例句）。
 */
object NetLog:
  /**
   * 「上线」那行（#1418 起带来源 IP）：netstats.py 拿 IP 查运营商，网络事件时看受影响的人是不是同一家线路。
   * IP 只进服务器日志，不发给任何玩家。末尾「在线 N 人」部署前看人数、巡检都按它找，别挪。
   */
  def joined(name: String, account: String, device: Option[Device], remote: String, online: Int): String =
    val dev  = device.fold("")(d => s"，${d.label}")
    val from = if remote.isEmpty then "" else s"，来自 $remote"
    s"上线 $name（$account）$dev$from，在线 $online 人"

  /** 断线多半是哪种原因 */
  enum Cause(val label: String):
    case Restart    extends Cause("服务器重启")
    case Resync     extends Cause("页面重新同步")
    case Background extends Cause("切到后台")
    case Frozen     extends Cause("页面卡住")
    case Network    extends Cause("网络")

  /** 断前没消息的这段里在后台超过这么久，算切后台 */
  private val BackgroundMs = 1_000L
  /** 断前没消息的这段里页面在前台卡住超过这么久，算页面卡住 */
  private val FrozenMs = 5_000L

  def cause(r: NetReport.Rejoined): Cause =
    if r.closeCode == CloseCode.Restarting then Cause.Restart
    else if r.closeCode == CloseCode.Resync then Cause.Resync
    else if r.hiddenMs >= BackgroundMs || r.hiddenAtDrop then Cause.Background
    else if r.stallMs >= FrozenMs then Cause.Frozen
    else Cause.Network

  /** who：账号；playing：这个连接正在玩的角色（进图后才有） */
  def line(account: String, playing: Option[String], device: Device, report: NetReport): String =
    val who = playing.fold(account)(n => s"$n（$account）")
    report match
      case NetReport.Minute(spanMs, rtt, unanswered, stalls, longestStallMs, hiddenMs) =>
        val trip = rtt.fold("往返 无样本")(r => s"往返 中位 ${r.p50} 毫秒、九成 ${r.p90}、最慢 ${r.max}（${r.count} 次）")
        s"网络统计 $who：${device.label}，$trip，没回应 $unanswered 次；卡住 $stalls 次、最长 ${sec(longestStallMs)}；后台 ${sec(hiddenMs)}；统计 ${sec(spanMs)}"
      case r: NetReport.Rejoined =>
        val where = if r.hiddenAtDrop then "后台" else "前台"
        s"断线经过 $who：${device.label}，断前 ${sec(r.silentMs)}没收到消息（其间后台 ${sec(r.hiddenMs)}、最长卡住 ${sec(r.stallMs)}），" +
          s"发现断开时在$where，断开 ${sec(r.outageMs)}后连上，关闭码 ${r.closeCode}，判断：${cause(r).label}"

  /** 毫秒写成秒，一位小数 */
  private def sec(ms: Long): String = String.format(java.util.Locale.ROOT, "%.1f 秒", ms / 1000.0)
