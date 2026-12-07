package mir.core

/** 以分钟计的时长（表里写分钟）：换算成毫秒、写成给人看的话（#1744 雇佣兵可选时长）。 */
object Minutes:
  val Ms: Long        = 60_000L
  val PerHour: Long   = 60L
  private val PerDay  = 24 * PerHour
  private val PerWeek = 7 * PerDay

  def ms(minutes: Long): Long = minutes * Ms

  /** 「1周」「2天」「6小时」「90分钟」：整周、整天、整小时按大的单位写，其余写分钟 */
  def text(minutes: Long): String =
    if minutes > 0 && minutes % PerWeek == 0 then s"${minutes / PerWeek}周"
    else if minutes > 0 && minutes % PerDay == 0 then s"${minutes / PerDay}天"
    else if minutes > 0 && minutes % PerHour == 0 then s"${minutes / PerHour}小时"
    else s"${minutes}分钟"
