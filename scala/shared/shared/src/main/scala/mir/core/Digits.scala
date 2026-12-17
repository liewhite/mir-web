package mir.core

/** 数字写法（界面和服务端提示共用）。 */
object Digits:
  /** 千分位：1234567 → 「1,234,567」，负数带「-」 */
  def grouped(n: Long): String =
    val body = n.abs.toString.reverse.grouped(3).mkString(",").reverse
    if n < 0 then s"-$body" else body
