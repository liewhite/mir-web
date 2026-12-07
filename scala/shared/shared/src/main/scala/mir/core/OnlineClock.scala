package mir.core

/**
 * 只算在线时间的倒计时（#1738：雇佣兵的契约 #1712 和悬赏 #1723 共用一种算法；原来雇佣兵记绝对到期时刻、悬赏记剩多久再累计扣，两种写法）。
 * leftMs 是上次结算时还剩多久；since 是从几时起在走，None = 停着（人不在线、在不计时的地方）。
 * 停表、开表时先把走过的时间扣掉（left）再记新的起点：雇佣兵存档、换图时变成剩多久（Hireling），悬赏在 BountyBoard.settle。
 */
final case class OnlineClock(leftMs: Long, since: Option[Millis]):
  /** 此刻还剩多久（走着的扣掉从 since 到 now；可为负 = 已过期） */
  def left(now: Millis): Long = since.fold(leftMs)(s => leftMs - (now - s))

  /** 走着、而且到时间了（停着的不会到时间） */
  def over(now: Millis): Boolean = since.isDefined && left(now) <= 0

  /** 走着时几点到时间；停着为空 */
  def endsAt: Option[Millis] = since.map(_ + leftMs)

object OnlineClock:
  /** 从 now 起走、还剩 leftMs */
  def running(leftMs: Long, now: Millis): OnlineClock = OnlineClock(leftMs, Some(now))
