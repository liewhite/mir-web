package mir.rules

import mir.core.Millis

/**
 * 随身仓库（#1487，原版没有）：在包裹旁打开、哪儿都能存取，和仓库 NPC 那里是同一个仓库。
 * 刚打过架不能用：自己（或宝宝）打中别的玩家、自己挨了打（怪、玩家都算，绿毒自己掉血不算）之后
 * 等 calmMs（数值表 rates.tsv 的 pocketStorageCalmMs，数和谁哪天定的写在表里）才行，免得被人追杀时先把包裹存掉、躲开被杀的掉落。
 * 服务端拒绝和客户端提示都用这里。
 */
object PocketStorage:
  def calmMs: Long = mir.tuning.Tuning.current.rates(mir.tuning.GlobalRates.pocketStorageCalmMs)

  /** 上次打架在 brawlAt，此刻还要等多少毫秒；能用为空 */
  def waitMs(brawlAt: Option[Millis], now: Millis): Option[Long] =
    brawlAt.map(t => calmMs - (now - t)).filter(_ > 0)

  /** 不能用的原因（带剩几秒，向上取整）；能用为空 */
  def refusal(brawlAt: Option[Millis], now: Millis): Option[String] =
    waitMs(brawlAt, now).map(ms => s"刚打过架，${(ms + 999) / 1000} 秒后才能用随身仓库")
