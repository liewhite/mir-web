package mir.server.rank

import mir.server.store.{BossKills, Characters}
import zio.*
import zio.json.*

import java.util.concurrent.atomic.AtomicReference

/**
 * 排行榜的缓存（#1555）：每 RefreshEvery 现算一次（查库、排好、编成 JSON），接口 `GET api/rank` 只回这份现成的字，
 * 刷页面不碰数据库、不吃任何参数。开服后第一次算完之前 `current` 为空（接口回 503「正在统计」）。
 */
final class RankBoard(chars: Characters, kills: BossKills, online: () => Int, clock: () => Long = () => java.lang.System.currentTimeMillis()):
  private val cached = AtomicReference(Option.empty[String])

  def current: Option[String] = cached.get

  /** 现算一次并换上（阻塞：查库） */
  def refresh(): Unit =
    val now     = clock()
    val all     = chars.all().map(c => Ranking.Standing.of(c.data))
    val tallies = kills.tally(now - Ranking.BossDays * 86_400_000L)
    val bosses  = mir.rules.Rates.bosses
    cached.set(Some(Ranking.compute(all, tallies, bosses.contains, online(), now).toJson))

  /** 开服时起：马上算一次，之后每 RefreshEvery 一次；算出错只记日志，接着用上一份。 */
  def run: URIO[Scope, Unit] =
    ZIO.attemptBlocking(refresh())
      .catchAllCause(c => ZIO.logErrorCause("排行榜统计出错（接着用上一份）", c))
      .repeat(Schedule.spaced(RankBoard.RefreshEvery))
      .forkScoped
      .unit

object RankBoard:
  /** 多久重算一次（用户 12-02 定 60 秒） */
  val RefreshEvery: Duration = 60.seconds
