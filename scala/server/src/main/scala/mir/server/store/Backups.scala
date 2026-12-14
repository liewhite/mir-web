package mir.server.store

import java.nio.file.{Files, Path}
import java.time.{Instant, ZoneId}
import java.util.concurrent.{ExecutorService, Executors, Future, TimeUnit}
import scala.jdk.CollectionConverters.*
import scala.util.Using
import scala.util.control.NonFatal

/**
 * 数据库每天一份备份：DATA_DIR/backup/mir-<日期>.db，留最近 30 份。
 *
 * 游戏线程只判断「今天该备份了」并投给单独的备份线程，拷库和清旧备份都在那边跑（守护线程，停服不等）（#1952：原先同步跑，
 * 每天零点游戏一步卡约 0.6 秒，库越大越久）。备份失败记日志，隔 retryMs 再试（#1968：原先下次定时存档就再试，
 * 盘满等一直失败时每 30 秒整库重拷一遍）。
 */
final class Backups(db: Db, dir: Path, keep: Int = 30, zone: ZoneId = ZoneId.of("Asia/Shanghai"), retryMs: Long = Backups.RetryMs):
  /** 已备份好的那天（备份线程写、游戏线程读）。 */
  @volatile private var doneDay = ""
  /** 上次失败后，这个时刻（毫秒）之前不再试（备份线程写、游戏线程读）。 */
  @volatile private var retryAt = Long.MinValue
  /** 正在跑的那次（只有游戏线程碰）。 */
  private var running: Option[Future[?]] = None

  private val worker: ExecutorService = Executors.newSingleThreadExecutor { r =>
    val t = Thread(r, "mir-backup")
    t.setDaemon(true)
    t
  }

  /** 今天还没备份过、也没在备份，就投一次（游戏线程每次定时存档时调用，便宜、不等）。 */
  def daily(now: Long): Unit =
    val day = Instant.ofEpochMilli(now).atZone(zone).toLocalDate.toString
    if day != doneDay && now >= retryAt && running.forall(_.isDone) then
      running = Some(worker.submit((() => backup(day, now)): Runnable))

  /** 等正在跑的那次做完（测试用；停服不用等：备份先写 .part 再改名，半路停了不留坏文件）。 */
  private[server] def settle(timeoutMs: Long): Unit =
    running.foreach(_.get(timeoutMs, TimeUnit.MILLISECONDS))

  private def backup(day: String, now: Long): Unit =
    try
      Files.createDirectories(dir)
      val file = dir.resolve(s"mir-$day.db")
      if !Files.exists(file) then
        val t0 = System.nanoTime()
        db.backupTo(file)
        System.err.println(s"备份数据库：${file.getFileName}（${(System.nanoTime() - t0) / 1_000_000} 毫秒）")
      doneDay = day
      prune()
    catch
      case NonFatal(e) =>
        retryAt = now + retryMs
        System.err.println(s"备份数据库出错（${retryMs / 60_000} 分钟后再试）：$e")

  private def prune(): Unit =
    val all = Using.resource(Files.list(dir))(
      _.iterator().asScala.filter(_.getFileName.toString.matches("mir-\\d{4}-\\d{2}-\\d{2}\\.db")).toVector.sortBy(_.getFileName.toString)
    )
    all.dropRight(keep).foreach(Files.delete)
    // 上次停服时没拷完的半份（这时没有在拷的）
    Using.resource(Files.list(dir))(_.iterator().asScala.filter(_.getFileName.toString.matches("mir-.*\\.db\\.part")).toVector)
      .foreach(Files.deleteIfExists)

object Backups:
  /** 备份失败后隔多久再试 */
  val RetryMs: Long = 10 * 60_000L
