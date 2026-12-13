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
 * 每天零点游戏一步卡约 0.6 秒，库越大越久）。备份失败记日志，下次定时存档时再试。
 */
final class Backups(db: Db, dir: Path, keep: Int = 30, zone: ZoneId = ZoneId.of("Asia/Shanghai")):
  /** 已备份好的那天（备份线程写、游戏线程读）。 */
  @volatile private var doneDay = ""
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
    if day != doneDay && running.forall(_.isDone) then
      running = Some(worker.submit((() => backup(day)): Runnable))

  /** 等正在跑的那次做完（测试用；停服不用等：备份先写 .part 再改名，半路停了不留坏文件）。 */
  private[server] def settle(timeoutMs: Long): Unit =
    running.foreach(_.get(timeoutMs, TimeUnit.MILLISECONDS))

  private def backup(day: String): Unit =
    try
      Files.createDirectories(dir)
      val file = dir.resolve(s"mir-$day.db")
      if !Files.exists(file) then
        val t0 = System.nanoTime()
        db.backupTo(file)
        System.err.println(s"备份数据库：${file.getFileName}（${(System.nanoTime() - t0) / 1_000_000} 毫秒）")
      doneDay = day
      prune()
    catch case NonFatal(e) => System.err.println(s"备份数据库出错（下次存档时再试）：$e")

  private def prune(): Unit =
    val all = Using.resource(Files.list(dir))(
      _.iterator().asScala.filter(_.getFileName.toString.matches("mir-\\d{4}-\\d{2}-\\d{2}\\.db")).toVector.sortBy(_.getFileName.toString)
    )
    all.dropRight(keep).foreach(Files.delete)
    // 上次停服时没拷完的半份（这时没有在拷的）
    Using.resource(Files.list(dir))(_.iterator().asScala.filter(_.getFileName.toString.matches("mir-.*\\.db\\.part")).toVector)
      .foreach(Files.deleteIfExists)
