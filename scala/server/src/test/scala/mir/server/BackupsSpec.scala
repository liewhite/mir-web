package mir.server

import mir.server.store.{Backups, Db}
import zio.test.*

import java.nio.file.{Files, Path}
import java.time.{LocalDate, ZoneId}
import scala.jdk.CollectionConverters.*
import scala.util.Using

/** 每日备份（#1952）：在备份线程里拷，不占数据库那把锁，游戏线程不等。 */
object BackupsSpec extends ZIOSpecDefault:
  private val zone = ZoneId.of("Asia/Shanghai")
  private def at(day: String): Long = LocalDate.parse(day).atStartOfDay(zone).toInstant.toEpochMilli

  private def fresh(): (Db, Path) =
    val dir = Files.createTempDirectory("mir-backup-test")
    val db  = Db.open(dir.resolve("mir.db"))
    db.run(Db.update(_, "INSERT INTO counters(name, next) VALUES('probe', 42)")): Unit
    (db, dir.resolve("backup"))

  private def names(dir: Path): List[String] =
    Using.resource(Files.list(dir))(_.iterator().asScala.map(_.getFileName.toString).toList.sorted)

  def spec = suite("每日备份")(
    test("拷库不用数据库那把锁：别处占着锁时也拷得完，拷出来的是完整的库") {
      val (db, dir) = fresh()
      val b         = Backups(db, dir)
      // 原先在锁里拷：这里占着锁等它，就会等满超时
      db.run(_ => { b.daily(at("2026-12-14")); b.settle(10_000) })
      val copy  = Db.open(dir.resolve("mir-2026-12-14.db"))
      val probe = copy.run(Db.query(_, "SELECT next FROM counters WHERE name = 'probe'")(_.getLong(1)))
      copy.close(); db.close()
      assertTrue(probe == List(42L), names(dir) == List("mir-2026-12-14.db"))
    },
    test("一天一份；只留最近 keep 份；没拷完的半份清掉") {
      val (db, dir) = fresh()
      val b         = Backups(db, dir, keep = 2)
      Files.createDirectories(dir)
      Files.writeString(dir.resolve("mir-2026-12-01.db.part"), "坏的"): Unit
      List("2026-12-12", "2026-12-12", "2026-12-13", "2026-12-14").foreach { d => b.daily(at(d)); b.settle(10_000) }
      db.close()
      assertTrue(names(dir) == List("mir-2026-12-13.db", "mir-2026-12-14.db"))
    },
    test("拷失败记日志、不抛到游戏线程，隔 RetryMs 再试（#1968：不每次存档都整库重拷）") {
      val (db, dir) = fresh()
      Files.createDirectories(dir.getParent)
      Files.writeString(dir, "占着备份目录名的文件"): Unit // 建不了目录 → 失败
      val b  = Backups(db, dir)
      val t0 = at("2026-12-14")
      b.daily(t0); b.settle(10_000)
      Files.delete(dir)
      b.daily(t0 + Backups.RetryMs - 1); b.settle(10_000)
      val tooSoon = Files.exists(dir)
      b.daily(t0 + Backups.RetryMs); b.settle(10_000)
      db.close()
      assertTrue(!tooSoon, names(dir) == List("mir-2026-12-14.db"))
    }
  )
