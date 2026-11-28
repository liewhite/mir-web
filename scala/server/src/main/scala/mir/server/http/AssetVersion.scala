package mir.server.http

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{FileVisitOption, FileVisitResult, Files, Path, SimpleFileVisitor}
import java.nio.file.attribute.BasicFileAttributes
import java.security.MessageDigest

/**
 * 素材版本（#1391）：页面开头问一次 `assets/version.json`，之后每个素材地址都带 `?v=<版本>`。
 * 地址里的版本和服务端当前的一致，就让浏览器长期缓存、不再回来问（immutable）；素材一变版本就变，地址跟着变，旧缓存自然不用了。
 *
 * 版本由服务端开服时对素材目录现算（每个文件的相对路径、大小、修改时刻一起摘要），不靠管线脚本记得改 version.json：
 * 素材任何一个文件变了（哪怕是手动换的），重启后版本就不同，不会有玩家一年都拿着旧图。
 * 部署先同步素材再重启，所以「素材已换、服务还没重启」那几十秒里新文件会按旧版本发出去；
 * 这段时间只有已经开着的页面在取图，缓存下来的是新图，不会出错。
 */
object AssetVersion:
  /** 对 dir 下全部文件算版本（12 位十六进制）。线上约 6 万个文件，只读目录不读内容，零点几秒。 */
  def of(dir: Path): String =
    val md = MessageDigest.getInstance("SHA-256")
    val files = Vector.newBuilder[String]
    // 顺着软链走：worktree 里的素材目录本身就是软链，不跟的话一个文件也看不到；每个文件只 stat 一次
    Files.walkFileTree(dir, java.util.EnumSet.of(FileVisitOption.FOLLOW_LINKS), Int.MaxValue,
      new SimpleFileVisitor[Path]:
        override def visitFile(p: Path, a: BasicFileAttributes): FileVisitResult =
          if a.isRegularFile then
            files += s"${dir.relativize(p).toString.replace('\\', '/')}\u0000${a.size}\u0000${a.lastModifiedTime.toMillis}\n"
          FileVisitResult.CONTINUE
    ): Unit
    val lines = files.result().sorted
    if lines.isEmpty then throw IllegalStateException(s"素材目录 $dir 里一个文件也没有")
    lines.foreach(l => md.update(l.getBytes(UTF_8)))
    md.digest().take(6).map(b => f"${b & 0xff}%02x").mkString

  /** 地址里带的版本对得上：浏览器存一年、期间不回来问。 */
  val Immutable = "private, max-age=31536000, immutable"

  /** 不带版本或版本过时（版本更新前打开的页面）：可以缓存，但每次用前拿 ETag 问一下。 */
  val Revalidate = "private, no-cache"
