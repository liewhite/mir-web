package mir.server.http

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{FileVisitOption, FileVisitResult, Files, Path, SimpleFileVisitor}
import java.nio.file.attribute.BasicFileAttributes
import java.security.MessageDigest

/**
 * 素材版本：页面开头问一次 `assets/version.json`，之后每个素材地址都带 `?v=<它所在目录的版本>`。
 * 地址里的版本和服务端当前的一致，就让浏览器长期缓存、不再回来问（immutable）；目录里任一文件一变，这个目录的版本就变，
 * 地址跟着变，旧缓存自然不用了（#1391）。
 *
 * 版本按文件所在目录分别算（#1420）：`data`、`sound`、`map`、`ground/<图>`、`img/<库>` 各一个。只改 game.json 的部署只让
 * game.json 重下，图、地图、音效的地址不变、继续用缓存；之前全素材一个版本，改一次数据所有玩家要把图重下一遍。
 *
 * 版本由服务端开服时对素材目录现算（每个文件的文件名、大小、修改时刻一起摘要），不靠管线脚本记得改 version.json：
 * 任何一个文件变了（哪怕是手动换的），重启后它所在目录的版本就不同。部署用 rsync -a 同步素材，没变的文件修改时刻不变。
 * 反过来，内容没变、只是修改时刻变了也会让整个目录作废，所以管线只在内容变了时才写文件（tools/outfile.py），
 * deploy.sh 同步前用 asset-diff.sh 列出版本会变的目录、超过上限停下（#1595：一次管线重跑改了 3894 个文件的修改时刻，全服重下约 230MB）。
 * 部署先同步素材再重启，所以「素材已换、服务还没重启」那几十秒里新文件会按旧版本发出去；
 * 这段时间只有已经开着的页面在取图，缓存下来的是新图，不会出错。
 *
 * @param dirs 素材目录下的相对目录（`/` 分隔，根上的文件是 ""）→ 版本（12 位十六进制）
 */
final case class AssetVersion(dirs: Map[String, String]):
  /** 素材相对路径（按段）所在目录的版本；没有这个目录（素材里没有的文件）为 None。 */
  def of(rel: Seq[String]): Option[String] = dirs.get(rel.dropRight(1).mkString("/"))

  /**
   * `assets/version.json` 的正文：各目录版本，加上服务端本构建的提交 build。build 给还没连 WebSocket 的页面用（#1517）：
   * 部署前打开、部署后才登录的旧页面读到新版游戏数据解不开时，凭它判断是页面旧了、自动刷新。
   */
  def json(build: String): String =
    import zio.json.*
    AssetVersion.Body(build, dirs).toJson

object AssetVersion:
  private final case class Body(build: String, dirs: Map[String, String])
  private given zio.json.JsonEncoder[Body] = zio.json.DeriveJsonEncoder.gen

  /** 对 dir 下全部文件按所在目录算版本。线上约 6 万个文件、约 300 个目录，只读目录不读内容，零点几秒。 */
  def of(dir: Path): AssetVersion =
    val files = Vector.newBuilder[(String, String)]
    // 顺着软链走：worktree 里的素材目录本身就是软链，不跟的话一个文件也看不到；每个文件只 stat 一次
    Files.walkFileTree(dir, java.util.EnumSet.of(FileVisitOption.FOLLOW_LINKS), Int.MaxValue,
      new SimpleFileVisitor[Path]:
        override def visitFile(p: Path, a: BasicFileAttributes): FileVisitResult =
          if a.isRegularFile then
            val rel    = dir.relativize(p).toString.replace('\\', '/')
            val parent = rel.lastIndexOf('/') match
              case -1 => ""
              case i  => rel.substring(0, i)
            files += parent -> s"${p.getFileName}\u0000${a.size}\u0000${a.lastModifiedTime.toMillis}\n"
          FileVisitResult.CONTINUE
    ): Unit
    val byDir = files.result().groupMap(_._1)(_._2)
    if byDir.isEmpty then throw IllegalStateException(s"素材目录 $dir 里一个文件也没有")
    AssetVersion(byDir.view.mapValues(digest).toMap)

  private def digest(lines: Vector[String]): String =
    val md = MessageDigest.getInstance("SHA-256")
    lines.sorted.foreach(l => md.update(l.getBytes(UTF_8)))
    md.digest().take(6).map(b => f"${b & 0xff}%02x").mkString

  /** 地址里带的版本对得上：浏览器存一年、期间不回来问。 */
  val Immutable = "private, max-age=31536000, immutable"

  /** 不带版本或版本过时（版本更新前打开的页面）：可以缓存，但每次用前拿 ETag 问一下。 */
  val Revalidate = "private, no-cache"
