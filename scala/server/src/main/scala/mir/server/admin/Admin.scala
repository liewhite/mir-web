package mir.server.admin

import zio.json.*

/**
 * 管理指令（#1243）：从游戏进程外、只在服务器本机发（`mir176ctl` → AdminSocket 的 unix socket），不经网页和 WebSocket，
 * 所以注册玩家碰不到。经 GameServer.admin 执行（公告、boss 在游戏线程上；换表的解码在调用方线程，见 ReloadTables），回一个 AdminReply。
 * 以后加管理功能（踢人、查在线）在这里加分支。
 */
enum AdminCmd:
  /** 全服公告：发到所有连接的聊天框 */
  case Announce(text: String)
  /** 列出各 boss 刷怪点现在活着还是几点刷（#1277） */
  case Bosses()
  /**
   * 不重启换数值表（#1452）：命令行读好目录里的 *.tsv（文件名 → 原文）带过来，整份校验过了才换上，不过就照旧。
   * 解码和对游戏数据的校验在管理连接的线程上做，在场状态有关的检查和换引用交给游戏线程（#1942）；换上后新表每隔一会儿推给
   * 一个连接（GameServer.pushTables），不是一次发给全部。
   * 带原文而不是目录：游戏线程晚了才执行时，换上的仍是命令行当时读到的那份（审查发现的竞态）。source 只用来写日志。
   */
  case ReloadTables(source: String, files: Map[String, String])

object AdminCmd:
  given JsonCodec[AdminCmd] = DeriveJsonCodec.gen

  /** 公告最长多少字（聊天框一行约 30 字，折几行还看得过来） */
  val MaxAnnounce = 200

  /** 命令行给的公告内容：去掉首尾空白，空的、太长的不发。 */
  def announce(text: String): Either[String, AdminCmd] =
    val t = text.trim
    if t.isEmpty then Left("公告内容是空的")
    else if t.length > MaxAnnounce then Left(s"公告最长 $MaxAnnounce 字，现在 ${t.length} 字")
    else Right(Announce(t))

/** 管理指令的结果：给命令行打印的一句话。 */
enum AdminReply:
  case Done(text: String)
  case Failed(reason: String)

object AdminReply:
  given JsonCodec[AdminReply] = DeriveJsonCodec.gen
