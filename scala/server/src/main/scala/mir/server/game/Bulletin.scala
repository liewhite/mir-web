package mir.server.game

import mir.core.Millis

/**
 * 定时全服公告（#1244 起，#1504 改）：每 `everyMs`（默认 5 分钟）发一行声明 `Bulletin.Text` 到所有连接的聊天框
 * （和管理入口的公告同一种〖公告〗行）。游戏里没人在线的那一轮不发。只在游戏线程里用。
 * 11-30 用户定去掉注册/在线人数，只发声明。
 */
final class Bulletin(start: Millis, everyMs: Long = Bulletin.DefaultEveryMs):
  private var lastAt = start

  /** 到点且有人在线就给出这一轮的公告；到点没人也算过了这一轮（下一轮再看）。 */
  def due(now: Millis, online: Int): Option[String] =
    if now - lastAt < everyMs then None
    else
      lastAt = now
      Option.when(online > 0)(Bulletin.Text)

object Bulletin:
  val DefaultEveryMs: Long = 5 * 60_000L

  /** 公告内容（用户 11-30 #1504 定） */
  val Text = "仅供交流学习，不运营不盈利。"
