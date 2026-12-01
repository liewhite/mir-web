package mir.tuning

import zio.json.*

/**
 * 发给页面的数值表差量（#1529，用户 12-01 定「改哪个表就拉哪个表」）：只带改了的那几张表的原文（文件名 → TSV），
 * 页面按表名并到底子上，再整份解码换上（Tables.patched）。底子是哪份写在分支上：
 *  - OverBuiltin：以页面编进去的内置那份为底，只带和内置不同的表（空 = 服务端用的就是内置那份）。选人、进游戏前每个连接发一次，
 *    重连的页面手上可能是上次连接收过的表，以内置为底就不用管它手上是什么。
 *  - OverCurrent：以页面现在用的为底，只带这次不重启换表改了的表。只发给已经收过 OverBuiltin 的连接（同一条连接消息按顺序到，底子和服务端换表前的一致）。
 * 一份表的文件名是固定的一套（Tables.FileNames），所以只有「换了内容」，没有「删掉某张」。
 */
enum TablePatch:
  case OverBuiltin(files: Map[String, String])
  case OverCurrent(files: Map[String, String])

  /** 带的那几张表 */
  def files: Map[String, String]

  /** 并上之后的整份原文 */
  def applyTo(builtin: Map[String, String], current: Map[String, String]): Map[String, String] = this match
    case OverBuiltin(f) => builtin ++ f
    case OverCurrent(f) => current ++ f

object TablePatch:
  given JsonCodec[TablePatch] = DeriveJsonCodec.gen

  /** to 相对 from 换了内容（或 from 没有）的表 */
  def changed(from: Map[String, String], to: Map[String, String]): Map[String, String] =
    to.filter((f, text) => !from.get(f).contains(text))

  /** 选人、进游戏前发的：和内置不同的那几张 */
  def onEnter(t: Tables): TablePatch = OverBuiltin(changed(Tables.builtin.files, t.files))

  /** 换表后发的：这次改了的那几张 */
  def onReload(before: Tables, after: Tables): TablePatch = OverCurrent(changed(before.files, after.files))
