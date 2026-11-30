package mir.server.game

import mir.data.Catalog
import mir.tuning.{Tables, Tuning}

import java.nio.charset.CodingErrorAction
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*
import scala.util.Using
import scala.util.control.NonFatal

/**
 * 从目录读本服数值表（#1452）：目录下的 *.tsv（UTF-8），整份解码、对游戏数据校验（mir.tuning.Tables.load）。
 * 开服时读一次（startup）；不重启换表时由 GameServer 执行管理指令 ReloadTables 时读。
 */
object TableFiles:
  /** 目录下全部 .tsv 的原文（文件名 → 内容）；目录不在、读不了、不是 UTF-8 都算错。 */
  def read(dir: Path): Either[List[String], Map[String, String]] =
    if !Files.isDirectory(dir) then Left(List(s"没有目录 $dir"))
    else
      try
        val files = Using.resource(Files.list(dir))(_.iterator.asScala.toList).filter(p => p.getFileName.toString.endsWith(".tsv") && Files.isRegularFile(p))
        val read  = files.map(p => p.getFileName.toString -> scala.util.Try(utf8(p)).toEither.left.map(e => s"读 ${p.getFileName} 出错（要是 UTF-8）：$e"))
        val errs  = read.collect { case (_, Left(e)) => e }
        if errs.nonEmpty then Left(errs) else Right(read.collect { case (n, Right(t)) => n -> t }.toMap)
      catch case NonFatal(e) => Left(List(s"读 $dir 出错：$e"))

  /** 严格按 UTF-8 解（写错编码的表直接报错，不出乱码的技能名） */
  private def utf8(p: Path): String =
    UTF_8.newDecoder().onMalformedInput(CodingErrorAction.REPORT).onUnmappableCharacter(CodingErrorAction.REPORT)
      .decode(java.nio.ByteBuffer.wrap(Files.readAllBytes(p))).toString

  def load(dir: Path, catalog: Catalog): Either[List[String], Tables] = read(dir).flatMap(Tables.load(_, catalog))

  /**
   * 开服：目录在就用它（坏了用编译进程序的那份，不让一张表挡住开服）；不在就用编译进程序的。
   * 返回给日志的一句话：Left 要打警告（热换过的表被弃用、内置表和游戏数据对不上），Right 是正常情况。
   */
  def startup(dir: Option[Path], catalog: Catalog): Either[String, String] =
    val builtinErrs = Tables.check(Tables.builtin, catalog)
    val builtinNote = if builtinErrs.isEmpty then "" else s"（注意：内置表和游戏数据对不上：${builtinErrs.mkString("；")}）"
    def ok(text: String): Either[String, String] = if builtinErrs.isEmpty then Right(text) else Left(text)
    dir.filter(Files.isDirectory(_)) match
      case None => ok(s"数值表：用内置的$builtinNote")
      case Some(d) =>
        load(d, catalog) match
          case Right(t) =>
            Tuning.install(t)
            ok(s"数值表：用 $d$builtinNote")
          case Left(errs) => Left(s"数值表：$d 不能用，改用内置的$builtinNote：${errs.mkString("；")}")
