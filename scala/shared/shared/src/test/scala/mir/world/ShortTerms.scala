package mir.world

import mir.data.Catalog
import mir.tuning.{BotHireTable, Builtin, Tables}

/**
 * 测试用：把人机雇佣表 bot-hire.tsv（#1743 前是 hire.tsv、bounty.tsv 两张）每档的「分钟」都改成 minutes（#1733）。
 * 到期、下线停表这类用例逐 50 毫秒推进世界，按表里的一小时、半小时跑要几万步，Node 上一个用例一分多钟；
 * 时长配短后断言不变（都按 termMs 算），步数少两个数量级。
 */
object ShortTerms:
  def apply(minutes: Int, catalog: Catalog): Tables =
    val file  = BotHireTable.File
    val f     = Builtin.files
    val lines = f(file).split("\n", -1)
    // 按表头找「分钟」那一列（#1737：原来写死第 3 列，表里挪了列就改错格子）
    val col = lines.find(l => !l.startsWith("#") && l.nonEmpty).map(_.split("\t", -1).indexOf(BotHireTable.TermCol))
      .filter(_ >= 0).getOrElse(throw new AssertionError(s"$file 表头里没有「${BotHireTable.TermCol}」"))
    val text = lines.map { line =>
      val cs = line.split("\t", -1)
      if line.startsWith("#") || cs.length <= col || cs(col).toIntOption.isEmpty then line
      else cs.updated(col, minutes.toString).mkString("\t")
    }.mkString("\n")
    Tables.load(f.updated(file, text), catalog).fold(e => throw new AssertionError(e.mkString("；")), identity)
