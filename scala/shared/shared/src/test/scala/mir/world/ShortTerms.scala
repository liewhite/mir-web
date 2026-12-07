package mir.world

import mir.data.Catalog
import mir.tuning.{Builtin, Tables}

/**
 * 测试用：把雇佣表、悬赏表（hire.tsv、bounty.tsv 这类 BotTermsSheet 写法的表）每档的「分钟」都改成 minutes（#1733）。
 * 到期、下线停表这类用例逐 50 毫秒推进世界，按表里的一小时、半小时跑要几万步，Node 上一个用例一分多钟；
 * 时长配短后断言不变（都按 termMs 算），步数少两个数量级。
 */
object ShortTerms:
  def apply(file: String, minutes: Int, catalog: Catalog): Tables =
    val f   = Builtin.files
    val col = 2 // 档位、价钱、分钟……
    val text = f(file).split("\n", -1).map { line =>
      val cs = line.split("\t", -1)
      if line.startsWith("#") || cs.length <= col || cs(col).toIntOption.isEmpty then line
      else cs.updated(col, minutes.toString).mkString("\t")
    }.mkString("\n")
    Tables.load(f.updated(file, text), catalog).fold(e => throw new AssertionError(e.mkString("；")), identity)
