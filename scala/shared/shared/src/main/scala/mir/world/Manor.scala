package mir.world

import mir.rules.ManorRules

/**
 * 卧龙山庄的人机布防（#1570，用户 12-02 定）：只在山庄那张图（manor.tsv 的 manorMap）起作用。
 * 照 manor-spots.tsv 每个站点放几组（一组的人是 manor-outfits.tsv 里这档写了的几个职业），交给 Bots.garrison 守着：
 * 警戒（BotAi.watch，#1591、#1593 三处共用）：站点范围里的人都打，自己或身边 manorHelpRange 格内的人机挨打就追打的人（追到范围 + 施法距离），出了就回来；不满血蓝就喝药，死了 manor-ranks.tsv 的「补齐分钟」后整组补齐。
 * 开图时放好；换表时对着表增删：认得出的组（名号 + 坐标 + 第几组）接着用（改了范围、叫帮手范围就跟着改），新加的马上刷，删掉的连人清走。
 * 停服不进快照，开服重新放（庄主的刷新计时也重来）。
 */
final class Manor(w: World):
  /** 开图（World 初始化最后）：是山庄就放好各组 */
  private[world] def open(): Unit = sync()

  /** 换了数值表：对着新表增删各组 */
  private[world] def retune(): Unit = sync()

  private def sync(): Unit =
    if ManorRules.isManor(w.mapDef) then
      val want = (for
        spot <- ManorRules.spots
        k    <- 0 until spot.groups
      yield s"${spot.rank}@${spot.at.x},${spot.at.y}#$k" -> spot).toMap
      val have = w.bots.garrisons
      have.keys.filterNot(want.contains).foreach(w.bots.disband)
      want.foreach { (tag, spot) =>
        if have.contains(tag) then w.bots.regarrison(tag, spot.at, Watch(spot.range, ManorRules.helpRange))
        else
          val jobs = ManorRules.jobs(spot.rank)
          val recruits = jobs.map { job => () =>
            for
              rk <- ManorRules.rank(spot.rank)
              o  <- ManorRules.outfit(spot.rank, job)
            yield Recruit(
              ManorRules.nameOf(rk, job, jobs.size), job, rk.level, o.on, ManorRules.supplies(job), rk.scalePct, Some(Gait(rk.walkMs, rk.runMs))
            )
          }
          w.bots.garrison(tag, recruits, Spoils.Manor(spot.rank), spot.at, Watch(spot.range, ManorRules.helpRange), () => ManorRules.rank(spot.rank).map(_.refillMs))
      }
