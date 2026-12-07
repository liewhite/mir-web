package mir.world

import mir.rules.BotSquads
import mir.tuning.{BotParams, BotSpot, BotSpotTable, SpotBeat, Tuning}

/**
 * 本图的人机站点（#1570 卧龙山庄起，#1626 起人机站点表 bot-spots.tsv 各图通用）：照表里本图的每个站点放几组（一组的人是 bot-ranks.tsv 里这档「一组」写的几个职业），
 * 交给 Bots.garrison：路线空着的守点，写了路线的沿路线来回巡逻；警戒（BotAi.watch，#1591、#1593）站点「范围」里的人都打，
 * 自己或身边 botHelpRange 格内的人机挨打就追打的人（追到范围 + 施法距离），出了就放下；死了档表的「补齐分钟」后整组补齐。
 * 开图时放好；换表时对着表增删：认得出的组（名号 + 坐标 + 第几组）接着用（改了范围、叫帮手范围、路线就跟着改；档表改了这档的「一组」或名字模板就整组按新表重刷，#1629），新加的马上刷，删掉的连人清走。
 * 停服不进快照，开服重新放（刷新计时也重来）。
 */
final class Outposts(w: World):
  /** 开图（World 初始化最后）：放好本图的各组 */
  private[world] def open(): Unit = sync()

  /** 换了数值表：对着新表增删各组 */
  private[world] def retune(): Unit = sync()

  private def sync(): Unit =
    val want = (for
      spot <- Tuning.current.botSpots.on(w.mapId)
      k    <- 0 until spot.groups
    yield s"${spot.rank}@${BotSpotTable.placeText(spot.beat.anchor)}#$k" -> spot).toMap
    val have = w.bots.garrisons
    have.keys.filterNot(want.contains).foreach(w.bots.disband)
    want.foreach { (tag, spot) =>
      if have.contains(tag) then w.bots.regarrison(tag, Outposts.orderOf(spot))
      else w.bots.garrison(tag, spot.rank, spot.beat.anchor, Outposts.orderOf(spot))
    }

object Outposts:
  /** 站点上的组怎么走：守着中心、沿「中心 → 路线 → 折回」来回走，或游荡（#1722）；警戒范围是站点的「范围」 */
  def orderOf(spot: BotSpot): BotOrder =
    val watch = Watch(spot.range, BotSquads.tactics(spot.rank)(BotParams.botHelpRange))
    spot.beat match
      case SpotBeat.Hold(at)          => BotOrder.Hold(at, watch)
      case SpotBeat.Patrol(at, route) => BotOrder.Patrol(BotSpot.loop(at, route), watch)
      case SpotBeat.Roam(_)           => BotOrder.Roam(watch)
