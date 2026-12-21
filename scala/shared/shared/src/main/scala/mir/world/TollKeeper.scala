package mir.world

import mir.core.*
import mir.protocol.{ServerMsg, Tone}
import mir.rules.{ManorRules, Purse}

import scala.collection.mutable

/**
 * 烧钱图的扣钱（#2216，用户 12-21 定；数在 manor.tsv 的 manorTollGold、manorTollMs，规矩见 ManorRules.Tolls）：
 * 本图是要扣钱的场所时，活着的真人玩家（人机、宝宝不算）从进图起每满一个间隔扣一次，响收钱声、头上飘「-N」；
 * 金币不够扣就提示并送回收门票的 NPC 所在的城。死了、下线、离开图就不再记他（复活后、重进图重新起算）。
 * 每次现查表：换表改了数下一次扣起生效，改成 0 当场停扣。
 */
private[world] final class TollKeeper(w: World):
  /** 各人下次扣钱的时刻 */
  private val due = mutable.Map.empty[ActorId, Millis]

  def run(): Unit =
    ManorRules.venueOn(w.mapId).flatMap(v => v.toll.map(v.name -> _)) match
      case None => due.clear()
      case Some((venue, toll)) =>
        val here = w.players.filter(p => !p.dead).toVector
        val ids  = here.map(_.id).toSet
        due.filterInPlace((id, _) => ids(id))
        here.foreach { p =>
          val at = due.getOrElseUpdate(p.id, w.now + toll.everyMs)
          if w.now >= at then charge(p, venue, toll, at)
        }

  private def charge(p: Person, venue: String, toll: ManorRules.Tolls, at: Millis): Unit =
    Purse.spend(p.gold, toll.gold.value) match
      case Right(left) =>
        p.gold = left
        due(p.id) = at + toll.everyMs
        w.out.selfSound(p, Sounds.money)
        w.out.tell(p, ServerMsg.Spent(toll.gold))
      case Left(_) =>
        due.remove(p.id)
        val home = w.catalog.map(toll.homeMap).fold(toll.homeMap.value)(_.title)
        w.out.notice(p, toll.broke(venue, home), Tone.Bad)
        w.roster.transfer(p, Place(toll.homeMap, toll.homeAt))
