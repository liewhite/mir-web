package mir.social

import mir.core.{Cell, MapId, Millis}
import mir.protocol.{MatePlace, ServerMsg}
import mir.tuning.{SocialParams, Tuning}

import scala.collection.mutable

/**
 * 队友在哪（#1621，原版没有：原版只看得到视野里的人，用户 12-03 要不限距离看到队友）。
 * 每隔 social.tsv 的 matePlacesEveryMs，给每个小组里的每个人发一份全队别的在线成员现在在哪张图哪一格（不含自己），
 * 和上次发给他的一样就不发。不在组里的人忘掉上次发的，重新进组时马上发一份。只在一个线程里用（服务端游戏线程）。
 */
final class MateRadar:
  /** 每个人上次收到的那份 */
  private val shown  = mutable.Map.empty[String, List[MatePlace]]
  private var nextAt = Millis.zero

  /**
   * 到点就看一遍：parties 是全部小组（第一个是队长），where 查在线角色在哪（不在线为空）。返回要发的消息。
   * 没到点什么也不查（where 在服务端要翻在线表）。
   */
  def sweep(now: Millis, parties: Vector[Vector[String]], where: String => Option[(MapId, Cell)]): Vector[Letter] =
    if now < nextAt then Vector.empty
    else
      nextAt = now + Tuning.current.social(SocialParams.matePlacesEveryMs).toLong
      val inGroup = parties.flatten.toSet
      shown.filterInPlace((n, _) => inGroup(n))
      parties.flatMap { party =>
        val places = party.flatMap(n => where(n).map((m, c) => MatePlace(n, m, c))).toList
        party.flatMap { me =>
          val mine = places.filterNot(_.name == me)
          Option.when(!shown.get(me).contains(mine)) {
            shown(me) = mine
            Letter(me, ServerMsg.MatePlaces(mine))
          }
        }
      }
