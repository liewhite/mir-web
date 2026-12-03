package mir.client.ui

import mir.core.Cell
import mir.data.Catalog
import mir.protocol.{ActorView, Look, MatePlace}

/**
 * 队友在哪（#1621，原版没有，设置「画面」页可关）：服务端组队期间约每秒报一次全队别人的图和格子（ViewState.mates），
 * 小地图、大地图据此画同图的队友（不论远近），组队窗口旁列出每人在哪张图哪一格。
 */
object Mates:
  /** 小地图、大地图上队友标记的颜色（和人的蓝点、宝宝、boss 都不同） */
  val Color   = "#fa0"
  val Outline = "#fff"

  /** 同一张图上的队友：名字和格子。视野里的按画面上的格子（比服务端每秒报的新），视野外的按服务端报的。 */
  def onMap(m: Me, actors: Iterable[ActorView]): List[(String, Cell)] =
    val seen = actors.iterator.flatMap(a => a.look match
      case h: Look.Human => Some(h.name -> a.cell)
      case _             => None
    ).toMap
    m.view.mates.filter(p => m.view.map.contains(p.map)).map(p => p.name -> seen.getOrElse(p.name, p.at))

  /** 组队窗口旁那一行写的位置：「图名 X,Y」；图不在游戏数据里就写图号。 */
  def where(p: MatePlace, catalog: Catalog): String =
    s"${catalog.map(p.map).fold(p.map.value)(_.title)} ${p.at.x},${p.at.y}"
