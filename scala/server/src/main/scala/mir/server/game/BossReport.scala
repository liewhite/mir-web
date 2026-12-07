package mir.server.game

import mir.core.*
import mir.data.Catalog
import mir.rules.{BotSquads, Watch}
import mir.world.{BossSpot, GarrisonSpot}

import java.time.{Instant, ZoneId}
import java.time.format.DateTimeFormatter

/**
 * 管理命令「各 boss 现在怎样」（#1277）的文字；boss 刷出、死亡的日志行在 ChronicleLog。时刻按北京时间写（玩家和用户都在国内，服务器时区不一定是）。
 */
object BossReport:
  private val Zone = ZoneId.of("Asia/Shanghai")
  private val Fmt  = DateTimeFormatter.ofPattern("MM-dd HH:mm").withZone(Zone)

  def time(t: Millis): String = Fmt.format(Instant.ofEpochMilli(t.value))

  private[game] def mapName(catalog: Catalog, id: MapId): String =
    catalog.map(id).fold(id.value)(d => s"${d.title}(${id.value})")

  private[game] def cell(c: Cell): String = s"(${c.x},${c.y})"

  /**
   * 全部 boss 刷怪点（含数值表 monsters.tsv「boss报告」盯的虎卫、鹰卫，#1404、#1535）的现状，一个刷怪点一行；
   * 加上人机站点上 bot-ranks.tsv「boss报告」档（卧龙庄主、星王长老，#1620）的各组，一组一行；按名字排。
   * spots：开过的图里各 boss 刷怪点（没开过的图为空，即没人进过）；garrisons：开过的图里人机站点上要盯的各组（没开过为空）。
   */
  def status(catalog: Catalog, spots: MapId => Option[Vector[BossSpot]], garrisons: MapId => Option[Vector[GarrisonSpot]], now: Millis): String =
    val spawns   = mir.tuning.Tuning.current.spawns.rows
    val bossMaps = spawns.filter(s => Watch(s.monster)).map(_.map).distinct
    val rows = bossMaps.flatMap { map =>
      spots(map) match
        case Some(list) => list.map(s => (s.monster.value, mapName(catalog, map), s"${cell(s.at)}：${spotState(s, now)}"))
        case None =>
          spawns.filter(s => s.map == map && Watch(s.monster))
            .map(s => (s.monster.value, mapName(catalog, map), s"${cell(s.at)}：没人进过这张图，有人进图就刷"))
    }
    val watched  = mir.tuning.Tuning.current.botSpots.rows.flatMap(sp => BotSquads.rank(sp.rank).filter(_.watched).map(sp -> _))
    val crewRows = watched.map(_._1.map).distinct.flatMap { map =>
      garrisons(map) match
        case Some(list) => list.map(g => (g.title, mapName(catalog, map), s"${cell(g.post)}：${garrisonState(g, now)}"))
        case None =>
          watched.filter(_._1.map == map).flatMap((sp, rk) => Vector.fill(sp.groups)((rk.title, mapName(catalog, map), s"${sp.beat.anchor.fold(mir.tuning.BotSpotTable.placeText(None))(cell)}：没人进过这张图，有人进图就刷")))
    }
    val lines = (rows ++ crewRows).sortBy(r => (r._1, r._2)).map((m, map, rest) => s"$m $map $rest")
    (s"boss 现状（${time(now)}，北京时间）：" +: lines).mkString("\n")

  private def spotState(s: BossSpot, now: Millis): String =
    val alive = s.alive.map(a => s"${cell(a.at)} 血 ${a.hp}/${a.maxHp}").mkString("，")
    val refill = s.nextRefill match
      case None                => "数据表里没有这种怪，刷不出来"
      case Some(t) if t <= now => "到点时图上没人，有人进图就刷"
      case Some(t)             => s"${time(t)} 刷（还有 ${(t - now + 59_999) / 60_000} 分钟）"
    if s.alive.size >= s.count then s"活着 $alive"
    else if s.alive.isEmpty then s"死了，$refill"
    else s"活着 ${s.alive.size}/${s.count}：$alive；缺的 $refill"

  /** 人机站点上的一组（#1620）：活着的谁在哪、多少血，缺人的最早几点补齐（整组没在打人、图上有人时才补，停服重启整图重刷） */
  private def garrisonState(g: GarrisonSpot, now: Millis): String =
    val alive = g.members.flatMap(m => m.alive.map(a => s"${m.name} ${cell(a.at)} 血 ${a.hp}/${a.maxHp}")).mkString("，")
    val up    = g.members.count(_.alive.isDefined)
    val refill = g.refillAt match
      case None                => "表里没有这一档了或这档不补"
      case Some(t) if t <= now => "到点了，等图上有人、这组没在打人时补齐"
      case Some(t)             => s"最早 ${time(t)} 补齐（还有 ${(t - now + 59_999) / 60_000} 分钟；到点这组还在打人就等打完）"
    if up == g.members.size then s"活着 $alive"
    else if up == 0 then s"死了，$refill"
    else s"活着 $up/${g.members.size}：$alive；缺的 $refill"
