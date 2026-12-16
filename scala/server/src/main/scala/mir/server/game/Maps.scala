package mir.server.game

import mir.core.*
import mir.data.Catalog
import mir.rules.Rng
import mir.terrain.Terrain
import mir.world.{BountyDesk, Company, ExchangeDesk, GuildHall, Sighting, TrialDesk, UidSource, Whereabouts, World}

import java.nio.file.{Files, Path}
import scala.collection.mutable

/**
 * 按需开图：第一次有人去某张图时读数据表里的地图和格子文件（ASSETS_DIR/map/<素材名>.bin）建一个世界。
 * 开过的图一直留着（怪物、地上的东西都在，没人时世界自己不动）。只在游戏线程里用。
 * company 是全服的社交（mir.social.Social，和 GameServer 用同一个），世界经它查队友分经验；
 * desk 是全服的试炼房登记（#1515，各图共用一份：试炼使者在盟重挑空房，试炼房里记谁在用）；hall 是全服的行会（#1603，就是 company 那个 Social）；
 * bounties 是全服的悬赏登记（#1723，mir.social.BountyBoard，和 GameServer 用同一个）；exchange 是全服的交易所（#1776，mir.social.ExchangeBoard，同样共用）。
 */
final class Maps(catalog: Catalog, assetsDir: Path, uids: UidSource, clock: () => Millis, company: Company = Company.Alone, desk: TrialDesk = TrialDesk.Closed, hall: GuildHall = GuildHall.Closed, bounties: BountyDesk = BountyDesk.Closed, exchange: ExchangeDesk = ExchangeDesk.Closed):
  private val worlds = mutable.LinkedHashMap.empty[MapId, World]

  def loaded: Iterable[World] = worlds.values

  /** 开过的图（不会因为问一下就开图） */
  def opened(id: MapId): Option[World] = worlds.get(id)

  def get(id: MapId): Either[String, World] =
    worlds.get(id).toRight(()).left.flatMap { _ =>
      for
        defn    <- catalog.map(id).toRight(s"数据表里没有地图 ${id.value}")
        terrain <- readTerrain(defn)
      yield
        val w = World(catalog, defn, terrain, Rng.fromScala(new scala.util.Random()), uids, clock(), company, desk, hall, bounties, Some(Maps.cards), exchange, whereabouts)
        worlds(id) = w
        w
    }

  /**
   * 跨图找在线的真人（#2092 探测项链）：在线的人都在某张开着的图上；先找大小写完全一样的，没有再不分大小写（同 Social.pick）。
   * 同一步里刚换图、还没进新图的人查不到，算不在线（下一步就有了）。
   */
  private val whereabouts: Whereabouts = name =>
    val n = name.trim
    def seen(exact: Boolean): Option[Sighting] =
      worlds.values.iterator.flatMap(_.sighting(n)).find(s => !exact || s.name == n)
    seen(exact = true).orElse(seen(exact = false))

  /** 一张图的地形：开过的图用它的，没开过的只读格子文件、不开图（换表时查传送落点能不能走用，#1532） */
  def terrain(id: MapId): Either[String, Terrain] =
    worlds.get(id).map(_.terrain).toRight(()).left.flatMap(_ => catalog.map(id).toRight(s"数据表里没有地图 ${id.value}").flatMap(readTerrain))

  private def readTerrain(defn: mir.data.MapDef): Either[String, Terrain] =
    val file = assetsDir.resolve("map").resolve(s"${defn.asset}.bin")
    for
      bytes   <- Either.cond(Files.isRegularFile(file), Files.readAllBytes(file), s"缺少地图文件 $file")
      terrain <- Terrain.parseBin(bytes).left.map(e => s"地图文件 $file 解析失败：$e")
    yield terrain

object Maps:
  /** 德州扑克洗牌（#1774）：安全随机数，别人从发出来的牌推不出下一副 */
  private val cards: Rng = Rng.fromScala(new scala.util.Random(new java.security.SecureRandom()))
