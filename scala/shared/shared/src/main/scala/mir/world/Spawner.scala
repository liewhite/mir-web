package mir.world

import mir.core.*
import mir.data.MonsterDef
import mir.rules.Watch
import mir.tuning.{SpawnDef, Tuning, WorldParams}

import scala.collection.immutable.VectorMap
import scala.collection.mutable

/**
 * 开图放 NPC、守卫，按刷怪表（数值表 spawns.tsv，#1528）补怪，以及在某处放一只怪（召唤、复活带来的宝宝也走这里）。
 * 刷怪点按 SpawnKey（怪 + 中心 + 同种同中心第几个）认，换表时（retune）认得出的接着用、新加的马上刷、删掉的不再补。
 */
final class Spawner(w: World, start: Millis):
  /** 本图的刷怪点，按刷怪表的先后 */
  private var spots: VectorMap[SpawnKey, SpawnDef] = Spawner.keyed(Tuning.current.spawns.on(w.mapId))
  /** 刷怪点 → 下一次补怪的时刻（只有 spots 里的） */
  private val due = mutable.Map.from(spots.keys.map(_ -> start))

  /** 开图：放上本图的 NPC 和守卫。 */
  private[world] def open(): Unit =
    w.catalog.merchantsOn(w.mapId).foreach(placeNpc)
    w.catalog.guardsByMap.getOrElse(w.mapId, Nil).foreach { g =>
      w.catalog.monster(g.monster).flatMap(spawnMonster(_, None, g.at, 0)).foreach(w.grid.face(_, g.direction))
    }

  /** 到点的刷怪点补到满（一次最多补 world.tsv 的 spawnBatch 只，大刷怪点分几批）。 */
  private[world] def run(): Unit = spots.foreach { (k, s) =>
    if due.get(k).exists(_ <= w.now) then
      w.catalog.monster(s.monster) match
        case None => due.remove(k): Unit
        case Some(d) =>
          val alive = livingOf(k).size
          val born  = (alive until math.min(s.count, alive + Tuning.current.world(WorldParams.spawnBatch))).flatMap(_ => refillOne(d, k, s))
          if Watch(s.monster) then born.foreach(m => w.out.chronicle(Chronicle.BossSpawned(m.defn.name, m.cell)))
          due(k) = w.now + intervalMs(s)
  }

  /** 刷怪点的补怪间隔（毫秒）：刷怪表的分钟数 */
  private def intervalMs(s: SpawnDef): Long = s.minutes * 60_000L

  /** 刷怪点 k 刷出来、还活着的怪 */
  private def livingOf(k: SpawnKey): Vector[Monster] = w.eachActor.collect { case m: Monster if m.spawn.contains(k) && !m.dead => m }.toVector

  /**
   * 换了数值表（#1452、#1528）：按新的刷怪表重排本图的刷怪点。认得出的刷怪点（怪、中心、第几个都没变）只数、范围下次补怪起按新的，
   * 间隔改短的下次补怪时刻不晚于「现在 + 新间隔」（同 thaw），改长的照已定的时刻刷完这一轮；新加的马上刷；
   * 删掉的不再补，已刷出来的怪留着（停服时不进快照）。
   */
  private[world] def retune(): Unit =
    retuneNpcs()
    val fresh = Spawner.keyed(Tuning.current.spawns.on(w.mapId))
    due.keys.filterNot(fresh.contains).toList.foreach(due.remove)
    fresh.foreach((k, s) => due(k) = due.get(k).fold(w.now)(at => Ordering[Millis].min(at, w.now + intervalMs(s))))
    spots = fresh

  private def placeNpc(d: mir.data.MerchantDef): Unit = w.enter(Npc(w.newActorId(), d, w.now))

  /**
   * 换了 NPC 表（#1829）：按「地图 + 名字」认。还在、位置没变的就地换成新的一行（开场白、外观、功能、收购种类当场生效）；
   * 挪了位置的拿掉、在新格子放一个新的（编号变了，开着它对话框的页面看不到它就把对话框关掉）；删掉的拿掉；新加的放上。
   * 拿掉的 NPC 的牌桌这一手作废、人都离座（#1832）。
   */
  private def retuneNpcs(): Unit =
    val fresh = w.catalog.merchantsOn(w.mapId).map(d => d.ref -> d).toMap
    val npcs  = w.actorsNow.collect { case n: Npc => n }
    def drop(n: Npc): Unit =
      w.casino.closed(n)
      w.remove(n)
    npcs.foreach { n =>
      fresh.get(n.ref) match
        case Some(d) if d.at == n.defn.at => n.renew(d)
        case Some(d) =>
          drop(n)
          placeNpc(d)
        case None => drop(n)
    }
    val had = npcs.map(_.ref).toSet
    w.catalog.merchantsOn(w.mapId).filterNot(d => had(d.ref)).foreach(placeNpc)

  /** 刷怪点 k 下次补怪的时刻（刷怪表里已没有这个刷怪点为空） */
  private[world] def nextRefill(k: SpawnKey): Option[Millis] = due.get(k)

  /** 本图各 boss 刷怪点（含数值表里「boss报告」盯的怪，#1404、#1535）此刻的样子（#1277） */
  def bossSpots: Vector[BossSpot] = spots.toVector.collect {
    case (k, s) if Watch(s.monster) =>
      BossSpot(s.monster, s.at, s.count, livingOf(k).map(m => BossAlive(m.cell, m.hp, m.maxHp)), due.get(k))
  }

  /** 停服快照（#1279）：刷怪点刷出来、还活着的野怪（宝宝、被收服的、boss 召出的小怪、刷怪表里已删的刷怪点刷的不算），各刷怪点下次补怪的时刻。 */
  private[world] def freeze(): (List[FrozenMonster], List[FrozenRefill]) =
    val alive = w.eachActor.collect {
      case m: Monster if !m.dead && m.master.isEmpty => m.spawn.filter(spots.contains).map(FrozenMonster(_, m.cell, m.dir, m.hp))
    }.flatten.toList
    (alive, due.toList.map((k, at) => FrozenRefill(k, at)))

  /**
   * 开图后接上快照：放回活着的野怪（原位被占就放附近）、改回补怪时刻。刷怪点按 matchSlots 认，认不出的刷怪点的怪丢掉、
   * 补怪时刻不改（开图就补满，同没有快照）；一个刷怪点放回的不超过刷怪表现在的只数。返回放回了几只。
   */
  private[world] def thaw(monsters: List[FrozenMonster], refills: List[FrozenRefill]): Int =
    val current = Spawner.matchSlots(monsters.map(_.spawn) ++ refills.map(_.spawn), spots.keys)
    // 刷怪表把间隔改短了（如 #1437 魔龙怪 4 小时 → 1 小时）：快照里的补怪时刻不晚于「现在 + 新间隔」
    refills.foreach(r => current.get(r.spawn).foreach(k => due(k) = Ordering[Millis].min(r.at, w.now + intervalMs(spots(k)))))
    // 刷怪表把某个刷怪点的只数改少了：只放回新的只数
    val capped = monsters.flatMap(m => current.get(m.spawn).map(_ -> m)).groupBy(_._1).toList.flatMap((k, ms) => ms.take(spots(k).count))
    // 原位走不到（停服时卡在地图边上的小块里，#1369）就在刷怪点范围里重新挑格
    capped.flatMap { (k, f) =>
      val home = spots(k)
      w.catalog.monster(home.monster).flatMap { d =>
        spawnMonster(d, Some(k), f.cell, 0).orElse(spawnMonster(d, Some(k), home.at, home.radius))
      }.map { m =>
        w.grid.face(m, f.dir)
        w.vitals.setMaxHp(m, m.maxHp, Some(math.max(1, f.hp)))
      }
    }.size

  /**
   * 刷怪点补一只：先在范围里找；范围里一格能站的都没有（如石墓三/四层 (309,19)，#1371）就照原版 AddBaseObject
   * 往右、换行挪着找（Spawner.originalSlide），这次没找到就等下次补怪再试。
   */
  private def refillOne(d: MonsterDef, k: SpawnKey, s: SpawnDef): Option[Monster] =
    spawnMonster(d, Some(k), s.at, s.radius).orElse {
      val rng   = w.rngOf
      val start = Cell(s.at.x - s.radius + rng.random(s.radius * 2 + 1), s.at.y - s.radius + rng.random(s.radius * 2 + 1))
      Spawner.originalSlide(start, w.terrain.width, w.terrain.height, rng).find(w.grid.canSettle).map(place(d, Some(k), _))
    }

  /** 在 at 周围 radius 格内找空格放一只怪（找不到就扩大范围找）。 */
  private[world] def spawnMonster(d: MonsterDef, spawn: Option[SpawnKey], at: Cell, radius: Int, ok: Cell => Boolean = _ => true): Option[Monster] =
    val rng   = w.rngOf
    val tries = Iterator.fill(Tuning.current.world(WorldParams.spawnTries))(Cell(at.x + rng.random(radius * 2 + 1) - radius, at.y + rng.random(radius * 2 + 1) - radius))
    tries.find(c => w.grid.canSettle(c) && ok(c)).orElse(w.freeCellNear(at, math.max(Tuning.current.world(WorldParams.spawnMinRadius), radius), ok)).map(place(d, spawn, _))

  /** 把一只怪放在 c 上，不看那格有没有人（调用方先挑好格；Roster 刷回宝宝放不下时叠在主人脚下，#1402）。 */
  private[world] def place(d: MonsterDef, spawn: Option[SpawnKey], c: Cell): Monster =
    val rng = w.rngOf
    val m   = Monster(w.newActorId(), d, spawn, c, Dir.fromCode(rng.random(8)), w.now)
    m.nextThink = w.now + rng.random(Tuning.current.world(WorldParams.spawnThinkJitterMs))
    w.enter(m)
    MonsterAi.init(w, m)
    m

object Spawner:
  /**
   * 原版 M2Server TUserEngine.AddBaseObject 的落脚点不能走时依次试的 31 格（含起点）：每次往右挪 n20 格（地图宽不到 50 挪 2，否则 3），
   * 挪到离右边 n24 格（地图高 <30 取 2、<250 取 20、否则 50）就跳到左半边随机一列（再加 n24），同时往下挪 n20 行
   * （到离底边 n24 行就跳到上半边随机一行）。原版这 31 格都不能走就这次不刷。
   */
  def originalSlide(start: Cell, width: Int, height: Int, rng: mir.rules.Rng): Iterator[Cell] =
    val step   = if width < 50 then 2 else 3
    val margin = if height >= 250 then 50 else if height < 30 then 2 else 20
    Iterator.iterate(start) { c =>
      if width - margin - 1 > c.x then Cell(c.x + step, c.y)
      else
        val x = rng.random(width / 2) + margin
        Cell(x, if height - margin - 1 > c.y then c.y + step else rng.random(height / 2) + margin)
    }.take(31)

  /** 一张图的刷怪点按先后编上 SpawnKey：同种怪同一中心的按出现顺序数第几个。 */
  def keyed(rows: Iterable[SpawnDef]): VectorMap[SpawnKey, SpawnDef] =
    val seen = mutable.Map.empty[(MonsterName, Cell), Int]
    VectorMap.from(rows.map { s =>
      val n = seen.getOrElse((s.monster, s.at), 0)
      seen((s.monster, s.at)) = n + 1
      SpawnKey(n, s.monster, s.at) -> s
    })

  /**
   * 快照里的刷怪点 → 现在的刷怪点。按「刷哪种怪、在哪、本图同种同位置的第几个（按 nth 的先后）」认：#1528 起 nth 本来就是第几个，
   * 之前的快照存的是 game.json 的全表下标（别的图加了刷怪点会整体挪动，#1339），按先后排一遍就换成了第几个。
   * 只有在本图同一位置插进同种怪的刷怪点时才会认错位。frozen、present 都是同一张图的刷怪点；对不上的不在结果里。
   */
  def matchSlots(frozen: Iterable[SpawnKey], present: Iterable[SpawnKey]): Map[SpawnKey, SpawnKey] =
    def slots(keys: Iterable[SpawnKey]): Map[(MonsterName, Cell, Int), SpawnKey] =
      keys.toVector.distinct.groupBy(k => (k.monster, k.at)).toVector.flatMap { case ((m, at), ks) =>
        ks.sortBy(_.nth).zipWithIndex.map((k, n) => (m, at, n) -> k)
      }.toMap
    val now = slots(present)
    slots(frozen).toVector.flatMap((slot, old) => now.get(slot).map(old -> _)).toMap
