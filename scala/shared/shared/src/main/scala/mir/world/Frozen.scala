package mir.world

import mir.core.*
import mir.rules.Ward
import zio.json.*

/*
 * 停服快照（#1279，「无感重启」）：正常停服时把世界里不进角色存档的东西存下来，开服时原样接上。
 * 时刻都是服务端统一的时钟（墙上时间），停服的几秒照样算过去了。
 * 只存「东西」，不存对象编号：编号开服后重新发，所以快照里认人用角色名、认刷怪点用 SpawnKey。
 */

/**
 * 认一个刷怪点：本图刷哪种怪、中心在哪、同种同中心的第几个（从 0 起，按刷怪表 spawns.tsv 的先后，#1528）。
 * 怪记着自己是哪个刷怪点刷的（Monster.spawn），换表、停服快照都按它认；本图把这个刷怪点删了或改了怪、中心就认不出。
 * 12-01 #1528 之前快照里存的是刷怪点在 game.json 里的全表下标（JSON 字段 index），开服时按 Spawner.matchSlots 把下标的先后换成第几个。
 */
final case class SpawnKey(@jsonAliases("index") nth: Int, monster: MonsterName, at: Cell)

/** 刷怪点刷出来、还活着的一只野怪：哪种、位置、朝向、血。身上的毒等状态、归属（6 秒就过期）不留。 */
final case class FrozenMonster(spawn: SpawnKey, cell: Cell, dir: Dir, hp: Int)

/** 地上的一件东西：掉下的时刻（10 分钟后消失）和掉落保护照旧。 */
final case class FrozenGround(cell: Cell, loot: Loot, droppedAt: Millis, ward: Option[Ward])

/** 一个刷怪点下一次补怪的时刻。 */
final case class FrozenRefill(spawn: SpawnKey, at: Millis)

/** 一张图的快照：活着的野怪、地上的东西、各刷怪点的补怪时刻。NPC、守卫开图时照常放，不在这里。 */
final case class FrozenMap(monsters: List[FrozenMonster], ground: List[FrozenGround], refills: List[FrozenRefill])

object SpawnKey:
  given JsonCodec[SpawnKey] = DeriveJsonCodec.gen
object FrozenMonster:
  given JsonCodec[FrozenMonster] = DeriveJsonCodec.gen
object FrozenGround:
  import FrozenCodecs.given
  given JsonCodec[FrozenGround] = DeriveJsonCodec.gen
object FrozenRefill:
  given JsonCodec[FrozenRefill] = DeriveJsonCodec.gen
object FrozenMap:
  given JsonCodec[FrozenMap] = DeriveJsonCodec.gen

/** 快照里用到、别处没有 JSON 写法的类型。 */
object FrozenCodecs:
  given JsonCodec[Loot]         = DeriveJsonCodec.gen
  given JsonCodec[mir.rules.Refill.Pools] = DeriveJsonCodec.gen
  given JsonCodec[Refilling]    = DeriveJsonCodec.gen
  given JsonCodec[Status]       = DeriveJsonCodec.gen
  given JsonCodec[Timed]        = DeriveJsonCodec.gen
  given JsonCodec[Watch]        = DeriveJsonCodec.gen
  given JsonCodec[Retainer]     = DeriveJsonCodec.gen
  given JsonCodec[Carried]      = DeriveJsonCodec.gen
