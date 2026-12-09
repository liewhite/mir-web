package mir.data

import mir.core.*

/** 按名字、编号查游戏数据的索引。查不到返回 None，由调用方决定是报错还是忽略。 */
final class Catalog(val data: GameData):
  val mapsById: Map[MapId, MapDef]              = data.maps.map(m => m.id -> m).toMap
  val routesByMap: Map[MapId, List[RouteDef]]   = data.routes.groupBy(_.from)
  val guardsByMap: Map[MapId, List[GuardDef]]   = data.guards.groupBy(_.map)
  private val goodsByRef: Map[MerchantRef, List[GoodsDef]] = data.shops.map(s => s.ref -> s.goods).toMap

  /** 这种物品：#1541 起物品整行只在现在生效的物品表 tables/items.tsv（游戏数据里没有物品），换表后读的是同一份新数。 */
  def item(name: ItemName): Option[ItemDef]          = mir.tuning.Tuning.current.items.item(name)
  /** 全部物品（按表里的顺序） */
  def items: Vector[ItemDef]                         = mir.tuning.Tuning.current.items.all
  /**
   * 这种怪：#1540 起怪物整行只在现在生效的怪物表 tables/monsters.tsv（游戏数据里没有怪），刷怪、宝宝、图鉴、怪物信息都从这里取，
   * 所以换表后读的是同一份新数。
   */
  def monster(name: MonsterName): Option[MonsterDef] = mir.tuning.Tuning.current.monsters.monster(name)

  /** 这种怪是守卫（敌我判断用，见 Look.hostile） */
  def isGuard(name: MonsterName): Boolean            = monster(name).exists(_.isGuard)
  /** 这个技能：#1763 起技能整行只在现在生效的技能表 tables/magic.tsv（游戏数据里没有技能）。 */
  def skill(id: SkillId): Option[SkillDef]           = mir.tuning.Tuning.current.skillDefs.skill(id)
  /** 按名字找技能（技能书书名就是技能名） */
  def skillNamed(name: String): Option[SkillDef]     = mir.tuning.Tuning.current.skillDefs.named(name)
  /** 全部技能（按表里的顺序） */
  def skills: Vector[SkillDef]                       = mir.tuning.Tuning.current.skillDefs.all
  def map(id: MapId): Option[MapDef]                 = mapsById.get(id)
  /** NPC：#1829 起整行只在现在生效的 NPC 表 tables/npcs.tsv（游戏数据里只有货单），换表后读的是同一份新数。 */
  def merchant(r: MerchantRef): Option[MerchantDef] = mir.tuning.Tuning.current.npcs(r)
  /** 全部 NPC（按表里的先后） */
  def merchants: Vector[MerchantDef]                 = mir.tuning.Tuning.current.npcs.rows
  /** 这张图上的 NPC（按表里的先后） */
  def merchantsOn(map: MapId): Vector[MerchantDef]   = mir.tuning.Tuning.current.npcs.on(map)
  /** 这个 NPC 卖的货（游戏数据里的货单；不卖东西的为空） */
  def goods(r: MerchantRef): List[GoodsDef]          = goodsByRef.getOrElse(r, Nil)

  /** 怪物的动作表（按画法、外观选，MonsterActs）；没有时为 None（画不出来）。 */
  def actions(m: MonsterDef): Option[MonsterActionTable] =
    MonsterLook.of(m).ownFrames.orElse(data.monsterActs.of(m.raceImg, m.appr).flatMap(data.monsterActions.get))


  /** 显示的名字（怪物表「显示名」列，没写的显示本名；不认识的怪原样） */
  def displayName(m: MonsterName): MonsterName = monster(m).fold(m)(_.display)

  /** 捆装里装的那种东西（物品表「类别」写的「捆装 物品名」）；不是捆装为 None。 */
  def bundleContent(bundle: ItemDef): Option[ItemDef] = bundle.kind match
    case ItemKind.Bundle(content, _) => item(content)
    case _                        => None

object Catalog:
  def decode(json: String): Either[String, Catalog] = GameData.decode(json).map(Catalog(_))
