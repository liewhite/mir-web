package mir.data

import mir.core.*

/** 按名字、编号查游戏数据的索引。查不到返回 None，由调用方决定是报错还是忽略。 */
final class Catalog(val data: GameData):
  val itemsByName: Map[ItemName, ItemDef]       = data.items.map(i => i.name -> i).toMap
  val itemsById: Map[Int, ItemDef]              = data.items.map(i => i.id -> i).toMap
  val skillsById: Map[SkillId, SkillDef]        = data.skills.map(s => s.id -> s).toMap
  val skillsByName: Map[String, SkillDef]       = data.skills.map(s => s.name -> s).toMap
  val mapsById: Map[MapId, MapDef]              = data.maps.map(m => m.id -> m).toMap
  private val merchantsVec: Vector[MerchantDef] = data.merchants.toVector
  val routesByMap: Map[MapId, List[RouteDef]]   = data.routes.groupBy(_.from)
  val guardsByMap: Map[MapId, List[GuardDef]]   = data.guards.groupBy(_.map)
  val merchantsByMap: Map[MapId, List[MerchantDef]] = data.merchants.groupBy(_.map)

  def item(name: ItemName): Option[ItemDef]          = itemsByName.get(name)
  /**
   * 这种怪：#1540 起怪物整行只在现在生效的怪物表 tables/monsters.tsv（游戏数据里没有怪），刷怪、宝宝、图鉴、怪物信息都从这里取，
   * 所以换表后读的是同一份新数。
   */
  def monster(name: MonsterName): Option[MonsterDef] = mir.tuning.Tuning.current.monsters.monster(name)

  /** 这种怪是守卫（敌我判断用，见 Look.hostile） */
  def isGuard(name: MonsterName): Boolean            = monster(name).exists(_.isGuard)
  def skill(id: SkillId): Option[SkillDef]           = skillsById.get(id)
  def map(id: MapId): Option[MapDef]                 = mapsById.get(id)
  def merchant(r: MerchantRef): Option[MerchantDef] = merchantsVec.lift(r.index)

  /** 怪物的动作表（按画法、外观选，MonsterActs）；没有时为 None（画不出来）。 */
  def actions(m: MonsterDef): Option[MonsterActionTable] = data.monsterActs.of(m.raceImg, m.appr).flatMap(data.monsterActions.get)

  /** 原版经验表里这一级升下一级要的经验，表外为 None；本服实际要的（不设上限）看 Leveling.expToNext。 */
  def expToNext(level: Int): Option[Exp] = data.exp.get(level).map(Exp(_))

  /** 显示的名字（怪物表「显示名」列，没写的显示本名；不认识的怪原样） */
  def displayName(m: MonsterName): MonsterName = monster(m).fold(m)(_.display)

  /** 捆装药（StdMode 31）里装的那种药：包的 Shape = 那种药的 AniCount。 */
  def bundleContent(bundle: ItemDef): Option[ItemDef] =
    Option.when(bundle.mode == 31)(bundle.shape).flatMap(a => data.items.find(i => i.mode != 31 && i.ani == a))

object Catalog:
  def decode(json: String): Either[String, Catalog] = GameData.decode(json).map(Catalog(_))
