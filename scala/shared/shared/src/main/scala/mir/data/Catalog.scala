package mir.data

import mir.core.*

/** 按名字、编号查游戏数据的索引。查不到返回 None，由调用方决定是报错还是忽略。 */
final class Catalog(val data: GameData):
  val itemsByName: Map[ItemName, ItemDef]       = data.items.map(i => i.name -> i).toMap
  val itemsById: Map[Int, ItemDef]              = data.items.map(i => i.id -> i).toMap
  /** 游戏数据（game.json）原样的怪，没套本服怪物属性表；查怪一律用 monster(name)，这里只给表的校验对原值用 */
  val monstersByName: Map[MonsterName, MonsterDef] = data.monsters.map(m => m.name -> m).toMap
  val skillsById: Map[SkillId, SkillDef]        = data.skills.map(s => s.id -> s).toMap
  val skillsByName: Map[String, SkillDef]       = data.skills.map(s => s.name -> s).toMap
  val mapsById: Map[MapId, MapDef]              = data.maps.map(m => m.id -> m).toMap
  private val merchantsVec: Vector[MerchantDef] = data.merchants.toVector
  val routesByMap: Map[MapId, List[RouteDef]]   = data.routes.groupBy(_.from)
  val guardsByMap: Map[MapId, List[GuardDef]]   = data.guards.groupBy(_.map)
  val merchantsByMap: Map[MapId, List[MerchantDef]] = data.merchants.groupBy(_.map)

  def item(name: ItemName): Option[ItemDef]          = itemsByName.get(name)
  /**
   * 这种怪（套上现在生效的本服怪物属性表 tables/monsters.tsv，#1533）：刷怪、宝宝、图鉴、怪物信息都从这里取，所以换表后读的是同一份新数。
   * 套好的结果按表的引用缓存，换表后第一次查时重算（客户端画面每帧都查）。
   */
  def monster(name: MonsterName): Option[MonsterDef] = tunedMonsters.get(name)

  @volatile private var tuned: (mir.tuning.MonsterStatTable, Map[MonsterName, MonsterDef]) = null
  private def tunedMonsters: Map[MonsterName, MonsterDef] =
    val t = mir.tuning.Tuning.current.monsterStats
    val c = tuned
    if (c ne null) && (c._1 eq t) then c._2
    else
      val m = monstersByName ++ t.rows.keys.flatMap(n => monstersByName.get(n).map(d => n -> t(d)))
      tuned = (t, m)
      m

  /** 这种怪是守卫（敌我判断用，见 Look.hostile） */
  def isGuard(name: MonsterName): Boolean            = monster(name).exists(_.isGuard)
  def skill(id: SkillId): Option[SkillDef]           = skillsById.get(id)
  def map(id: MapId): Option[MapDef]                 = mapsById.get(id)
  def merchant(r: MerchantRef): Option[MerchantDef] = merchantsVec.lift(r.index)

  /** 怪物的动作表；没有动作表名或表里没有时为 None。 */
  def actions(m: MonsterDef): Option[MonsterActionTable] = m.act.flatMap(data.monsterActions.get)

  /** 原版经验表里这一级升下一级要的经验，表外为 None；本服实际要的（不设上限）看 Leveling.expToNext。 */
  def expToNext(level: Int): Option[Exp] = data.exp.get(level).map(Exp(_))

  def displayName(m: MonsterName): MonsterName = data.displayNames.getOrElse(m, m)

  /** 捆装药（StdMode 31）里装的那种药：包的 Shape = 那种药的 AniCount。 */
  def bundleContent(bundle: ItemDef): Option[ItemDef] =
    Option.when(bundle.mode == 31)(bundle.shape).flatMap(a => data.items.find(i => i.mode != 31 && i.ani == a))

object Catalog:
  def decode(json: String): Either[String, Catalog] = GameData.decode(json).map(Catalog(_))
