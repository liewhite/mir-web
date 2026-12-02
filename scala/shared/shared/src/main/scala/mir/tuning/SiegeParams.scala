package mir.tuning

import mir.core.Cell
import mir.data.Catalog

/**
 * 攻沙巴克表 siege.tsv（#1577，#1572 第 5 批）：键值表（读法见 KeyValueSchema），坚守、站住多久算赢，人机是真人的几倍（#1584 从 rates.tsv 搬来），
 * 出发点、人机走的路点和岗位、开打后不判胜负的时长。战场是哪两张图在地图表 maps.tsv 的「攻沙」列，各档人机比例在 bots.tsv。
 * 规则代码（mir.rules.SiegeRules、服务端 SiegeHall）现查 `Tuning.current.siege(SiegeParams.键)`：坐标和路点从下一场起生效，正在打的那场照开打时排好的。
 */
object SiegeParams extends KeyValueSchema("siege.tsv"):
  val graceMs     = long("graceMs", 0, 60_000)
  /** 本服改过（#1584 从 rates.tsv 搬来，原名 siegeDurationMs）：守方坚守多少毫秒算赢 */
  val durationMs    = long("durationMs", 60_000L, 86_400_000L)
  /** 本服改过（#1584 从 rates.tsv 搬来，原名 siegeHoldMs）：攻方在皇宫里站住多少毫秒算赢 */
  val holdMs        = long("holdMs", 1_000L, 3_600_000L)
  /** 本服改过（#1584 从 rates.tsv 搬来，原名 siegeBotsPerPerson）：人机人数是真人的几倍 */
  val botsPerPerson = int("botsPerPerson", 1, 10)
  val attackStart = cell("attackStart")
  val defendStart = cell("defendStart")
  val palaceHeart = cell("palaceHeart")
  val approach    = cells("approach", 1)
  val posts       = cells("posts", 1)
  val postLeash   = int("postLeash", 1, 100)
  val marchReach  = int("marchReach", 1, 100)
  val palaceLeash = int("palaceLeash", 1, 200)
  /** 人机挨打叫帮手的范围（#1593，原 bot-tactics.tsv 的 helpRange） */
  val botHelpRange = int("botHelpRange", 0, 50)
  /** 诱惑来的宝宝许不许进战场（#1580，原写在代码里：不许，#1441） */
  val tamedPets   = flag("tamedPets")

  // 守岗的人机回防时从岗位往后沿路点走（SiegeRules.fallBack），岗位要是路点之一
  constraint(v => v(posts).forall(v(approach).contains))(v =>
    v(posts).filterNot(v(approach).contains).map(c => s"岗位 ${c.x},${c.y}").mkString("、") + " 不在路点 approach 里"
  )

  override def verify(t: Tables, catalog: Catalog): List[String] = check(t.siege, t.maps, catalog)

  /** 坐标在战场图内：城区那张放攻方出发点和路点，皇宫那张放守方出发点和皇宫中心（能不能走由服务端换表时查地形） */
  def check(v: Values, maps: MapTable, catalog: Catalog): List[String] =
    def inside(map: mir.core.MapId, what: String, c: Cell): Option[String] =
      catalog.map(map).filterNot(m => c.x < m.width && c.y < m.height).map(m => s"$file：$what ${c.x},${c.y} 超出地图 ${map.value}（${m.width}×${m.height}）")
    (List("attackStart" -> v(attackStart)) ++ v(approach).map("approach" -> _)).flatMap((k, c) => inside(maps.siegeCity, k, c)) ++
      List("defendStart" -> v(defendStart), "palaceHeart" -> v(palaceHeart)).flatMap((k, c) => inside(maps.siegePalace, k, c))

  /** 一份表里所有要能走的格子：（说明，图，格） */
  def landings(v: Values, maps: MapTable): List[(String, mir.core.MapId, Cell)] =
    (List("attackStart" -> v(attackStart)) ++ v(approach).map("approach" -> _)).map((k, c) => (s"$file：$k", maps.siegeCity, c)) ++
      List("defendStart" -> v(defendStart), "palaceHeart" -> v(palaceHeart)).map((k, c) => (s"$file：$k", maps.siegePalace, c))
