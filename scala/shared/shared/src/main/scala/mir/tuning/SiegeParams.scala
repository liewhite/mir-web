package mir.tuning

import mir.core.Cell
import mir.data.Catalog

/**
 * 攻沙巴克表 siege.tsv（#1577，#1572 第 5 批）：键值表（读法见 KeyValueSchema），城区范围、出发点、人机走的路点和岗位、开打后不判胜负的时长。
 * 战场是哪两张图在地图表 maps.tsv 的「攻沙」列；坚守、站住时长和人机倍数在 rates.tsv，各档人机比例在 bots.tsv。
 * 规则代码（mir.rules.SiegeRules、服务端 SiegeHall）现查 `Tuning.current.siege(SiegeParams.键)`：坐标和路点从下一场起生效，正在打的那场照开打时排好的。
 */
object SiegeParams extends KeyValueSchema("siege.tsv"):
  val File: String = file

  val graceMs     = long("graceMs", 0, 60_000)
  val cityUFrom   = int("cityUFrom", 0, 4_000)
  val cityUTo     = int("cityUTo", 0, 4_000)
  val cityVFrom   = int("cityVFrom", -2_000, 2_000)
  val cityVTo     = int("cityVTo", -2_000, 2_000)
  val attackStart = cell("attackStart")
  val defendStart = cell("defendStart")
  val palaceHeart = cell("palaceHeart")
  val approach    = cells("approach", 1)
  val posts       = cells("posts", 1)
  val postLeash   = int("postLeash", 1, 100)
  val marchReach  = int("marchReach", 1, 100)
  val palaceLeash = int("palaceLeash", 1, 200)
  /** 诱惑来的宝宝许不许进战场（#1580，原写在代码里：不许，#1441） */
  val tamedPets   = flag("tamedPets")

  def decode(s: Sheet): Either[List[String], Values] =
    decodeWith(s)(identity).flatMap { v =>
      val errs =
        Option.when(v(cityUFrom) > v(cityUTo))(s"$file：cityUFrom（${v(cityUFrom)}）大于 cityUTo（${v(cityUTo)}）").toList ++
          Option.when(v(cityVFrom) > v(cityVTo))(s"$file：cityVFrom（${v(cityVFrom)}）大于 cityVTo（${v(cityVTo)}）") ++
          // 守岗的人机回防时从岗位往后沿路点走（SiegeRules.fallBack），岗位要是路点之一
          v(posts).filterNot(v(approach).contains).map(c => s"$file：岗位 ${c.x},${c.y} 不在路点 approach 里")
      Either.cond(errs.isEmpty, v, errs)
    }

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
