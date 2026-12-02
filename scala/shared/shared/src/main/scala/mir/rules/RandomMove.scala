package mir.rules

import mir.data.{MapDef, MapFlag}

/**
 * 哪些图不许随机传送：服务端判用不用得了，挂机（自动随机、血少自动随机）照它不去试。
 * - 原版：带 NORANDOMMOVE 的图随机传送卷（EatUseItems 2，不消耗）和瞬息移动都用不了。
 * - 本服 11-30 #1481：数值表 randomScrollAnywhere 开着时随机传送卷（含卷包、自动随机）无视这个标记；瞬息移动不跟。
 * - 本服 12-02 #1560（用户定「试炼房不让用随机」）：试炼房（TRIAL）里随机传送卷和瞬息移动一律不许，不看数值表。
 * 返回 Some(给玩家看的原因) 表示不许。
 */
object RandomMove:
  val TrialRefusal = "试炼房里不能随机传送"

  /** 随机传送卷（含拆卷包后用、自动随机）；anywhere = 数值表 randomScrollAnywhere */
  def scrollRefusal(m: MapDef, anywhere: Boolean): Option[String] =
    if m.has(MapFlag.Trial) then Some(TrialRefusal)
    else Option.when(m.has(MapFlag.NoRandomMove) && !anywhere)("这张地图不能随机传送")

  def scrollRefusal(m: MapDef): Option[String] = scrollRefusal(m, mir.tuning.Tuning.current.rates.randomScrollAnywhere)

  /** 瞬息移动 */
  def spaceMoveRefusal(m: MapDef): Option[String] =
    if m.has(MapFlag.Trial) then Some(TrialRefusal)
    else Option.when(m.has(MapFlag.NoRandomMove))("这张地图不能瞬息移动")
