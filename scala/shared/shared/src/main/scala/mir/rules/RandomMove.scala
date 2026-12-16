package mir.rules

import mir.data.{MapDef, MapFlag}

/**
 * 哪些图不许随机传送：服务端判用不用得了，挂机（自动随机、血少自动随机）照它不去试。
 * - 原版：带 NORANDOMMOVE 的图随机传送卷（EatUseItems 2，不消耗）和瞬息移动都用不了。
 * - 本服 11-30 #1481：数值表 randomScrollAnywhere 开着时随机传送卷（含卷包、自动随机）无视这个标记；瞬息移动不跟。
 * - 本服 12-02 #1560（用户定「试炼房不让用随机」）：试炼房（TRIAL）里随机传送卷和瞬息移动一律不许，不看 randomScrollAnywhere；
 *   许不许在 trial-room.tsv 的 randomMove（#1580，关着 = 不许；开着就照地图本身的标记）。
 * - 本服 12-02 #1570：卧龙山庄（#1759 起含火龙神殿等花钱进的场所）照 manor.tsv 的 manorRandomMove。
 * 返回 Some(给玩家看的原因) 表示不许。
 */
object RandomMove:
  val TrialRefusal = "试炼房里不能随机传送"

  private def trialBars(m: MapDef): Boolean =
    m.has(MapFlag.Trial) && !mir.tuning.Tuning.current.trialRoom(mir.tuning.TrialRoomParams.randomMove)

  /** 本服的场合一律不许（试炼房、卧龙山庄），不看地图标记和 randomScrollAnywhere */
  private def barred(m: MapDef): Option[String] =
    if trialBars(m) then Some(TrialRefusal) else ManorRules.barsRandomMove(m)

  /** 随机传送卷（含拆卷包后用、自动随机）；anywhere = 数值表 randomScrollAnywhere */
  def scrollRefusal(m: MapDef, anywhere: Boolean): Option[String] =
    barred(m).orElse(Option.when(m.has(MapFlag.NoRandomMove) && !anywhere)("这张地图不能随机传送"))

  def scrollRefusal(m: MapDef): Option[String] = scrollRefusal(m, mir.tuning.Tuning.current.rates(mir.tuning.GlobalRates.randomScrollAnywhere))

  /** 瞬息移动 */
  def spaceMoveRefusal(m: MapDef): Option[String] =
    barred(m).orElse(Option.when(m.has(MapFlag.NoRandomMove))("这张地图不能瞬息移动"))

  val PositionRefusal = "这张地图不能定点传送"

  /**
   * 传送戒指的定点传送（#1975，用户 12-16 定「同瞬息移动的规矩」= 本服花钱进的场合不许、其他图都能用）：
   * 本服的场合（试炼房、卧龙山庄等）一律不许，另照原版带 NOPOSITIONMOVE 的图不许（CmdUserMoveXY，祖玛阁、祖玛七层、祖玛教主之家）；
   * 原版不看 NORANDOMMOVE，这里也不看（沃玛教主大殿等能用）。
   */
  def positionMoveRefusal(m: MapDef): Option[String] =
    Option.when(barred(m).isDefined || m.has(MapFlag.NoPositionMove))(PositionRefusal)
