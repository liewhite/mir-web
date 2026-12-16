package mir.rules

import mir.core.{ItemName, Millis}
import mir.data.{EquipPower, ItemDef}
import mir.model.ItemInstance
import mir.tuning.{CombatParams, Tuning}

/**
 * 定点传送（原版传送戒指 Shape/AniCount 112 → m_boTeleport，ObjPlay.pas CmdUserMoveXY；#1975 用户 12-16 定照原版做）：
 * 身上戴着带「传送」本领的装备（物品表类别「戒指 传送」），在大地图上打开「传送」点哪就传到本图哪一格。
 * - 冷却：离上次传送超过 positionMoveCooldownMs 才能再传（原版 dwUserMoveTime 10 秒）；没传成（图不许、落不了脚）不算冷却。
 *   冷却不存档，换图带着（同复活戒指，Carried）。
 * - 哪些图不许见 RandomMove.positionMoveRefusal（本服花钱进的场合 + 原版 NOPOSITIONMOVE）。
 * - 落点：本图从主区域走得到、没人站的格子（Placement.canSettle）；点的那格站不了就在 positionMoveSnapCells 格内找最近的
 *   （本服加的：大地图上一格不到两个像素，点不准；原版落点不能走就拒绝）。
 * 玩家、人机都看同一套（人机现在不用）；持久 0 的装备不算。
 */
object PositionMove:
  /** 两次传送至少隔多久（毫秒） */
  def cooldownMs: Int = Tuning.current.combat(CombatParams.positionMoveCooldownMs)

  /** 点的格站不了时在周围几格内找 */
  def snapCells: Int = Tuning.current.combat(CombatParams.positionMoveSnapCells)

  /** 身上戴着、还有持久的传送装备 */
  def wears(worn: Iterable[ItemInstance], item: ItemName => Option[ItemDef]): Boolean =
    EquipPowers.wears(worn, item, EquipPower.Teleport)

  /** 上次传送在 last 时，几点起能再传（没传过为 None = 现在就能） */
  def readyAt(last: Option[Millis]): Option[Millis] = last.map(_ + cooldownMs)

  /** 冷却还没好时给玩家看的话（原版「N秒之后才可以再使用此功能」，秒数向上取整） */
  def waitRefusal(last: Option[Millis], now: Millis): Option[String] =
    readyAt(last).filter(_ > now).map(t => s"${secsLeft(t - now)} 秒后才能再传送")

  /** 还剩 ms 毫秒，按秒向上取整给玩家看 */
  def secsLeft(ms: Long): Long = (ms + 999) / 1000
