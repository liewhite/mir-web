package mir.rules

import mir.core.{Cell, ItemName, Millis}
import mir.data.{EquipPower, ItemDef}
import mir.model.ItemInstance
import mir.tuning.{CombatParams, Tuning}

/**
 * 探测（原版探测项链 Shape/AniCount 121 → m_boProbeNecklace，ObjPlay.pas CmdSearchHuman；#2092 用户 12-16 定照原版做）：
 * 身上戴着带「探测」本领的装备（物品表类别「项链 探测」），输入一个角色名，查他现在在哪张图哪一格（原版「XX 现在位于 图名 X:Y」）。
 * - 冷却：离上次探测超过 probeCooldownMs 才能再查（原版 m_dwProbeTick 10 秒）；查了不在线的也算一次（原版同样记时刻），名字空着不算。
 *   冷却不存档，换图带着（同传送戒指，Carried）。
 * - 只查真人玩家，人机不算（同私聊、好友）；不分图、不看对方在不在试炼房（原版不挑）。死着也能用（原版不看）。
 * 持久 0 的装备不算。
 */
object Probe:
  /** 两次探测至少隔多久（毫秒） */
  def cooldownMs: Int = Tuning.current.combat(CombatParams.probeCooldownMs)

  /** 身上戴着、还有持久的探测装备 */
  def wears(worn: Iterable[ItemInstance], item: ItemName => Option[ItemDef]): Boolean =
    EquipPowers.wears(worn, item, EquipPower.Probe)

  /** 冷却还没好时给玩家看的话（原版「N 秒之后才可以再使用此功能」，秒数向上取整） */
  def waitRefusal(last: Option[Millis], now: Millis): Option[String] =
    last.map(_ + cooldownMs).filter(_ > now).map(t => s"${PositionMove.secsLeft(t - now)} 秒后才能再探测")

  val NoName    = "输入要查的角色名"
  val NotWorn   = "要戴着能探测的装备"

  /** 查到了（原版 c_Blue 提示「XX 现在位于 图名 X:Y」） */
  def found(name: String, map: String, at: Cell): String = s"$name 现在位于 $map ${at.x}:${at.y}"

  /** 不在线（原版「XX 现在不在线，或位于其它服务器上」，本服只有一个服） */
  def absent(name: String): String = s"$name 现在不在线"
