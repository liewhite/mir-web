package mir.rules

import mir.data.{ItemKind, MapDef, MapFlag}

/**
 * 一张图上许喝哪些药（喝药、换图时没回完的药、挂机自动喝药、人机带药和喝药都照它）：
 *  - Any：随便喝；
 *  - ManaOnly：只许只回蓝的药（魔法药一类），回血的（含血蓝都回的万年雪霜）不许——试炼房（用户 12-02 #1562 放开蓝药，人机也带蓝药喝；#1580 起写在 trial-room.tsv 的 drugs）；
 *  - Banned：一律不许（原版 NODRUG）。
 */
enum DrugRule(val label: String):
  case Any      extends DrugRule("随便喝")
  case ManaOnly extends DrugRule("只能喝魔法药")
  case Banned   extends DrugRule("不能用药")

  /** 一瓶回 hp 血、mp 蓝的药（或没回完的药每跳回的）许不许 */
  def permits(hp: Int, mp: Int): Boolean = this match
    case Any      => true
    case ManaOnly => hp <= 0 && mp > 0
    case Banned   => false

  def permits(k: ItemKind.Potion): Boolean = permits(k.hp, k.mp)

  /** 说明里的一句：「房里只能喝魔法药」（试炼房说明、进房提示用） */
  def inRoom: String = s"房里$label${if this == Any then "药" else ""}"

  /** 不许时给玩家看的话 */
  def refusal: String = this match
    case ManaOnly => "这里只能喝魔法药"
    case _        => "这里不能用药"

object DrugRule:
  /** 试炼房按 trial-room.tsv 的 drugs（#1580；内置只能喝魔法药），别的图带 NODRUG 的一律不许 */
  def of(m: MapDef): DrugRule =
    if m.has(MapFlag.Trial) then mir.tuning.Tuning.current.trialRoom(mir.tuning.TrialRoomParams.drugs)
    else if m.has(MapFlag.NoDrug) then Banned
    else Any
