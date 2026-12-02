package mir.rules

import mir.data.{ItemKind, MapDef, MapFlag}

/**
 * 一张图上许喝哪些药（喝药、换图时没回完的药、挂机自动喝药、人机带药和喝药都照它）：
 *  - Any：随便喝；
 *  - ManaOnly：只许只回蓝的药（魔法药一类），回血的（含血蓝都回的万年雪霜）不许——试炼房（用户 12-02 #1562 放开蓝药，人机也带蓝药喝）；
 *  - Banned：一律不许（原版 NODRUG）。
 */
enum DrugRule:
  case Any, ManaOnly, Banned

  /** 一瓶回 hp 血、mp 蓝的药（或没回完的药每跳回的）许不许 */
  def permits(hp: Int, mp: Int): Boolean = this match
    case Any      => true
    case ManaOnly => hp <= 0 && mp > 0
    case Banned   => false

  def permits(k: ItemKind.Potion): Boolean = permits(k.hp, k.mp)

  /** 不许时给玩家看的话 */
  def refusal: String = this match
    case ManaOnly => "这里只能喝魔法药"
    case _        => "这里不能用药"

object DrugRule:
  def of(m: MapDef): DrugRule =
    if !m.has(MapFlag.NoDrug) then Any
    else if m.has(MapFlag.Trial) then ManaOnly
    else Banned
