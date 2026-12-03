package mir.terrain

import mir.core.Dir

/** 沿路迈的一下：朝 dir 跑两格（run）或走一格。 */
final case class Stride(dir: Dir, run: Boolean)

object Stride:
  /**
   * 沿算好的路（Path.find 的方向序列）迈下一下，玩家点怪、挂机、人机共用（#1622）：
   * 前两步同向就跑（跑一下两格，和走一格一样快），否则走一格（转弯处、最后一格）；路走完了为 None。
   * 不看离目标多远：路是到能出刀的格子为止的，跑完正好到位，不会冲过头。
   */
  def along(path: List[Dir]): Option[Stride] = path match
    case a :: b :: _ if a == b => Some(Stride(a, run = true))
    case a :: _                => Some(Stride(a, run = false))
    case Nil                   => None
