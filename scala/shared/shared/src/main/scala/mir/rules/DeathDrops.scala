package mir.rules

import mir.model.{DeathDrop, KillerKind}

/**
 * 死了掉东西的掷骰和查表（掉率是什么见 mir.model.DeathDrop）：
 *  - 玩家死了：slainBy（death-drop.tsv 地图 × 凶手类别查，带默认值，#1573、#1578；试炼房、带 FIGHT 的图（竞技场、城里店铺等室内图，#1587）在表里写成不掉）；攻沙巴克参战时不掉（Justice.died 判）；
 *  - 人机死了：BotSquads.deathDrop（bots.tsv 各档身上的掉率，包裹不掉）。
 */
object DeathDrops:
  /** 玩家死在 map 上、被这一类凶手杀死掉什么：每次都查现在生效的死亡掉落表（换表马上生效） */
  def slainBy(map: mir.core.MapId, k: KillerKind): DeathDrop = mir.tuning.Tuning.current.deathDrops(map, k)

  extension (d: DeathDrop)
    /** 包裹里的这一件掉不掉 */
    def bagDrops(using rng: Rng): Boolean = hits(d.bagPerTenThousand)
    /** 身上的这一件掉不掉 */
    def wornDrops(using rng: Rng): Boolean = hits(d.wornPerTenThousand)

  /** 万分之 perTenThousand 的机会，这一掷中没中（卧龙山庄的火龙珠也用，#1570） */
  def hits(perTenThousand: Int)(using rng: Rng): Boolean = perTenThousand > 0 && rng.random(10_000) < perTenThousand
