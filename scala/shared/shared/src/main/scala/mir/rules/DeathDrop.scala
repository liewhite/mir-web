package mir.rules

import mir.model.KillerKind

/**
 * 死了身上东西怎么掉（#1543 起玩家、人机共用，Vitals.shed 照它撒在脚边）：身上每件独立按 wornPerTenThousand、
 * 包裹（含快捷栏）每件独立按 bagPerTenThousand 掉，都是万分之几；金币不掉。
 *  - 玩家死了：DeathDrop.slainBy（death-drop.tsv 按凶手类别一行，#1573）；竞技地图、攻沙巴克参战时、地图表「死了不掉」的图（sparedOn，#1578）不掉（Justice.died 判）；
 *  - 人机死了：BotSquads.deathDrop（bots.tsv 各档身上的掉率，包裹不掉）。
 */
final case class DeathDrop(bagPerTenThousand: Int, wornPerTenThousand: Int):
  def bagDrops(using rng: Rng): Boolean  = bagPerTenThousand > 0 && rng.random(10_000) < bagPerTenThousand
  def wornDrops(using rng: Rng): Boolean = wornPerTenThousand > 0 && rng.random(10_000) < wornPerTenThousand

object DeathDrop:
  /** 玩家被这一类凶手杀死掉什么：每次都查现在生效的死亡掉落表（换表马上生效） */
  def slainBy(k: KillerKind): DeathDrop = mir.tuning.Tuning.current.deathDrops(k)

  /** 玩家死在这张图上不掉东西（地图表「死了不掉」列，#1578） */
  def sparedOn(m: mir.core.MapId): Boolean = mir.tuning.Tuning.current.maps.keepsGear(m)

  /** 地图表里写了「死了不掉」的图名（去重、按表里先后，说明文字用） */
  def sparedTitles: List[String] = mir.tuning.Tuning.current.maps.rows.filter(_.keepsGear).map(_.title).distinct.toList

  /** 给玩家看的一句：「包裹每件 5%、身上每件 2% 掉在地上」，都是 0 的为「不掉东西」 */
  def summary(d: DeathDrop): String =
    if d.bagPerTenThousand == 0 && d.wornPerTenThousand == 0 then "不掉东西"
    else s"包裹每件 ${percentText(d.bagPerTenThousand)}%、身上每件 ${percentText(d.wornPerTenThousand)}% 掉在地上"

  /** 万分之几写成百分数（界面说明用）：500 → "5"、250 → "2.5" */
  def percentText(perTenThousand: Int): String =
    val frac = f"${perTenThousand % 100}%02d".reverse.dropWhile(_ == '0').reverse
    if frac.isEmpty then s"${perTenThousand / 100}" else s"${perTenThousand / 100}.$frac"
