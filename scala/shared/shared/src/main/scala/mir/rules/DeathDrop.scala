package mir.rules

/**
 * 死了身上东西怎么掉（#1543 起玩家、人机共用，Vitals.shed 照它撒在脚边）：身上每件独立按 wornPerTenThousand、
 * 包裹（含快捷栏）每件独立按 bagPerTenThousand 掉，都是万分之几；金币不掉。
 *  - 玩家被别的玩家杀死：Pk.SlainByPlayer（rates.tsv 的 slainBagPct、slainWornPct，百分数）；
 *  - 人机死了：BotSquads.deathDrop（bots.tsv 各档身上的掉率，包裹不掉）。
 */
final case class DeathDrop(bagPerTenThousand: Int, wornPerTenThousand: Int):
  def bagDrops(using rng: Rng): Boolean  = bagPerTenThousand > 0 && rng.random(10_000) < bagPerTenThousand
  def wornDrops(using rng: Rng): Boolean = wornPerTenThousand > 0 && rng.random(10_000) < wornPerTenThousand

object DeathDrop:
  /** 按百分数写的（数值表里 PK 掉落是百分数） */
  def percent(bag: Int, worn: Int): DeathDrop = DeathDrop(bag * 100, worn * 100)

  /** 万分之几写成百分数（界面说明用）：500 → "5"、250 → "2.5" */
  def percentText(perTenThousand: Int): String =
    val frac = f"${perTenThousand % 100}%02d".reverse.dropWhile(_ == '0').reverse
    if frac.isEmpty then s"${perTenThousand / 100}" else s"${perTenThousand / 100}.$frac"
