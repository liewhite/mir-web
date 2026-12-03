package mir.model

/**
 * 死了身上东西怎么掉（#1543 起玩家、人机共用）：身上每件独立按 wornPerTenThousand、包裹（含快捷栏）每件独立按 bagPerTenThousand 掉，
 * 都是万分之几；金币不掉。玩家按死亡掉落表 death-drop.tsv 查（mir.rules.DeathDrops.slainBy），人机按 bot-ranks.tsv（BotSquads.deathDrop）；
 * 掷骰和撒在地上见 mir.rules.DeathDrops、Vitals.shed。
 */
final case class DeathDrop(bagPerTenThousand: Int, wornPerTenThousand: Int)

object DeathDrop:
  /** 给玩家看的一句：「包裹每件 5%、身上每件 2% 掉在地上」，都是 0 的为「不掉东西」 */
  def summary(d: DeathDrop): String =
    if d.bagPerTenThousand == 0 && d.wornPerTenThousand == 0 then "不掉东西"
    else s"包裹每件 ${percentText(d.bagPerTenThousand)}%、身上每件 ${percentText(d.wornPerTenThousand)}% 掉在地上"

  /** 万分之几写成百分数（界面说明用）：500 → "5"、250 → "2.5" */
  def percentText(perTenThousand: Int): String =
    val frac = f"${perTenThousand % 100}%02d".reverse.dropWhile(_ == '0').reverse
    if frac.isEmpty then s"${perTenThousand / 100}" else s"${perTenThousand / 100}.$frac"
