package mir.rules

import mir.data.{MapDef, MapFlag}
import mir.model.{GearTier, Job}
import mir.tuning.{BotTerms, BotTermsRows, PaidUse}

/**
 * 按档花钱叫人机（雇佣兵 HireRules #1712、赏金猎人 BountyRules #1723）共用的规矩（#1738：原来两边逐行抄了一份）：
 * 价目（人机雇佣表 bot-hire.tsv 里 use 这种用途的几行，#1743 两张表并成一张）开了哪些档、某档不开时的理由、名字给人看、试炼房进不进。
 * T 是价钱管多久（雇佣兵按 hirePriceMinutes 的单价、时长雇时挑；赏金猎人一份追多久，#1744），时长怎么给人看在各自那边。
 * table：现在生效的这种用途的价目；inTrial：试炼房许不许进（trial-room.tsv 那一项）。
 */
abstract class PaidBots[T](use: PaidUse):
  protected def table: BotTermsRows[T]
  protected def inTrial: Boolean
  private def who = use.label

  /** 开了的档和各档的数，从低到高 */
  def offered: List[(GearTier, BotTerms[T])] = table.offered

  /** 这一档的数，没开时给玩家看的理由 */
  def open(t: GearTier): Either[String, BotTerms[T]] = table.get(t).toRight(s"${t.label}档的${who}不雇")

  /** 这张图进不进：试炼房看 trial-room.tsv 那一项（不许就在外面等、不计时） */
  def barred(m: MapDef): Boolean = m.has(MapFlag.Trial) && !inTrial

  /** 这一档这个职业刷出来叫什么；表里没这档了写「档位职业」 */
  def nameOf(tier: GearTier, job: Job): String =
    open(tier).toOption.flatMap(row => BotSquads.rank(row.rank)).fold(s"${tier.label}${job.label}")(_.nameOf(job))
