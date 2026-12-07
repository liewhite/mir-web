package mir.rules

import mir.data.{MapDef, MapFlag}
import mir.model.{GearTier, Job}
import mir.tuning.{BotTerms, BotTermsRows}

/**
 * 按档花钱叫人机（雇佣兵 HireRules #1712、赏金猎人 BountyRules #1723）共用的规矩（#1738：原来两边逐行抄了一份）：
 * 价目表（BotTerms，hire.tsv / bounty.tsv）开了哪些档、某档不开时的理由、时长和名字给人看、试炼房进不进。
 * who：给人看的叫法（「雇佣兵」「赏金猎人」）；table：现在生效的价目表；inTrial：试炼房许不许进（trial-room.tsv 那一项）。
 */
abstract class PaidBots(who: String):
  protected def table: BotTermsRows
  protected def inTrial: Boolean

  /** 开了的档和各档的数，从低到高 */
  def offered: List[(GearTier, BotTerms)] = table.offered

  /** 这一档的数，没开时给玩家看的理由 */
  def open(t: GearTier): Either[String, BotTerms] = table.get(t).toRight(s"${t.label}档的${who}不雇")

  /** 这张图进不进：试炼房看 trial-room.tsv 那一项（不许就在外面等、不计时） */
  def barred(m: MapDef): Boolean = m.has(MapFlag.Trial) && !inTrial

  /** 一次多久给人看：「60 分钟」 */
  def termText(row: BotTerms): String = s"${row.termMs / 60_000} 分钟"

  /** 这一档这个职业刷出来叫什么；表里没这档了写「档位职业」 */
  def nameOf(tier: GearTier, job: Job): String =
    open(tier).toOption.flatMap(row => BotSquads.rank(row.rank(job))).fold(s"${tier.label}${job.label}")(_.nameOf(job))
