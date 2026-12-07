package mir.rules

import mir.core.*
import mir.data.{MapDef, MapFlag}
import mir.model.{GearTier, Job}
import mir.tuning.{HireParams, HireTier, TrialRoomParams, Tuning}

/**
 * 雇佣兵（#1712，用户 12-07 #1708 定，原版没有）：在盟重找「雇佣兵头领」，挑一档（hire.tsv 写了的档）和职业，交金币雇一个人机跟着自己打怪护主。
 *
 * - 不限玩家等级，按档收钱（hire.tsv 的价钱，药符包在里面）；一人最多同时 hireMax 个（hire-rules.tsv，用户 12-07 13:31 定 3）。
 *   上限改小了已雇的不赶走，只是不能再雇。
 * - 雇的是人机档表 bot-ranks.tsv 里的一档（hire.tsv 按职业引用）：等级、装备、药符、打法照那一档，挑目标用护主（#1710）。
 * - 时长只算主人在线的时间：主人下线它消失，上线回到身边接着算剩下的；进试炼房时在外面等、不计时（同诱惑宝宝，trial-room.tsv 的 hirelings）；
 *   能进卧龙山庄；换图跟着；主人在城里它跟进城（安全区里本来就打不了人）。
 * - 其余照宝宝规矩（#1709 的随从通用化）：打不打得到看主人的攻击模式（和平、编组模式碰不到，全体模式会误伤，同宝宝；#1737 改正原来「主人和队友打不到」的说法）、杀怪经验给主人、杀人 PK 记主人、被它杀照「被玩家杀」掉落、
 *   死了谁也不给东西、主人死它跟着死。攻击/休息跟着主人的宝宝模式（#1386）。
 * 世界那边（刷出、到期、跟着换图、下线上线）在 mir.world.Bots、Roster。
 */
object HireRules:
  /** 开了的档和各档的数，从低到高 */
  def offered: List[(GearTier, HireTier)] = Tuning.current.hire.offered

  /** 这一档的数，没开时给玩家看的理由 */
  def open(t: GearTier): Either[String, HireTier] = Tuning.current.hire.get(t).toRight(s"${t.label}档的雇佣兵不雇")

  /** 一人最多同时几个 */
  def max: Int = Tuning.current.hireRules(HireParams.hireMax)

  /** 雇不了的理由（have：已经雇着几个，含在试炼房外面等的）：满了、金币不够；雇得了为 None */
  def refusal(have: Int, gold: Gold, row: HireTier): Option[String] =
    if have >= max then Some(s"最多同时雇 $max 个雇佣兵，你已经雇了 $have 个")
    else if gold < row.price then Some(s"雇一个要 ${row.price.value} 金币，你的不够")
    else None

  /** 这张图雇佣兵进不进：试炼房看 trial-room.tsv 的 hirelings（不许就在外面等） */
  def barred(m: MapDef): Boolean = m.has(MapFlag.Trial) && !Tuning.current.trialRoom(TrialRoomParams.hirelings)

  /** 时长给人看：「60 分钟」 */
  def termText(row: HireTier): String = s"${row.termMs / 60_000} 分钟"

  /** 雇佣兵的名字（这一档这个职业刷出来叫什么；表里没这档了写「档位职业」） */
  def nameOf(tier: GearTier, job: Job): String =
    open(tier).toOption.flatMap(row => BotSquads.rank(row.rank(job))).fold(s"${tier.label}${job.label}")(_.nameOf(job))
