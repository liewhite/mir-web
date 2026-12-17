package mir.world

import mir.core.*
import mir.model.ItemInstance

/**
 * 世界里值得写进服务端日志的事（#1277）：随 Outbox 交给服务端打日志，不发给玩家。
 * 记 boss（Rates.bosses）和要盯的怪（Watch：数值表「boss报告」列，现为虎卫、鹰卫，#1404）的刷出和死亡，用来回答「某个 boss 被谁杀了、几点刷」；
 * 和玩家的死亡（#1338），用来回答「最近谁在哪死了、被谁杀的」；宝宝的死亡（#1400）。
 */
enum Chronicle:
  /** 刷怪点刷出一只 boss */
  case BossSpawned(monster: MonsterName, at: Cell)
  /**
   * boss 死了。owner：拿经验和掉落的归属者（Claim）；killer：最后一下是谁打的（宝宝算主人；雇佣兵和它的宝宝写成「主人的雇佣兵X」，#1882）；
   * respawnAt：它的刷怪点下次补怪的时刻（到时图上没人就等有人进图再补；不是刷怪点刷的为空）。
   */
  case BossSlain(monster: MonsterName, at: Cell, owner: Option[String], killer: Option[String], respawnAt: Option[Millis])
  /**
   * 要盯的怪被诱惑之光收成宝宝（#1404，如虎卫）：它离开刷怪点，现状里这个刷怪点和死了一样显示几点刷，这条日志说明它其实是被谁收走的。
   * respawnAt：它的刷怪点下次补怪的时刻（不是刷怪点刷的为空）。
   */
  case BossTamed(monster: MonsterName, at: Cell, by: String, respawnAt: Option[Millis])
  /**
   * 玩家的宝宝死了（#1400）。master：主人名；level：宝宝等级；by：最后一下是谁打的。
   * 用来回答「我的宝宝怎么没了」（如诱惑虎卫时旧虎卫被发狂的虎卫打死）。
   */
  case PetSlain(master: String, pet: MonsterName, level: Int, at: Cell, by: Slayer)
  /**
   * 玩家死了（#1338）。level：死时等级；by：最后一下是谁打的；verdict：PK 怎么算；
   * pkPoints：死者死时的 PK 值；lost：死了掉在地上的东西（#1474；#1573 起按凶手类别查死亡掉落表 DeathDrops.slainBy，竞技地图、攻沙参战为空）。
   */
  case PlayerSlain(victim: String, level: Int, at: Cell, by: Slayer, verdict: DeathVerdict, pkPoints: Int, lost: Vector[ItemInstance])
  /**
   * 刷回宝宝（上线、换图）时主人周围 Roster.PetSearchRadius 格内没有空格，宝宝叠在主人脚下（#1402）。
   * 宝宝没丢，记下来是为了查「宝宝怎么跑到我身上了」和窄处宝宝太多的情况。
   */
  case PetStacked(master: String, pet: MonsterName, at: Cell)
  /**
   * 德州扑克打完一手（#1774）：哪个赌桌 NPC、哪一档、第几手，各人净输赢（名字 → 筹码，输为负），公共牌，这一手的经过（入座离座、超时）。
   * 查账、查「我的金币怎么少了」用（journalctl -u mir176 | grep 德州扑克）。
   */
  case PokerHand(npc: String, stake: String, hand: Long, net: List[(String, Long)], board: String, events: List[String])
  /** 离开牌桌时金币加上筹码超过身上金币上限、又没有交易所记待领（只有本机、测试里的世界），多出来的没了（#1774；服务端多出的记待领，#1779） */
  case PokerOverflow(name: String, lost: Long)
  /**
   * 读档时把溢出成负数的金币还原（#2100）：saved 存档里的负数，real 还原出的真实数，身上放到上限，
   * owed 记成待领的（0 = 没有多出的，或没有交易所、多出的没了：只有本机、测试里的世界）
   */
  case GoldRestored(name: String, saved: Long, real: Long, owed: Long)
  /**
   * 人机站点上 bot-ranks.tsv「boss报告」档的人机死了（#1620，如卧龙庄主、星王长老）。name 头顶的名字；owner 归属者；killer 最后一下是谁打的（宝宝算主人；雇佣兵写成「主人的雇佣兵X」，#1882）；
   * lost 掉在地上的（身上装备和火龙珠）；refillAt 这组最早几点补齐（从组里死第一个人起算；到点时这组还在打人、或图上没人就往后推；表里没这档了为空）。
   */
  case GarrisonSlain(name: String, at: Cell, owner: Option[String], killer: Option[String], lost: Vector[ItemInstance], refillAt: Option[Millis])
  /** 人机站点上「boss报告」档的一组刷出（#1620）：开图放好或死后补齐。post 站点中心，names 这次刷出来的人 */
  case GarrisonMustered(post: Cell, names: Vector[String])
  /**
   * 人机有目标却好一阵没走动、没出手（#1707 看门狗）：name 头顶的名字，rank 人机档表的名号，at 站在哪，target 目标在哪，why 为什么（BotAi 给的原因）。
   * 记下来查风格配错、地形卡住；人机随后被强行走向目标。
   */
  case BotStalled(name: String, rank: String, at: Cell, target: Cell, why: String)
  /**
   * 人机挑攻击招的调试日志（#1851，bot-rules.tsv castLog 开着才记）：name、rank 同上，picked 挑中的「招→对象 分」，
   * options 每招最高分的落点（分高的在前）。调对象价值、打分的权重时看。
   */
  case BotCast(name: String, rank: String, at: Cell, picked: String, options: String)
  /**
   * 人机走位的调试日志（#1853，同样 castLog 开着才记，只在真比了挪步时记）：picked 挑中的站位（「原地 分」或「拉开→(x,y) 分（招 … 挨打 …）」），
   * options 原地和每类挪步（靠近、拉开、靠山、绕火、挪步）里分最高的一个。
   */
  case BotStep(name: String, rank: String, at: Cell, picked: String, options: String)
  /** 一场试炼收场（#1515）：挑战者、档位、对手职业、结果、得到的奖励（打赢才有） */
  case TrialEnded(challenger: String, tier: mir.model.GearTier, foe: mir.model.Job, result: TrialResult, prizes: List[ItemName])
  /**
   * 雇了一个雇佣兵（#1882）：主人、雇佣兵头顶的名字、档位、职业、挑的时长（分钟）、花的金币、雇完后一共雇着几个（跟着的加在外面等的）。
   * 查「某人是不是带着雇佣兵打的 boss」「金币花哪了」用（journalctl -u mir176 | grep 雇佣兵）。
   */
  case HireSigned(master: String, name: String, tier: mir.model.GearTier, job: mir.model.Job, minutes: Int, gold: Long, count: Int)
  /** 一份雇佣契约结束了（#1882）：主人、雇佣兵名字、档位、职业、契约还剩多少毫秒（到期为 0）、怎么结束的 */
  case HireEnded(master: String, name: String, tier: mir.model.GearTier, job: mir.model.Job, leftMs: Long, end: HireEnd)

/** 雇佣契约怎么结束的（#1882） */
enum HireEnd:
  /** 雇佣期满，自己走了 */
  case Expired
  /** 主人死了，跟着死（Retinue.mourn） */
  case MasterDied
  /** 被打死；by 是日志里写的打死它的那个（为空：来源已不在图上，如下毒的走了） */
  case Slain(by: Option[String])
  /** 上线、换图要放回身边时这一档已经不雇了（换表删了），契约作废 */
  case Withdrawn

/** 打死玩家的最后一下是谁 */
enum Slayer:
  /** 野怪、守卫 */
  case Mob(monster: MonsterName)
  /** 别的玩家（或自己） */
  case Human(name: String)
  /** 人机（#1440） */
  case Bot(name: String)
  /** 玩家的宝宝；master：主人名，主人不在这张图上为空 */
  case Pet(monster: MonsterName, master: Option[String])
  /** 来源已不在图上（如下毒的走了）或没有来源 */
  case Unknown

/** 玩家死了 PK 怎么算（Justice.died） */
enum DeathVerdict:
  /** 竞技地图：杀人不算、不掉东西 */
  case Arena
  /** 被别的玩家（或其宝宝）谋杀：凶手 PK 值涨 */
  case Murder
  /** 死者是先动手的灰名，凶手正当防卫 */
  case SelfDefense
  /** 两会在打行会战（#1603）：不算 PK，掉东西照死亡掉落表 */
  case GuildWar
  /** 不是别的玩家杀的，或死者是红名（谁杀都不算） */
  case Ordinary

/**
 * 一个 boss 刷怪点此刻的样子（管理命令查，#1277）。
 * nextRefill：下次补怪的时刻；早于现在说明到点时图上没人，有人进图就补。数据表里没有这种怪（刷不出来）为空。
 */
final case class BossSpot(monster: MonsterName, at: Cell, count: Int, alive: Vector[BossAlive], nextRefill: Option[Millis])

/** 刷怪点刷出、还活着的一只 boss */
final case class BossAlive(at: Cell, hp: Int, maxHp: Int)

/**
 * 人机站点上一组「boss报告」档的人机此刻的样子（管理命令查，#1620）。title 这档的叫法（如「卧龙庄主」，BotRank.title）；post 站点中心；
 * members 组里每个人（名字，活着的坐标血量）；refillAt 缺人时最早几点补齐（不缺人、或表里没这档了为空）。
 */
final case class GarrisonSpot(title: String, post: Cell, members: Vector[GarrisonMember], refillAt: Option[Millis])

/** 组里的一个人：alive 活着的样子，死了为空 */
final case class GarrisonMember(name: String, alive: Option[BossAlive])
