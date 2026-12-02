package mir.world

import mir.core.{Millis, MonsterName}
import mir.rules.{Rng, SpellRules}
import mir.data.{Extra, ShiftWhen}
import mir.tuning.{MonsterAiParams as Ai, Tuning}

/** 一项附加本领在某只怪身上的状态（不可变，处理完换新的）。 */
enum ExtraState:
  /** 还能复活几次、几时复活、已经复活过几次（每次经验减半） */
  case Revive(left: Int, at: Option[Millis], times: Int)
  /**
   * 召唤档位（满血 zumaHpSteps = 5，血每掉一档 20% 召一批、档位减一）、档位按几档算的（换表改了 zumaHpSteps 就按当前血量重定档位，#1581）、
   * 上次检查时刻（每 zumaCheckMs 一次）
   */
  case SummonZuma(level: Int, steps: Int, lastCheck: Millis)
  /** 狂暴档位（按剩余血算，变了就准备狂暴）、档位按几档算的（换表改了 cowRageSteps 就按当前血量重定、不狂暴，#1581）、狂暴阶段及开始时刻、上次检查时刻（每 30 秒一次） */
  case CowKing(level: Int, steps: Int, rage: Rage, rageAt: Millis, lastCheck: Millis)
  /** 变成哪种、什么时候变、最后一次有仗打的时刻 */
  case Shapeshift(into: MonsterName, when: ShiftWhen, engagedAt: Millis)

  /** 打死给的经验倍数 */
  def expScale: Double = this match
    case Revive(_, _, times) => math.pow(Tuning.current.monsterAi(Ai.reviveExpFactor), times)
    case _                   => 1.0

/** 沃玛教主狂暴阶段：平静 → 准备（8 秒不出手）→ 狂暴（8 秒攻速、移速变快）→ 平静。 */
enum Rage:
  case Calm, Ready, Crazy

object ExtraState:
  /** self 这种怪刚刷出来（或刚变身）时这项本领的状态；变身找不到另一种形态（宝宝表 pets.tsv 没写「变身成」）就没有这项。 */
  def initial(e: Extra, self: MonsterName, now: Millis)(using rng: Rng): Option[ExtraState] = e match
    // 1/3 的僵尸能复活 1~3 次（ZilKinZombi.Create；monster-ai.tsv 的 reviveOdds、reviveMaxTimes）
    case Extra.Revive =>
      val t = Tuning.current.monsterAi
      Some(ExtraState.Revive(left = if rng.random(t(Ai.reviveOdds)) == 0 then rng.random(t(Ai.reviveMaxTimes)) + 1 else 0, at = None, times = 0))
    case Extra.SummonZuma =>
      val steps = Tuning.current.monsterAi(Ai.zumaHpSteps)
      Some(ExtraState.SummonZuma(level = steps, steps = steps, lastCheck = Millis.zero))
    // 档位初值 0（CowKingMonster 构造 CrazyCount = 0）。早期单机版和祖玛教主共用字段、初值误为 5，血刚好在第 5 档时第一次检查不狂暴
    case Extra.CowKing    =>
      Some(ExtraState.CowKing(level = 0, steps = Tuning.current.monsterAi(Ai.cowRageSteps), rage = Rage.Calm, rageAt = Millis.zero, lastCheck = Millis.zero))
    // 没仗打的计时从出现那一刻算（TElfWarriorMonster.AppearNow dwDigDownTick := GetTickCount）
    case Extra.Shapeshift(when) => SpellRules.otherForm(self).map(ExtraState.Shapeshift(_, when, engagedAt = now))
