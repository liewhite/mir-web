package mir.world

import mir.core.{Millis, MonsterName}
import mir.rules.{Extra, Rng, ShiftWhen}

/** 一项附加本领在某只怪身上的状态（不可变，处理完换新的）。 */
enum ExtraState:
  /** 还能复活几次、几时复活、已经复活过几次（每次经验减半） */
  case Revive(left: Int, at: Option[Millis], times: Int)
  /** 召唤档位（满血 5，血每掉 20% 召一批、档位减一）、上次检查时刻（每秒一次） */
  case SummonZuma(level: Int, lastCheck: Millis)
  /** 狂暴档位（按剩余血算，变了就准备狂暴）、狂暴阶段及开始时刻、上次检查时刻（每 30 秒一次） */
  case CowKing(level: Int, rage: Rage, rageAt: Millis, lastCheck: Millis)
  /** 变成哪种、什么时候变、最后一次有仗打的时刻 */
  case Shapeshift(into: MonsterName, when: ShiftWhen, engagedAt: Millis)

  /** 打死给的经验倍数 */
  def expScale: Double = this match
    case Revive(_, _, times) => math.pow(0.5, times)
    case _                   => 1.0

/** 沃玛教主狂暴阶段：平静 → 准备（8 秒不出手）→ 狂暴（8 秒攻速、移速变快）→ 平静。 */
enum Rage:
  case Calm, Ready, Crazy

object ExtraState:
  /** 刚刷出来时的状态。 */
  def initial(e: Extra, now: Millis)(using rng: Rng): ExtraState = e match
    // 1/3 的僵尸能复活 1~3 次（ZilKinZombi.Create）
    case Extra.Revive     => ExtraState.Revive(left = if rng.random(3) == 0 then rng.random(3) + 1 else 0, at = None, times = 0)
    case Extra.SummonZuma => ExtraState.SummonZuma(level = 5, lastCheck = Millis.zero)
    // 档位初值 0（CowKingMonster 构造 CrazyCount = 0）。早期单机版和祖玛教主共用字段、初值误为 5，血刚好在第 5 档时第一次检查不狂暴
    case Extra.CowKing    => ExtraState.CowKing(level = 0, rage = Rage.Calm, rageAt = Millis.zero, lastCheck = Millis.zero)
    // 没仗打的计时从出现那一刻算（TElfWarriorMonster.AppearNow dwDigDownTick := GetTickCount）
    case Extra.Shapeshift(into, when) => ExtraState.Shapeshift(into, when, engagedAt = now)
