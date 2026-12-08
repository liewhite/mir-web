package mir.rules

import mir.model.ActKind

/**
 * 动作的节奏和距离：服务端按它判定、客户端按它预测（本地先走、攻击键连发、冲撞动画），两边共用。
 * 时长单位毫秒。数在动作节奏表 pace.tsv（#1576），每次现查，换表马上生效。
 */
object Pace:
  private def p = mir.tuning.Tuning.current.pace
  import mir.tuning.PaceParams as K

  def WalkMs: Int    = p(K.walkMs)
  def RunMs: Int     = p(K.runMs)
  def HitAnimMs: Int = p(K.hitAnimMs)
  /**
   * 施法动作（原版 10 帧 × 60 毫秒）。放完魔法走跑、出刀只等它做完（#1525，用户 12-01 定，照原版客户端等动作做完；
   * 以前要等满施法间隔 800）。原版服务端的「跑位魔法」900 毫秒和客户端对人施法后随机不能走的限制不做（同一处定）。
   */
  def SpellAnimMs: Int = p(K.spellAnimMs)
  /** 放完一个魔法到能放下一个魔法 */
  def SpellIntervalMs: Int = SpellRules.SpellIntervalMs
  /**
   * 玩家指令早到这么多毫秒以内也算数（网络抖动）。#1319 起提前量不累积（Actor.busyFor），作弊最多一次性快这么多，
   * 所以放宽到 300（原 200），网络忽快忽慢、砍完马上走时少被拒（用户 11-26 要求尽量不影响体验）。
   */
  def EarlyMs: Int = p(K.earlyMs)

  /**
   * 走/跑一步实际的时长：baseMs 是平时的（玩家 WalkMs/RunMs、人机自己的走跑），中了寒冰掌减速拉长（#1773）。
   * 服务端定「忙到」和客户端本地先走都用它，两边对得上才不被拉回。
   */
  def stepMs(baseMs: Int, slowed: Boolean): Int = if slowed then SpellRules.slowedStepMs(baseMs) else baseMs

  /** 出一刀（含挖矿）后多久才能接受下一个动作：动画和攻击间隔取长的 */
  def hitBusyMs(hitInterval: Int): Int = math.max(HitAnimMs, hitInterval)

  /**
   * 玩家做了这个动作后多久才能接受下一个动作（服务端按它定「忙到」，客户端按它排下一刀、下一步，#1321）；
   * None：除了动画本身没有额外的忙（走跑、被打等）。施法只忙动作那么久，下一个魔法另看 SpellIntervalMs（#1525）。
   */
  def busyMs(kind: ActKind, hitInterval: Int): Option[Int] = kind match
    case ActKind.Attack | ActKind.Heavy => Some(hitBusyMs(hitInterval))
    case ActKind.Spell                  => Some(SpellAnimMs)
    case _                              => None

  /** 野蛮冲撞每冲一格的时长（原版跑步半圈：跑一次 ÷ rushStepDiv，跟着跑步快慢走）、冲完的晕眩（原版 g_dwDizzyDelayTime） */
  def RushStepMs: Int  = RunMs / p(K.rushStepDiv)
  def RushDizzyMs: Int = p(K.rushDizzyMs)
  /** 被推后退一格的时长（原版倒放走路、跳帧，约走路的一半：走一步 ÷ backstepDiv，跟着走路快慢走）；怪被推后多歇的时间（CharPushed 的 WalkTick + 800） */
  def BackstepMs: Int    = WalkMs / p(K.backstepDiv)
  def PushedPauseMs: Int = p(K.pushedPauseMs)
  /** 离 NPC 几格以内能对话、买卖 */
  def NpcRange: Int = p(K.npcRange)
