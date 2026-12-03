package mir.rules

import mir.core.{Cell, Gold, MapId}
import mir.data.{DrugRule, MapDef}
import mir.tuning.{ManorParams as K, Tuning}

/**
 * 卧龙山庄（#1570，用户 12-02 定，原版卧龙山庄的简化版：去掉挖尸体收费那部分）的规矩：谁能进、门票、图里许什么。
 * 数都在 manor.tsv（mir.tuning.ManorParams），每次现查，换表即生效。图里的人机和别的图一样照人机站点表 bot-spots.tsv 放（mir.world.Outposts，#1626）。
 * - 进门：盟重「卧龙笔记」（MerchantService.Manor）交门票（manorFee 金币）、够 manorMinLevel 级，传到 manorEntry；不限时，出来用回城卷。
 *   开关 manorOpen 关着时只放行 manorTesters 里的账号（用户 12-02 23:44：等他自己试过再开）。
 * - 图里：不许随机传送（manorRandomMove）、诱惑来的宝宝不许进（manorTamedPets，寄存在身上）、许喝的药看 manorDrugs（不能喝一次回满的药）。
 */
object ManorRules:
  private def v = Tuning.current(K)

  def map: MapId     = K.mapId(v)
  def entry: Cell    = v(K.entry)
  def fee: Gold      = Gold(v(K.fee).toInt)
  def minLevel: Int  = v(K.minLevel)
  def drugs: DrugRule = v(K.drugs)

  def isManor(m: MapDef): Boolean = m.id == map

  /** 山庄里不许随机传送（随机卷和瞬息移动都算） */
  def randomMoveBarred: Boolean = !v(K.randomMove)
  def barsRandomMove(m: MapDef): Boolean = isManor(m) && randomMoveBarred

  /** 图里不许诱惑来的宝宝 */
  def barsTamed(m: MapDef): Boolean = isManor(m) && !v(K.tamedPets)

  /** 关着时谁能进：账号在放行名单里（不分大小写）。account 为空（本机模式没有账号）按不在名单算。 */
  def admits(account: Option[String]): Boolean =
    v(K.open) || account.exists(a => v(K.testers).exists(_.equalsIgnoreCase(a)))

  /** 进不了的原因（给玩家看）；None 能进 */
  def refusal(account: Option[String], level: Int, gold: Gold): Option[String] =
    if !admits(account) then Some("卧龙山庄还没开放，请稍后再来")
    else if level < minLevel then Some(s"要 $minLevel 级才能进卧龙山庄")
    else if gold.value < fee.value then Some(s"门票要 ${fee.value} 金币，你的金币不够")
    else None
