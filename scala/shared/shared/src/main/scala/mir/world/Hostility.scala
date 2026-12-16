package mir.world

import mir.core.ActorId
import mir.model.PetMode
import mir.protocol.Look
import mir.rules.Side

/**
 * 敌我：谁能打谁，以及给怪找最近的敌人。#1542 起由三块拼成：阵营对阵营查表（Side.stance，按外观判断、和客户端共用
 * Look.hostile）+ 记仇（#1865 起有领头的人的按家结仇 Houses，野怪守卫认最后打它的）+ 攻击模式（PK，Justice）；
 * 守卫和宝宝、宝宝护主是按原版补的两条（guardVsPet、petDefends）。
 * 能打（isEnemy）和主动去找着打（seeks）分开：随从主动找谁跟着领头的人的差事（Houses.followerWants），野怪守卫照原版见了敌人就打。
 */
final class Hostility(w: World):
  /**
   * 本次 tick 开始时玩家一边的对象（玩家、宝宝）。野怪只会把它们当敌人（Side.attacks），找敌人时只看这些，
   * 不用每只怪都把全图上千只怪扫一遍。发狂的怪不算：野怪不会主动去找它，只在挨了它的打时还手。
   */
  private var prey: Vector[Actor] = Vector.empty

  private def side(a: Actor): Option[Side] = a.look.side(w.catalog.isGuard)

  /** 每次 tick 开头重新收一遍 prey。 */
  private[world] def refresh(): Unit =
    prey = w.eachActor.filter(a => side(a).contains(Side.Players)).toVector

  /**
   * a 能不能打 b（自动找目标、范围攻击、挨打还手都按它，有方向；随从主动去找着打另看 seeks）：都活着、不是同一个、a 的阵营见了 b 的阵营就打
   * （敌我表 Side.stance：野怪不打守卫，所以挨了守卫的打也不还手，同原版 AnimalObject.Struck → IsProperTarget），埋着的、石像打不到；
   * 表里「挨打才还手」的（守卫对玩家、人机）结了仇就是敌人（provoked：守卫认 Grudge.Ms 内最后打它的，原版 GuardUnit.IsProperTarget 认 LastHiter；
   * 有领头的人的两家之间按家结仇，#1865）；
   * 守卫和宝宝之间另看 guardVsPet（#1216）；守卫砍红名在 Look.hostile；宝宝护主打别的玩家和他的宝宝看 Justice.defends（#1225）。
   * 玩家之间不算敌人（自动还手、自动找怪不会去打人），PK 算在 harms 里。同一个人的（kin：主人和它的宝宝、兄弟宝宝）一律不是敌人；
   * 队友之间看主人的攻击模式（#1438，宝宝护主 Justice.defends 里算）。
   * 宝宝不打被定住（诱惑之光、困魔咒）的怪（#1385，原版 IsAttackTarget 宝宝分支 `if BaseObject.m_boHolySeize then Result:=False`），
   * 找目标、追旧目标、范围攻击都按这条，免得把正在诱惑的怪打醒。
   * 主人把宝宝设成休息（#1386，原版同一分支 `if m_Master.m_boSlaveRelax then Result:=False`）时宝宝谁都不打：
   * 不找目标、旧目标丢掉、挨打也不还手。
   */
  def isEnemy(a: Actor, b: Actor): Boolean =
    alive(a, b) && !kin(a, b) && !petHolds(a, b) && !spares(a, b) &&
      (Look.hostile(a.look, b.look, w.catalog.isGuard) || provoked(a, b) || guardVsPet(a, b) || petDefends(a, b))

  /**
   * 安全区停战（Look.truce）：一方是人机一边（Side.shunsSafeZone，#1737），任一方站在安全区里就互相打不着
   * （#1740 起对称：城里的玩家、宝宝、雇佣兵也打不着城外的人机）。自动找目标、范围攻击、还手、亲手打都不算。
   */
  private def spares(a: Actor, b: Actor): Boolean =
    Look.truce(w.mapId, a.look, a.cell, b.look, b.cell, w.catalog.isGuard)

  /** a 的阵营不碰安全区：不打安全区里的、自己走路也不进去（Placement.walkableFor） */
  private[world] def shunsSafeZone(a: Actor): Boolean = side(a).exists(Side.shunsSafeZone)

  /** a 是随从（宝宝、有主人的人机，#1709），而且主人让它休息、或 b 被定住了 */
  private def petHolds(a: Actor, b: Actor): Boolean =
    a.master.isDefined && (resting(a) || b.statuses.has(StatusKind.Seized))

  /** 主人把随从设成了休息（#1386）；主人不在本图算进攻 */
  private[world] def resting(f: Actor): Boolean =
    f.master.flatMap(w.player).exists(_.petMode == PetMode.Rest)

  /**
   * a 的攻击会不会伤到 b：敌人，加上 PK（#1225，Justice.duel：玩家打玩家、宝宝，双方都在安全区外、攻击模式允许）。
   * 范围攻击（半月、火墙、冰咆哮……）按它筛：队友、自己的宝宝伤不伤得到看攻击模式（#1438，全体模式下半月会稍上队友，同原版）。
   */
  def harms(a: Actor, b: Actor): Boolean =
    isEnemy(a, b) || (alive(a, b) && w.justice.duel(a, b))

  /**
   * 自己人：a、b 背后的玩家（自己，或宝宝在本图的主人）是同一个人或同一队。自动打怪认队友抢到的怪、自动治疗挑对象用。
   * 不管能不能打：#1274 时它曾让同队无条件互不伤害，11-29 #1438 改成看攻击模式（Pk.allows）。
   */
  def allied(a: Actor, b: Actor): Boolean =
    (for
      oa <- w.retinue.ownerOf(a)
      ob <- w.retinue.ownerOf(b)
    yield oa.id == ob.id || w.company.mates(oa.charName).contains(ob.charName)).getOrElse(false)

  /** 一家人（Houses，#1865）：有领头的人、而且是同一个（主人和它的随从、同一主人的随从）。 */
  private def kin(a: Actor, b: Actor): Boolean =
    w.houses.headed(a) && w.houses.of(a) == w.houses.of(b)

  /**
   * a 能不能亲手打选中的 b：harms，或者是玩家打守卫（Look.attackable）；安全区停战（spares）的一律不行。
   * 所有攻击最终都过这一关（Vitals.strike）。
   */
  def canAttack(a: Actor, b: Actor): Boolean =
    !spares(a, b) && (harms(a, b) || (alive(a, b) && Look.attackable(a.look, b.look, w.catalog.isGuard)))

  /** 护主（Justice.defends）：a 是随从（宝宝、有主人的人机） */
  private def petDefends(a: Actor, b: Actor): Boolean =
    a.master.isDefined && w.justice.defends(a, b)

  private def alive(a: Actor, b: Actor): Boolean = !a.dead && !b.dead && a.id != b.id

  /**
   * a 的阵营挨了 b 的阵营的打会还手（Side.retaliates），而且结了仇：两边都有领头的人的按家算（Houses.feud，#1865：
   * Grudge.Ms 内两家谁动过谁）；野怪、守卫照原版只认最后打它的那个（LastHiter）。
   */
  private def provoked(a: Actor, b: Actor): Boolean =
    (for sa <- side(a); sb <- side(b) yield Side.retaliates(sa, sb)).getOrElse(false) &&
      (if w.houses.headed(a) && w.houses.headed(b) then w.houses.feud(a, b) else a.hitRecentlyBy(b.id, w.now))

  /**
   * m 会不会主动去找 t 打（找目标、追着旧目标都看，在 isEnemy 之外）：随从跟着领头的人的差事（Houses.followerWants，#1865：
   * 玩家的宝宝不再见了人机就打、结了仇才打；人机的宝宝只打主人能打的）；没主人的（野怪、守卫）照原版见了敌人就打。
   */
  private[world] def seeks(m: Actor, t: Actor): Boolean =
    m.master.isEmpty || w.houses.followerWants(m, t)

  /** m 看得见 t：t 没隐身（隐身术、隐身戒指），或 m 是能看穿隐身的怪；不是怪的（人机）都看得见（原版隐身只骗怪，#1561）。 */
  private[world] def sees(m: Actor, t: Actor): Boolean = m match
    case mon: Monster => mon.defn.seesInvisible || !w.conditions.invisible(t)
    case _            => true

  /**
   * range 格以内最近的、会主动去打的敌人（怪看不见隐身的，除非能看穿隐身）；远近按曼哈顿距离比（原版 SearchTarget），一样近的取先遍历到的。
   * 先把范围内的按远近稳定排序、从近往远找第一个合格的（#1869）：结果和「合格的里取最近」一样，但敌我判断（要拼外观、查表）
   * 只做到找到为止，人多扎堆时不用对身边每个人都判一遍。
   */
  private[world] def nearestEnemy(m: Actor, range: Int): Option[Actor] =
    val candidates = if side(m).exists(Side.huntsPlayersOnly) then prey.iterator.filter(w.present) else w.eachActor
    candidates
      .filter(a => m.cell.chebyshev(a.cell) <= range)
      .toVector
      .sortBy(a => m.cell.manhattan(a.cell))
      .find(a => sees(m, a) && isEnemy(m, a) && !ignoredByGuard(m, a) && seeks(m, a))

  /**
   * 守卫和宝宝（#1216，阵营上宝宝跟玩家一边，这里按原版补上）：
   *  - 守卫打玩家一边的宝宝看守卫种类（GuardKind.huntsPet：卫士、带刀护卫见了就砍，弓箭守卫不打）；人机的宝宝不打（守卫不打人机一边，Side.stance）；
   *  - 随从（宝宝、有主人的人机，#1709）打守卫：守卫正打着它主人或主人的任何一个随从（原版 IsAttackTarget：BaseObject.m_TargetCret = m_Master
   *    或 m_TargetCret.m_Master = m_Master），所以挨砍的宝宝会还手，旁边的同主人宝宝也会围上去。
   */
  private def guardVsPet(a: Actor, b: Actor): Boolean = (a, b) match
    case (g: Monster, pet: Monster) if pet.master.isDefined && side(pet).contains(Side.Players) =>
      g.defn.guard.exists(_.huntsPet(pet.defn.guardPrey, targetsMe = pet.target.contains(g.id)))
    case (f, g: Monster) if g.isGuard && f.master.isDefined =>
      f.master.exists(owner => g.target.flatMap(w.actor).exists(t => t.id == owner || t.master.contains(owner)))
    case _ => false

  /**
   * 守卫不去找的野怪（GuardKind.huntsWild 按那种怪的「守卫主动打」：卫士、带刀护卫只找原版 Race ≥ 80 的，鸡鹿羊狼练功师不找；
   * 弓箭守卫不找鸡鹿羊）；它们先动手打了守卫（记仇）照样还手。宝宝归 guardVsPet 管。
   */
  private def ignoredByGuard(g: Actor, a: Actor): Boolean = (g, a) match
    case (gm: Monster, am: Monster) if am.master.isEmpty =>
      gm.defn.guard.exists(k => !k.huntsWild(am.defn.guardPrey)) && !g.hitRecentlyBy(a.id, w.now)
    case _ => false
