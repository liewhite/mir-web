package mir.rules

/**
 * 阵营：玩家和他们的宝宝、人机和它们的宝宝（#1440 / #1542）、野怪、守卫、发狂的怪（和谁都是敌人，原版 CrazyMode）。
 * NPC 不属于任何阵营。人物和随从按站哪一边分（Look.allegiance：有主人看主人那边，没主人看谁在操控，#1709），野怪、守卫、发狂按怪物表和状态分。
 */
enum Side:
  case Players, Bots, Wild, Guards, Crazy

/**
 * a 阵营对 b 阵营的态度（有方向）：
 *  - Hostile：见了就打（自动找目标、范围攻击都算）；
 *  - Provoked：平时不打，b 那边的谁 30 秒内打过 a 就还手（记仇，Hostility.isEnemy 看 Actor.hitBy）；
 *  - Peaceful：不打，挨了打也不还手。
 */
enum Stance:
  case Hostile, Provoked, Peaceful

object Side:
  import Stance.*

  /**
   * 敌我表（#1542：原来散在 Side.attacks、人机判断、守卫记仇几处，合成这一张）。玩家之间的 PK 不在表里，看攻击模式（Look.duel、Pk.allows）；
   * 守卫砍红名、守卫和宝宝、宝宝护主是在表之外按原版补的几条（Look.hostile、Hostility.guardVsPet、Justice.defends）。
   *  - 同阵营不打；发狂的怪和谁都互为敌人；
   *  - 玩家（含宝宝）和野怪、人机互为敌人（人机长得像玩家，算怪，#1440）；
   *  - 守卫：见了野怪就打（不主动找哪些怪另见 GuardKind.huntsWild）；玩家和他们的宝宝打了它才还手
   *    （原版 GuardUnit 认 LastHiter，#1205；守卫和宝宝另看守卫种类 GuardKind.huntsPet）；
   *  - 守卫不打人机一边（没主人的人机和它们的宝宝，挨了打也不还手；用户 12-07 #1721 定：赏金猎人、强盗追人到卫士旁边不被卫士打死）；
   *    雇佣兵有主人、站玩家一边，照玩家算；
   *  - 玩家、野怪、人机都不打守卫（#1217，原版 ObjBase.IsAttackTarget：没主人的怪只认玩家、宝宝；玩家亲手打守卫见 Look.attackable）；
   *  - 野怪和人机互不相干。
   */
  def stance(a: Side, b: Side): Stance = (a, b) match
    case _ if a == b                                     => Peaceful
    case (Crazy, _) | (_, Crazy)                         => Hostile
    case (Guards, Players)                               => Provoked
    case (Guards, Wild)                                  => Hostile
    case (_, Guards)                                     => Peaceful
    case (Players, Wild | Bots) | (Wild | Bots, Players) => Hostile
    case (Wild, Bots) | (Bots, Wild)                     => Peaceful
    case _                                               => Peaceful

  /** a 阵营见了 b 阵营就打 */
  def attacks(a: Side, b: Side): Boolean = stance(a, b) == Hostile

  /** a 阵营挨了 b 阵营的打会还手（见了就打的当然也还手） */
  def retaliates(a: Side, b: Side): Boolean = stance(a, b) != Peaceful

  /**
   * 不碰安全区的阵营：人机一边（没主人的人机和它们的宝宝，#1737）不打安全区里的谁、也不走进安全区；
   * #1740 起对称：它们和别人之间任一方在安全区里就互相打不着（Look.truce）
   * （人机本人走位另见 BotAi.allowed）。原来只在人机挑目标时判，人机的骷髅、神兽是怪身子照样进城打人，
   * 守卫又不打人机一边（#1721），没了兜底。雇佣兵站玩家一边，跟主人进城照宝宝算。
   */
  def shunsSafeZone(s: Side): Boolean = s == Bots

  /** 只把玩家一边（和发狂的怪）当敌人的阵营：找目标时只看玩家一边就够（Hostility.prey） */
  def huntsPlayersOnly(s: Side): Boolean = s == Wild || s == Bots
