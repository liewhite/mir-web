package mir.rules

import mir.tuning.{BotCamp, CampAttitude, Tuning}

/**
 * 阵营：玩家和他们的宝宝（Players）、各个人机阵营和它们的宝宝（Bots，camps.tsv 的名字，#1440 / #1542 / #1743）、野怪、守卫、
 * 发狂的怪（和谁都是敌人，原版 CrazyMode）。
 * NPC 不属于任何阵营。人物和随从按站哪一边分（Look.allegiance：有主人看主人那边，没主人看自己，#1709），野怪、守卫、发狂按怪物表和状态分。
 */
enum Side:
  case Players
  case Bots(camp: String)
  case Wild, Guards, Crazy

/**
 * a 阵营对 b 阵营的态度（有方向）：
 *  - Hostile：见了就打（自动找目标、范围攻击都算）；
 *  - Provoked：平时不打，结了仇就还手（Hostility.provoked：两边都有领头的人的按家算、30 秒内两家谁动过谁，#1865；野怪守卫认 30 秒内最后打它的）；
 *  - Peaceful：不打，挨了打也不还手。
 */
enum Stance:
  case Hostile, Provoked, Peaceful

object Side:
  import Stance.*

  /**
   * 一个人机阵营在表里的样子（现查生效的 camps.tsv）。线上换表不许删阵营（CampTable.swapErrors，#1747），查不到不该有；
   * 万一查不到按 Lost：和谁都互不相干、不进安全区（不打人也不被当成敌人，比随便认成哪个阵营安全）。
   */
  private def camp(c: String): BotCamp = Tuning.current.camps(c).getOrElse(Lost(c))

  private def Lost(c: String): BotCamp = BotCamp(c, CampAttitude.Peaceful, CampAttitude.Peaceful, CampAttitude.Peaceful, shunsSafeZone = true)

  private def of(a: CampAttitude): Stance = a match
    case CampAttitude.Hostile  => Hostile
    case CampAttitude.Provoked => Provoked
    case CampAttitude.Peaceful => Peaceful

  /**
   * 敌我表（#1542：原来散在 Side.attacks、人机判断、守卫记仇几处，合成这一张）。玩家之间的 PK 不在表里，看攻击模式（Look.duel、Pk.allows）；
   * 守卫砍红名、守卫和宝宝、宝宝护主是在表之外按原版补的几条（Look.hostile、Hostility.guardVsPet、Justice.defends）。
   *  - 同阵营不打；发狂的怪和谁都互为敌人；
   *  - 玩家（含宝宝）和野怪互为敌人；
   *  - 守卫：见了野怪就打（不主动找哪些怪另见 GuardKind.huntsWild）；玩家和他们的宝宝打了它才还手
   *    （原版 GuardUnit 认 LastHiter，#1205；守卫和宝宝另看守卫种类 GuardKind.huntsPet）；
   *  - 人机阵营和玩家、野怪、守卫的态度照 camps.tsv（#1743；现在的「人机」：和玩家敌对，不和野怪打，守卫不打它——用户 12-07 #1721 定
   *    赏金猎人、强盗追人到卫士旁边不被卫士打死）；雇佣兵有主人、站玩家一边，照玩家算；不同的人机阵营之间互不相干；
   *  - 谁都不主动打守卫（#1217，原版 ObjBase.IsAttackTarget：没主人的怪只认玩家、宝宝；玩家亲手打守卫见 Look.attackable）。
   */
  def stance(a: Side, b: Side): Stance = (a, b) match
    case (Players, Players) | (Wild, Wild) | (Guards, Guards) | (Crazy, Crazy) => Peaceful
    case (Crazy, _) | (_, Crazy)                   => Hostile
    case (Guards, Players)                         => Provoked
    case (Guards, Wild)                            => Hostile
    case (Guards, Bots(c))                         => of(camp(c).guards)
    case (_, Guards)                               => Peaceful
    case (Players, Wild) | (Wild, Players)         => Hostile
    case (Players, Bots(c))                        => of(camp(c).players)
    case (Bots(c), Players)                        => of(camp(c).players)
    case (Wild, Bots(c))                           => of(camp(c).wild)
    case (Bots(c), Wild)                           => of(camp(c).wild)
    // 同一个人机阵营，或不同的人机阵营之间：都互不相干
    case (Bots(_), Bots(_))                        => Peaceful

  /** a 阵营见了 b 阵营就打 */
  def attacks(a: Side, b: Side): Boolean = stance(a, b) == Hostile

  /** a 阵营挨了 b 阵营的打会还手（见了就打的当然也还手） */
  def retaliates(a: Side, b: Side): Boolean = stance(a, b) != Peaceful

  /**
   * 不碰安全区的阵营（camps.tsv「安全区」写不进的人机阵营，#1743 合成这一个开关；原来 Side、BotAi.allowed、刷雇佣兵的 town 参数三处各写一份）：
   * 不打安全区里的谁、也不走进安全区；#1740 起对称：它们和别人之间任一方在安全区里就互相打不着（Look.truce）。
   * 人机本人和它的骷髅、神兽都按这一条（Placement.walkableFor、BotAi.allowed）。雇佣兵站玩家一边，跟主人进城照宝宝算。
   */
  def shunsSafeZone(s: Side): Boolean = s match
    case Bots(c) => camp(c).shunsSafeZone
    case _       => false

  /**
   * 只把玩家一边（和发狂的怪）当敌人的阵营：找目标时只看玩家一边就够（Hostility.prey）。
   * 野怪：没有哪个人机阵营和野怪有往来（敌对或还手）时；人机阵营：它和野怪互不相干时。
   */
  def huntsPlayersOnly(s: Side): Boolean = s match
    case Wild    => Tuning.current.camps.rows.forall(_.wild == CampAttitude.Peaceful)
    case Bots(c) => camp(c).wild == CampAttitude.Peaceful
    case _       => false
