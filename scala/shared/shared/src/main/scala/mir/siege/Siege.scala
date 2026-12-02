package mir.siege

import mir.core.{MapId, Millis}
import mir.model.{Banner, GearTier}
import mir.protocol.SiegeView
import mir.rules.SiegeRules

/**
 * 攻沙巴克的裁判（#1441，规则和数在 mir.rules.SiegeRules）：全服同时只有一场，记这场的真人队伍、哪边、开打时刻、谁出局，
 * 按各图报来的人数判胜负。只管账，不碰地图：传送、放人机、清人机由服务端照它的结论做（mir.server.game.SiegeHall）。
 * 世界经 Muster.bannerOf 问「这个人现在站哪边」，出局的人马上没旗。单线程用（服务端游戏线程）。
 */
final class Siege extends mir.world.Muster:
  private var current: Option[Battle] = None

  def battle: Option[Battle] = current
  def running: Boolean       = current.isDefined

  /** 这个人现在站哪边：在这场里、还没出局 */
  def bannerOf(name: String): Option[Banner] = current.filter(b => b.standing(name)).map(_.side)

  /** 开一场；已有一场在打返回 Left */
  def open(side: Banner, people: Vector[String], recruits: Vector[SiegeRules.Recruit], strength: GearTier, now: Millis): Either[String, Battle] =
    if current.isDefined then Left("正在攻城，请稍后")
    else
      val b = Battle(side, people, recruits, strength, now)
      current = Some(b)
      Right(b)

  /** 结束（判出胜负后、或服务端收拾残局）：清掉这场 */
  def close(): Unit = current = None

  /**
   * 推进一步：先按各人此刻的处境定谁出局，再按两张图的活人数判胜负。
   * whereabouts：真人在哪张图、活没活着（不在线为空）；census：每张战场图上带旗活着的人数（真人加人机）。
   */
  def judge(now: Millis, whereabouts: String => Option[(MapId, Boolean)], census: MapId => Map[Banner, Int]): Option[Step] =
    current.map { b =>
      val fallen = b.inPlay.filterNot(n => whereabouts(n).exists((m, alive) => alive && SiegeRules.Battlefield(m)))
      b.out ++= fallen
      val palace = census(SiegeRules.PalaceMap)
      val city   = census(SiegeRules.CityMap)
      def total(s: Banner) = palace.getOrElse(s, 0) + city.getOrElse(s, 0)
      val holding = palace.getOrElse(Banner.Attack, 0) > 0 && palace.getOrElse(Banner.Defend, 0) == 0
      b.holdSince = if holding then b.holdSince.orElse(Some(now)) else None
      val verdict =
        if now - b.startedAt < SiegeRules.GraceMs then None
        else if total(Banner.Attack) == 0 then Some(Verdict(Banner.Defend, "攻方全军覆没"))
        else if total(Banner.Defend) == 0 then Some(Verdict(Banner.Attack, "守方全军覆没"))
        else if b.holdSince.exists(now - _ >= SiegeRules.HoldMs) then Some(Verdict(Banner.Attack, s"攻方在皇宫里站住了 ${SiegeRules.HoldMs / 1000} 秒"))
        else if now >= b.endsAt then Some(Verdict(Banner.Defend, s"守方坚守了 ${b.durationMs / 60_000} 分钟"))
        else None
      val alarm = palace.getOrElse(Banner.Attack, 0) > 0 && !b.alarmed
      if alarm then b.alarmed = true
      Step(fallen, verdict, alarm, Map(Banner.Attack -> total(Banner.Attack), Banner.Defend -> total(Banner.Defend)))
    }

/**
 * 一场：真人站哪边、队员（第一个是队长）、这场的人机名单、队伍实力、开打时刻；出局的人、攻方在皇宫站住的起点、守军回防过没有。
 */
final class Battle(val side: Banner, val people: Vector[String], val recruits: Vector[SiegeRules.Recruit], val strength: GearTier, val startedAt: Millis):
  /** 这一场打多久：开打时按 siege.tsv 的 durationMs 定下，打到一半换表不变（#1586） */
  val durationMs: Long = SiegeRules.DurationMs
  val endsAt: Millis   = startedAt + durationMs
  private[siege] val out = scala.collection.mutable.LinkedHashSet.empty[String]
  private[siege] var holdSince: Option[Millis] = None
  private[siege] var alarmed: Boolean          = false

  def standing(name: String): Boolean = people.contains(name) && !out(name)
  def inPlay: Vector[String]          = people.filter(standing)
  def leader: String                  = people.head

  /** 参战者看到的这一场；counts 是两边此刻活着的人数 */
  def viewFor(counts: Map[Banner, Int]): SiegeView =
    SiegeView(side, endsAt, holdSince.map(_ + SiegeRules.HoldMs), counts.getOrElse(side, 0), counts.getOrElse(side.opposite, 0))

/** 谁赢、为什么 */
final case class Verdict(winner: Banner, why: String)

/** 推进一步的结论：这一步出局的人、判出的胜负（没判出为空）、要不要叫城里的守军回防皇宫（攻方第一次进皇宫时）、两边活着的人数 */
final case class Step(fallen: Vector[String], verdict: Option[Verdict], alarm: Boolean, counts: Map[mir.model.Banner, Int])
