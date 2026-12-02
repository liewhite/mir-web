package mir.server.game

import mir.core.*
import mir.model.Banner
import mir.protocol.{ServerMsg, SiegeView, Tone}
import mir.rules.SiegeRules
import mir.siege.{Battle, Siege, Verdict}
import mir.social.Letter
import mir.world.{BotOrder, Place, SiegeSquad, Watch, World}

import scala.collection.mutable

/**
 * 攻沙巴克在服务端这边（#1441，规则 SiegeRules，记账判胜负 mir.siege.Siege）：报名时核对队伍、算人机配比、把全队传进战场、放人机；
 * 每步按裁判的结论通知出局、叫守军回防、发这一场的样子，判出胜负就清人机收场。只在游戏线程里用。
 * 停服不留这一场：重启后人机没了、谁都没旗（停服快照只拍刷怪点的野怪）。
 */
final class SiegeHall(siege: Siege, maps: Maps):
  /** 一个在线真人：在哪张图的世界、对象编号 */
  final case class Whereabouts(world: World, actor: ActorId)

  /** 每个参战者上次收到的这一场的样子（变了才发） */
  private val shown = mutable.Map.empty[String, Option[SiegeView]]

  /**
   * 队长 me 报名：team 是全队（第一个是队长，没组队为空），locate 找在线的人。成功返回发给全队的消息和要 flush 的图；
   * 不成返回给他看的原因。
   */
  def enlist(me: String, side: Banner, team: Seq[String], locate: String => Option[Whereabouts], now: Millis): Either[String, (Vector[Letter], Set[MapId])] =
    for
      _ <- Either.cond(!siege.running, (), "正在攻城，请稍后")
      _ <- Either.cond(team.nonEmpty, (), "要先组好队，由队长报名攻沙巴克")
      _ <- Either.cond(team.headOption.contains(me), (), "只有队长能报名攻沙巴克")
      found = team.map(n => n -> locate(n).filter(w => w.world.player(w.actor).exists(!_.isDead)))
      missing = found.collect { case (n, None) => n }
      _ <- Either.cond(missing.isEmpty, (), s"${missing.mkString("、")} 不在线或已经死了，报不了名")
      members = found.collect { case (n, Some(w)) => n -> w }.toVector
      strength = SiegeRules.teamStrength(members.map((_, w) => w.world.snapshot(w.actor).fold(Iterable.empty[ItemName])(_.worn.values.map(_.name))))
      recruits = SiegeRules.recruits(members.size, strength)
      city   <- maps.get(SiegeRules.CityMap)
      palace <- maps.get(SiegeRules.PalaceMap)
      battle <- siege.open(side, members.map(_._1), recruits, strength, now)
    yield
      val start = side match
        case Banner.Attack => Place(SiegeRules.CityMap, SiegeRules.AttackStart)
        case Banner.Defend => Place(SiegeRules.PalaceMap, SiegeRules.DefendStart)
      members.foreach((_, w) => w.world.relocate(w.actor, start))
      city.enlistBots(side.opposite, squads(side.opposite, battle))
      System.err.println(s"攻沙巴克开始：${members.map(_._1).mkString("、")}（${side.label}，队伍实力 ${strength.label}档），人机 ${recruits.size} 个：${SiegeRules.mixText(recruits)}")
      val brief = side match
        case Banner.Attack => s"你们是攻方：从城门打进沙巴克皇宫，在皇宫里站住 ${SiegeRules.HoldMs / 1000} 秒（里面没有守方的活人）就赢；${SiegeRules.DurationMs / 60_000} 分钟内拿不下算输。"
        case Banner.Defend => s"你们是守方：守住沙巴克皇宫 ${SiegeRules.DurationMs / 60_000} 分钟就赢；攻方在皇宫里站住 ${SiegeRules.HoldMs / 1000} 秒（里面没有你们的活人）就输。"
      val text = Vector(
        s"攻沙巴克开始！$brief",
        s"这场人机 ${recruits.size} 个：${SiegeRules.mixText(recruits)}（按你们的装备，队伍实力算${strength.label}档）。死了就出局，不掉东西；诱惑来的宝宝先寄存着。"
      )
      val letters = members.flatMap((n, _) => text.map(t => Letter(n, ServerMsg.Notice(t, Tone.System))))
      (letters, members.map(_._2.world.mapId).toSet + city.mapId + palace.mapId)

  /** 人机的组：守方守外围岗位（叫回防时沿路进皇宫），攻方从城门外往皇宫冲；到了皇宫都守着正中。警戒和卧龙山庄、试炼房同一套（#1593），范围见 SiegeRules。 */
  private def squads(bots: Banner, battle: Battle): Vector[SiegeSquad] =
    def watch(guard: Int) = Watch(guard, SiegeRules.HelpRange)
    val inPalace = BotOrder.Hold(SiegeRules.PalaceHeart, watch(SiegeRules.PalaceLeash))
    battle.recruits.groupBy(_.squad).toVector.sortBy(_._1).map { (key, rs) =>
      val members = rs.map(r => r.tier -> r.job)
      bots match
        case Banner.Defend =>
          val post = SiegeRules.Posts(key % SiegeRules.Posts.size)
          val back = BotOrder.March(SiegeRules.fallBack(post), SiegeRules.PalaceMap, watch(SiegeRules.MarchReach), inPalace)
          SiegeSquad(key, members, post, BotOrder.Hold(post, watch(SiegeRules.PostLeash), Some(back)))
        case Banner.Attack =>
          SiegeSquad(key, members, SiegeRules.AttackStart, BotOrder.March(SiegeRules.Approach, SiegeRules.PalaceMap, watch(SiegeRules.MarchReach), inPalace))
    }

  /** 每步（换图处理完之后）：出局、回防、胜负、给参战者发这一场的样子。返回要发的消息。 */
  def step(now: Millis, locate: String => Option[Whereabouts]): Vector[Letter] =
    val whereabouts = (n: String) => locate(n).map(w => (w.world.mapId, w.world.player(w.actor).exists(!_.isDead)))
    val census      = (m: MapId) => maps.opened(m).fold(Map.empty[Banner, Int])(_.census)
    (for
      battle <- siege.battle
      step   <- siege.judge(now, whereabouts, census)
    yield
      val fallen = step.fallen.flatMap { n =>
        System.err.println(s"攻沙巴克：$n 出局")
        shown(n) = None
        Vector(Letter(n, ServerMsg.Notice("你出局了：这一场攻沙巴克不能再回战场。", Tone.Bad)), Letter(n, ServerMsg.Siege(None)))
      }
      // 攻方第一次进皇宫：守外围的人机回防（真人守方不用照做，用户 17:33）
      if step.alarm && battle.side == Banner.Attack then maps.opened(SiegeRules.CityMap).foreach(_.raiseAlarm())
      step.verdict match
        case Some(v) => fallen ++ finish(battle, v)
        case None =>
          val view = battle.viewFor(step.counts)
          fallen ++ battle.inPlay.flatMap { n =>
            Option.when(!shown.get(n).contains(Some(view))) {
              shown(n) = Some(view)
              Letter(n, ServerMsg.Siege(Some(view)))
            }
          }
    ).getOrElse(Vector.empty)

  /** 判出胜负：清掉两张图上的人机，告诉全队（含出局的）结果。 */
  private def finish(battle: Battle, v: Verdict): Vector[Letter] =
    siege.close()
    SiegeRules.Battlefield.foreach(m => maps.opened(m).foreach(_.dismissBots()))
    val won  = v.winner == battle.side
    val text = s"攻沙巴克结束：${v.winner.label}胜（${v.why}）。${if won then "恭喜，你们赢了！" else "你们输了，下次再来。"}"
    System.err.println(s"攻沙巴克结束：${battle.people.mkString("、")}（${battle.side.label}）${if won then "胜" else "负"}，${v.why}")
    shown.clear()
    battle.people.flatMap(n => Vector(Letter(n, ServerMsg.Notice(text, if won then Tone.Good else Tone.Bad)), Letter(n, ServerMsg.Siege(None))))
