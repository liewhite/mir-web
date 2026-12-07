package mir.world

import mir.core.*
import mir.model.{GearTier, ItemInstance, Job}
import mir.protocol.Tone
import mir.rules.{Drugs, Rng, TrialRules}

import scala.collection.mutable

/**
 * 进试炼房的凭证（#1515）：挑战哪一档、对手什么职业、到什么时刻为止。盟重试炼使者收了门票后挂在挑战者身上，
 * 随 Carried 带进试炼房；在房里时也进角色存档（CharacterData.trial）：掉线、停服后限时内重连回到房里重新开打（#1516），
 * 限时照算。离开试炼房（回城卷、死、超时、打赢送走）就没了。
 */
final case class TrialPass(tier: GearTier, foe: Job, until: Millis)

object TrialPass:
  given zio.json.JsonCodec[TrialPass] = zio.json.DeriveJsonCodec.gen

/** 挑战者怎么离开试炼房这张图（Roster 告诉 Trials） */
enum TrialExit:
  /** 走了：回城卷、死后回城复活、被送回盟重 */
  case Moved
  /** 下线：掉线、切后台被断、顶号、停服 */
  case Dropped

/** 一场试炼怎么收场（日志用） */
enum TrialResult(val label: String):
  case Won      extends TrialResult("胜")
  case Lost     extends TrialResult("败（死在房里）")
  case TimedOut extends TrialResult("超时")
  case Quit     extends TrialResult("中途离开（回城卷）")
  /** 掉线：房间和凭证留到限时结束，限时内重连回房重新开打（#1516） */
  case Dropped  extends TrialResult("掉线（限时内重连回房重打）")

/**
 * 试炼房的门房（#1515）：试炼房一间一张图、同时只给一个挑战者，挑哪间空着要看全部试炼房，跨图，归服务端（TrialRooms 一份全服共用）；
 * 世界只问「给我一间空的」「这间我在用」「我走了」。时刻都是服务端统一的时钟。
 */
trait TrialDesk:
  /** 挑一间空着的试炼房给 name 占到 until；都满了为 None */
  def book(name: String, until: Millis, now: Millis): Option[MapId]
  /** name 带着凭证进了 room：记成他在用（重启后带凭证回来时补记）；别人正占着为 false */
  def hold(room: MapId, name: String, until: Millis, now: Millis): Boolean
  /** name 离开了 room：空出来（不是他占着的不动） */
  def release(room: MapId, name: String): Unit

object TrialDesk:
  /** 没有试炼房（测试、没给试炼房的场合） */
  val Closed: TrialDesk = new TrialDesk:
    def book(name: String, until: Millis, now: Millis): Option[MapId]              = None
    def hold(room: MapId, name: String, until: Millis, now: Millis): Boolean     = false
    def release(room: MapId, name: String): Unit                                  = ()

/** 全服的试炼房登记（服务端、本机模式各一份，只在游戏线程里用）：每间记谁占着、占到几时；过了时刻的算空（防止漏记离开永远占着）。 */
final class TrialRooms(rooms: Vector[MapId]) extends TrialDesk:
  private val held = mutable.Map.empty[MapId, (String, Millis)]

  private def free(r: MapId, now: Millis): Boolean = held.get(r).forall(_._2 <= now)

  def book(name: String, until: Millis, now: Millis): Option[MapId] =
    rooms.find(free(_, now)).map { r =>
      held(r) = (name, until)
      r
    }

  def hold(room: MapId, name: String, until: Millis, now: Millis): Boolean =
    val mine = free(room, now) || held.get(room).exists(_._1 == name)
    if mine then held(room) = (name, until)
    mine

  def release(room: MapId, name: String): Unit =
    if held.get(room).exists(_._1 == name) then held.remove(room): Unit

  /** 现在有几间在用（测试看） */
  def busy(now: Millis): Int = rooms.count(!free(_, now))

/**
 * 一张试炼房里的这一场（#1515，规则 TrialRules）：挑战者带凭证进来就放对手人机，限时到了、打赢后 LeaveMs 送回盟重，
 * 挑战者离开（回城卷、死了回城复活）就收场：清掉人机、空出房间。限时内活着掉线的（#1516，用户 12-01 定「怎么简单怎么做」）
 * 也清掉人机，但房间和凭证留着，限时内重连回来对手满血重刷、重新开打，限时照旧。没带凭证进来的（凭证已过期、已收场）直接送回盟重。
 * 不是试炼房的图什么也不做。
 */
final class Trials(w: World):
  private given Rng = w.rngOf

  private final class Bout(val challenger: Player, val pass: TrialPass):
    var wonAt: Option[Millis] = None
    var warned                = false
    /** 挑战者死过（回城复活时已经活了，收场时据此记「败」） */
    var fell                  = false

  private var bout: Option[Bout] = None

  private def isRoom: Boolean = w.mapDef.has(mir.data.MapFlag.Trial)

  /** 打完送回的那张图的名字（maps.tsv「试炼出口」），说明用 */
  private def exitTitle: String = w.catalog.map(TrialRules.ExitMap).fold("城里")(_.title)

  private def sendOut(p: Player): Unit = w.roster.transfer(p, Place(TrialRules.ExitMap, TrialRules.ExitAt))

  /** 真人进了本图（Roster.place 最后调）：试炼房里开打或送走；别的图上把凭证扔掉。 */
  private[world] def arrive(p: Player): Unit =
    val pass = p.trial
    if !isRoom then p.trial = None
    else
      // 那一档换表后不开了（trial.tsv 删了那行）也当结束
      pass.flatMap(t => TrialRules.tierOf(t.tier).map(t -> _))
        .filter((t, _) => w.now < t.until && w.desk.hold(w.mapId, p.charName, t.until + TrialRules.HoldGraceMs, w.now)) match
        case Some((t, rules)) => begin(p, t, rules)
        case None =>
          p.trial = None
          w.out.notice(p, s"这一场试炼已经结束，送你回$exitTitle。", Tone.System)
          sendOut(p)

  private def begin(p: Player, t: TrialPass, rules: mir.tuning.TrialTier): Unit =
    w.bots.dismissTrial()
    w.bots.challenge(rules.foe(t.foe), t.foe, p.level, TrialRules.FoeAt)
    bout = Some(Bout(p, t))
    val left = ((t.until - w.now) + 59_999) / 60_000 max 1 // 向上取整：刚进房时说「10 分钟」
    w.out.notice(p, s"试炼开始：对手是${t.tier.label}档${t.foe.label}人机，打倒它就赢。限时约 $left 分钟，${Drugs.at(w.mapDef).inRoom}；用回城卷可以随时认输离开。", Tone.System)

  /** 每次 tick：快到时提醒，到时送走（死着的先回城复活），打赢的过 LeaveMs 送走。 */
  private[world] def run(): Unit = bout.foreach { b =>
    val p = b.challenger
    if !w.present(p) then close(b) // 离开时 left 已收场；这里只防漏
    else
      if p.dead then b.fell = true
      b.wonAt match
        case Some(at) => if w.now >= at + TrialRules.LeaveMs then sendOut(p)
        case None =>
          if w.now >= b.pass.until then
            w.out.notice(p, s"试炼时间到了，没分出胜负，送你回$exitTitle（门票不退）。", Tone.Bad)
            if p.dead then w.vitals.revivePlayer(p) else sendOut(p)
          else if !b.warned && b.pass.until - w.now <= TrialRules.WarnMs then
            b.warned = true
            w.out.notice(p, s"试炼还剩 ${TrialRules.WarnMs / 1000} 秒。", Tone.Bad)
  }

  /**
   * 对手人机倒下了（Bots.slain 调）：挑战者活着就算赢，spoil 照档表和人机爆率表给他经验、掉东西（#1658，和卧龙山庄的人机一样：
   * 祝福油直接进包裹，装备掉在尸体旁、带他的掉落保护），返回掉出的物品；没算赢（挑战者已死、不在房里）什么都不给。
   */
  private[world] def foeDown(spoil: Player => Vector[ItemInstance]): Vector[ItemInstance] =
    bout.filter(b => b.wonAt.isEmpty && !b.challenger.dead && w.present(b.challenger)).fold(Vector.empty[ItemInstance]) { b =>
      val p = b.challenger
      b.wonAt = Some(w.now)
      val got   = spoil(p)
      val names = got.map(_.name).toList
      val what  = if names.isEmpty then "" else s"掉出：${names.map(_.value).mkString("、")}（没进包裹的在对手尸体旁，记得捡）。"
      w.out.notice(p, s"试炼胜利！$what${TrialRules.LeaveMs / 1000} 秒后送你回$exitTitle。", Tone.Good)
      w.out.chronicle(Chronicle.TrialEnded(p.charName, b.pass.tier, b.pass.foe, TrialResult.Won, names))
      got
    }

  /**
   * 真人离开本图（换图、下线；Roster 在取存档前调）：他是挑战者就收场。限时内活着掉线的记「掉线」，
   * 凭证留在身上（随存档存下）、房间不空出；别的情况凭证扔掉、房间空出。
   */
  private[world] def left(p: Player, how: TrialExit): Unit =
    val ending = bout.filter(_.challenger eq p).map { b =>
      val result =
        if b.wonAt.isDefined then None
        else if p.dead || b.fell then Some(TrialResult.Lost)
        else if w.now >= b.pass.until then Some(TrialResult.TimedOut)
        else if how == TrialExit.Dropped then Some(TrialResult.Dropped)
        else Some(TrialResult.Quit)
      b -> result
    }
    val resumable = ending.exists(_._2.contains(TrialResult.Dropped))
    if isRoom && !resumable then p.trial = None
    ending.foreach { (b, result) =>
      if resumable then pause(b) else close(b)
      result.foreach(r => w.out.chronicle(Chronicle.TrialEnded(p.charName, b.pass.tier, b.pass.foe, r, Nil)))
    }

  /** 收场：清掉对手人机（连宝宝）、空出房间 */
  private def close(b: Bout): Unit =
    pause(b)
    w.desk.release(w.mapId, b.challenger.charName)

  /** 挑战者掉线：清掉对手人机，房间还给他留着（登记到限时 + HoldGraceMs 自己过期） */
  private def pause(b: Bout): Unit =
    w.bots.dismissTrial()
    bout = None
