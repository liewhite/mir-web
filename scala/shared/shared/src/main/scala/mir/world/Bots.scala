package mir.world

import mir.core.*
import mir.model.*
import mir.rules.{BotSquads, Claim, Rates, Rng, Ward}

import scala.collection.mutable

/**
 * 人机（#1440，规则和用户定的数在 mir.rules.BotSquads，打法在 BotAi）：本图的人机位、刷出与重刷、挨打归属、死了给经验掉装备。
 * 人机是 Player（pilot = Bot），放在对象表里和真人一样走、打、放技能；这里只管它们的生老病死和组。
 * 两种来路：大厅开图时刷的（open，死了重刷；11-29 起大厅不开）；攻沙巴克放的（enlist，#1441：带旗、死了不重刷、
 * 往皇宫冲的从皇宫门换到皇宫那张图 → Outbox.botsLeaving → 目的地图 admit）。
 */
final class Bots(w: World):
  private given Rng = w.rngOf

  /**
   * 一个人机位：现在占着它的人机（死了的尸体也算，直到清掉），空着时什么时候重刷（不重刷的为空）；spoils：死了给什么；
   * level：刷出来几级（试炼房跟挑战者一样，别的照 bots.tsv 那一档）
   */
  private final class Seat(val slot: BotSquads.Slot, val squad: Squad, val spoils: Spoils, val level: Int):
    def this(slot: BotSquads.Slot, squad: Squad) = this(slot, squad, Spoils.Worn, slot.rules.level)
    var bot: Option[Player]          = None
    var respawnAt: Option[Millis]    = None
    var corpseGoneAt: Option[Millis] = None

  private val squads = mutable.ArrayBuffer.empty[Squad]
  private val seats  = mutable.ArrayBuffer.empty[Seat]
  private val byBot = mutable.Map.empty[ActorId, Seat]

  /** 人机在想什么（BotAi 用） */
  private[world] val minds = mutable.Map.empty[ActorId, BotMind]

  /** 进图落点：别的图传进来的门的落点、传送菜单的落点（门口缓冲区以它们为中心） */
  private lazy val doors: Vector[Cell] = BotSquads.doors(w.catalog.data, w.mapId)

  private def fromDoor(c: Cell): Int = BotSquads.fromDoor(doors, c)

  /** 这格在门口保护区里：站在这里的玩家人机不打 */
  private[world] def sheltered(c: Cell): Boolean = fromDoor(c) <= BotSquads.DoorSafe

  /** 人机不进的格子（保护区再外加一个技能射程） */
  private[world] def keepsOut(c: Cell): Boolean = fromDoor(c) <= BotSquads.DoorKeepOut

  /** 本图有攻沙巴克的人机（活的或还没清掉的尸体）：没真人也要推进（World.awake） */
  private[world] def enlisted: Boolean = squads.exists(_.side.isDefined) && seats.exists(_.bot.isDefined)

  /** 开图：放上这张图的人机位（BotSquads.slots）。 */
  private[world] def open(): Unit = deploy(BotSquads.slots(w.mapId))

  /** 放一批大厅人机位：每组挑一块离落点远、和已有各组分开的地盘，组里的人刷在那里，死了重刷。 */
  private[world] def deploy(slots: List[BotSquads.Slot]): Unit =
    val fresh = slots.map(_.squad).distinct.map(k => Squad(k, None, BotOrder.Roam))
    fresh.foreach { q =>
      val taken = (squads ++ fresh).flatMap(_.home)
      val candidates = Iterator.continually(randomCell()).take(200).flatten.toVector
      val far = candidates.filter(fromDoor(_) >= BotSquads.HomeMinFromDoor)
      q.home = (if far.nonEmpty then far else candidates).maxByOption(c => taken.map(_.chebyshev(c)).minOption.getOrElse(0))
    }
    squads ++= fresh
    val added = slots.map(s => Seat(s, fresh.find(_.key == s.squad).get))
    seats ++= added
    added.foreach { s =>
      s.respawnAt = Some(Millis.zero)
      s.squad.home.orElse(randomCell()).foreach(spawn(s, _))
    }

  /**
   * 攻沙巴克（#1441）放一批人机：每组在 at 附近刷出，带旗 side，按 order 打（守岗或往皇宫冲）；死了不重刷。
   */
  private[world] def enlist(side: Banner, list: Vector[SiegeSquad]): Unit =
    list.foreach { sq =>
      val q = squadFor(sq.key, side, sq.order)
      q.home = Some(sq.at)
      sq.recruits.foreach { (tier, job) =>
        val s = Seat(BotSquads.Slot(tier, sq.key, job), q)
        seats += s
        spawn(s, sq.at)
      }
    }

  private def squadFor(key: Int, side: Banner, order: BotOrder): Squad =
    squads.find(q => q.key == key && q.side.contains(side)).getOrElse {
      val q = Squad(key, Some(side), order)
      squads += q
      q
    }

  /** 别的图冲过来的人机（#1441）：照它走时的样子（血、蓝、药、宝宝、状态）在落点放下，归进本图同号的组，按 t.next 打 */
  private[world] def admit(t: BotTransfer): Unit =
    val q = squadFor(t.slot.squad, t.side, t.next)
    q.order = t.next
    q.home = q.home.orElse(BotOrder.anchor(t.next)).orElse(Some(t.data.place.cell))
    val p = w.roster.place(t.data, t.carried, Pilot.Bot)
    p.banner = Some(t.side)
    p.attackMode = AttackMode.All
    p.pets.flatMap(w.actor).foreach(_.banner = p.banner)
    val s = Seat(t.slot, q)
    s.bot = Some(p)
    seats += s
    byBot(p.id) = s
    minds(p.id) = BotMind(w.now)

  /**
   * 试炼房（#1515）放对手：一个 tier 档、job 职业、level 级（和挑战者同级，用户 12-01 #1519）的人机，刷在 at 附近、
   * 在那一带转、见人就打；死了不重刷，不给经验、不掉身上的装备，由 Trials 发试炼的奖励。
   */
  private[world] def challenge(tier: GearTier, job: Job, level: Int, at: Cell): Unit =
    val q = Squad(0, None, BotOrder.Roam)
    q.home = Some(at)
    squads += q
    val s = Seat(BotSquads.Slot(tier, 0, job), q, Spoils.Trial, level)
    seats += s
    spawn(s, at)

  /** 试炼收场：对手人机连宝宝清掉 */
  private[world] def dismissTrial(): Unit =
    val gone = seats.filter(_.spoils == Spoils.Trial)
    gone.foreach(s => s.bot.foreach(clear))
    seats --= gone
    squads.filterInPlace(q => seats.exists(_.squad eq q))

  /** 攻沙巴克打完：这场的人机（带旗的）连宝宝清掉 */
  private[world] def dismiss(): Unit =
    val gone = seats.filter(_.squad.side.isDefined)
    gone.foreach(s => s.bot.foreach(clear))
    seats --= gone
    squads.filterInPlace(_.side.isEmpty)

  /** 攻方进了皇宫：守岗的组改成沿路回防皇宫（用户 11-29 17:33） */
  private[world] def fallBack(): Unit =
    squads.foreach { q =>
      q.order match
        case BotOrder.Hold(post, _, Some(retreat)) =>
          q.order = retreat
          q.focus = None
        case _ => ()
    }

  /** 每次 tick：尸体到点清掉（连它的宝宝），空位到点重刷（大厅的）。 */
  private[world] def run(): Unit = seats.toVector.foreach { s =>
    s.corpseGoneAt.filter(_ <= w.now).foreach { _ =>
      s.bot.foreach(clear)
      s.bot = None
      s.corpseGoneAt = None
      if s.respawnAt.isEmpty then seats -= s
    }
    if s.bot.isEmpty && s.respawnAt.exists(w.now >= _) then randomCell().foreach(spawn(s, _))
  }

  private[world] def think(p: Player): Unit =
    for
      seat <- byBot.get(p.id)
      mind <- minds.get(p.id)
    do
      BotAi.think(w, p, mind, seat.squad, mates(seat.squad))
      breach(p, seat)

  /** 往别的图冲的组（BotOrder.March）：走到通往那张图的门旁边就过去（#1441 从盟重进皇宫） */
  private def breach(p: Player, seat: Seat): Unit = seat.squad.order match
    case BotOrder.March(_, to, _, next) if !p.dead && w.present(p) =>
      w.catalog.routesByMap.getOrElse(w.mapId, Nil).find(r => r.to == to && r.at.chebyshev(p.cell) <= 1).foreach { r =>
        val data = w.roster.snapshot(p).copy(place = mir.world.Place(r.to, r.target))
        val carried = w.roster.carriedOf(p.id).getOrElse(Carried())
        w.out.sound(p.cell, Sounds.spaceOut)
        w.out.botLeaves(BotTransfer(data, carried, seat.slot, seat.squad.side.getOrElse(Banner.Attack), next))
        clear(p)
        seats -= seat
      }
    case _ => ()

  /** 同组活着、在图上的人机（含自己） */
  private def mates(q: Squad): Vector[Player] =
    seats.iterator.filter(_.squad eq q).flatMap(_.bot).filter(b => !b.dead && w.present(b)).toVector

  /** 本图人机的组（测试、BotAi 看） */
  private[world] def squadOf(p: Player): Option[Squad] = byBot.get(p.id).map(_.squad)

  /** 人机挨了 by（背后的玩家）打：照怪的归属规则（Claim，先打者归属）记下经验和掉落归谁 */
  private[world] def struck(p: Player, by: Player): Unit =
    if !by.isBot then minds.get(p.id).foreach(m => m.claim = Some(Claim.struck(heldClaim(m).map(_._1), by.id, w.now)))

  private def heldClaim(m: BotMind): Option[(Claim, Player)] =
    m.claim.filter(_.freshAt(w.now)).flatMap(c => w.player(c.owner).filter(o => !o.dead && !o.isBot).map(c -> _))

  /**
   * 人机死了（Vitals.kill 调）：归属者拿经验（BotSquads 定的数，已含倍率；照打怪经验分给附近队友）、身上每件装备按档位概率掉地上
   * （带归属者的掉落保护）；尸体照怪的时长留着，大厅的 BotSquads.RespawnMs 后在图上随机一处重刷，攻沙巴克的不重刷。
   */
  private[world] def slain(p: Player): Unit =
    byBot.get(p.id).foreach { seat =>
      val tier  = seat.slot.rules
      val owner = minds.get(p.id).flatMap(heldClaim).map(_._2)
      w.grid.vacate(p)
      seat.spoils match
        case Spoils.Worn =>
          owner.foreach { o =>
            w.vitals.killExp(o, tier.exp)
            val ward = Some(Ward(o.charName, w.now + Rates.lootWardMs))
            p.worn.toList.sortBy(_._1.ordinal).foreach { (_, it) =>
              if BotSquads.drops(tier) then w.dropAt(p.cell, Loot.Item(it), ward)
            }
          }
        case Spoils.Trial => w.trials.foeDown()
      minds.get(p.id).foreach(_.claim = None)
      seat.corpseGoneAt = Some(w.now + World.CorpseMs)
      seat.respawnAt = seat.respawnAt.map(_ => w.now + BotSquads.RespawnMs)
    }

  /** 尸体清掉、换图：人和它的宝宝离开本图 */
  private def clear(p: Player): Unit =
    p.pets.flatMap(w.actor).foreach(w.remove)
    if w.present(p) then w.remove(p)
    byBot.remove(p.id): Unit
    minds.remove(p.id): Unit

  /** 图上随机一格能站的（这张图不许随机传送，人机照样随机刷）、不在安全区、不在传送点上 */
  private def randomCell(): Option[Cell] =
    val rng = w.rngOf
    Iterator.fill(300)(Cell(rng.random(w.terrain.width), rng.random(w.terrain.height)))
      .find(c => w.grid.canSettle(c) && BotAi.allowed(w, c))

  /** 在 near 附近刷出这个位的人机：穿一身本档本职业的装备、带药、学会技能，满血满蓝；攻沙巴克的带上组的旗。 */
  private def spawn(s: Seat, near: Cell): Unit =
    val rng  = w.rngOf
    val cell = w.freeCellNear(near, 6).filter(BotAi.allowed(w, _)).getOrElse(near)
    val sex  = if rng.random(2) == 0 then Sex.Male else Sex.Female
    val slot = s.slot
    val p    = Player(w.newActorId(), slot.name, slot.job, sex, 1 + rng.random(2), cell, Dir.fromCode(rng.random(8)), w.now, Pilot.Bot)
    p.level = s.level
    BotSquads.outfit(slot.tier, slot.job, sex).foreach((place, name) => w.newItem(name).foreach(p.worn(place) = _))
    // 不能用药的图（试炼房，#1515）不带药，只带道士的符和药粉
    BotSquads.supplies(slot.rules, slot.job, drugs = !w.mapDef.has(mir.data.MapFlag.NoDrug)).zipWithIndex.foreach { case ((name, count), i) =>
      if i < p.bag.length then p.bag(i) = w.newItem(name).map(_.copy(count = count))
    }
    p.skills ++= BotSquads.skills(slot.job).filter(sk => w.catalog.skill(sk.id).isDefined).map(sk => LearnedSkill(sk.id, BotSquads.SkillLevel, 0, None))
    p.longHitOn = true
    p.attackMode = AttackMode.All
    p.banner = s.squad.side
    w.vitals.restore(p, Hp(Int.MaxValue), Mp(Int.MaxValue))
    w.enter(p)
    w.out.sound(p.cell, Sounds.spaceIn)
    s.bot = Some(p)
    s.corpseGoneAt = None
    byBot(p.id) = s
    minds(p.id) = BotMind(w.now)

/**
 * 一组人机怎么打（#1441 加，大厅的是 Roam）：
 *  - Roam：回自己的地盘（Squad.home）闲逛，见人就打（大厅）；
 *  - Hold：守岗位 post，只打离岗 leash 格以内的敌人，没目标回岗；retreat 是叫回防时改成的打法（守外围的人机，用户 17:33）；
 *  - March：沿路点一边打身边 reach 格内的敌人一边往前冲，走到通往 to 那张图的门旁边就过去，到了那边按 next 打（攻方冲皇宫、守军回防）。
 */
enum BotOrder:
  case Roam
  case Hold(post: Cell, leash: Int, retreat: Option[BotOrder] = None)
  case March(waypoints: List[Cell], to: MapId, reach: Int, next: BotOrder)

object BotOrder:
  /** 这种打法没目标时回哪儿（Roam 的地盘另挑） */
  def anchor(o: BotOrder): Option[Cell] = o match
    case Hold(post, _, _) => Some(post)
    case _                => None

/** 人机死了给什么：Worn 照 #1440 给归属者经验、身上每件按档位概率掉地上；Trial 是试炼房的对手（#1515），由 Trials 发奖励。 */
enum Spoils:
  case Worn, Trial

/** 攻沙巴克放的一组人机：组号、各人的档位和职业、刷在哪、怎么打。 */
final case class SiegeSquad(key: Int, recruits: Vector[(GearTier, Job)], at: Cell, order: BotOrder)

/** 去别的图的人机（#1441）：存档样子（位置已是目的地）、身上的状态、人机位、旗、到了那边怎么打。 */
final case class BotTransfer(data: CharacterData, carried: Carried, slot: BotSquads.Slot, side: Banner, next: BotOrder)

/** 一组人机：集火同一个目标（focus），换目标有冷却（BotTactics.SwitchCooldownMs）；side 是攻沙巴克的旗（大厅的为空）。 */
final class Squad(val key: Int, val side: Option[Banner], private[world] var order: BotOrder):
  /** 正在打的：玩家（或身边没玩家时打它的宝宝） */
  private[world] var focus: Option[ActorId] = None
  /** 上次换目标的时刻 */
  private[world] var focusSince: Millis = Millis.zero
  /** 上次全组重新挑目标的时刻（几个人共用一次判断） */
  private[world] var decidedAt: Millis = Millis(-1)
  /** 地盘：没目标时回这里（大厅开图时挑，离门口远，#1440；守岗的就是岗位） */
  private[world] var home: Option[Cell] = None

/** 一个人机此刻的心思：下次想事的时刻、归属、上次喝药、上次想事时的血（看有没有挨打）、上一下是不是躲了（往后退、踩火挪开、换位；躲过一下下一下就出手）。 */
final class BotMind(born: Millis):
  private[world] var nextThink: Millis = born
  private[world] var claim: Option[Claim] = None
  private[world] var lastPotion: Millis = Millis.zero
  private[world] var lastHp: Int = 0
  private[world] var dodged: Boolean = false
  /** 上一下放的抗拒火环一个都没推动（掷失败或没想到的推不动），这一下不再放（#1527） */
  private[world] var repelMissed: Boolean = false
