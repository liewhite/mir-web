package mir.world

import mir.core.*
import mir.model.*
import mir.rules.{BotSquads, Claim, Rates, Rng, Ward}

import scala.collection.mutable

/**
 * 人机（#1440，规则和用户定的数在 mir.rules.BotSquads，打法在 BotAi）：本图的人机位、刷出与重刷、挨打归属、死了给经验掉装备。
 * 人机是 Player（pilot = Bot），放在对象表里和真人一样走、打、放技能；这里只管它们的生老病死和组。
 */
final class Bots(w: World):
  private given Rng = w.rngOf

  /** 一个人机位：现在占着它的人机（死了的尸体也算，直到清掉），空着时什么时候重刷 */
  private final class Seat(val slot: BotSquads.Slot, val squad: Squad):
    var bot: Option[Player]        = None
    var respawnAt: Millis          = Millis.zero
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

  /** 开图：放上这张图的人机位（BotSquads.slots）。 */
  private[world] def open(): Unit = deploy(BotSquads.slots(w.mapId))

  /** 放一批人机位：每组挑一块离落点远、和已有各组分开的地盘，组里的人刷在那里。 */
  private[world] def deploy(slots: List[BotSquads.Slot]): Unit =
    val fresh = slots.groupBy(s => (s.tier.tier, s.squad)).keys.toVector.sortBy((t, n) => (t.ordinal, n)).map(Squad(_, _))
    fresh.foreach { q =>
      val taken = (squads ++ fresh).flatMap(_.home)
      val candidates = Iterator.continually(randomCell()).take(200).flatten.toVector
      val far = candidates.filter(fromDoor(_) >= BotSquads.HomeMinFromDoor)
      q.home = (if far.nonEmpty then far else candidates).maxByOption(c => taken.map(_.chebyshev(c)).minOption.getOrElse(0))
    }
    squads ++= fresh
    val added = slots.map(s => Seat(s, fresh.find(q => q.tier == s.tier.tier && q.index == s.squad).get))
    seats ++= added
    added.foreach(s => s.squad.home.orElse(randomCell()).foreach(spawn(s, _)))

  /** 每次 tick：尸体到点清掉（连它的宝宝），空位到点在图上随机一处重刷。 */
  private[world] def run(): Unit = seats.foreach { s =>
    s.corpseGoneAt.filter(_ <= w.now).foreach { _ =>
      s.bot.foreach(clear)
      s.bot = None
      s.corpseGoneAt = None
    }
    if s.bot.isEmpty && w.now >= s.respawnAt then randomCell().foreach(spawn(s, _))
  }

  private[world] def think(p: Player): Unit =
    for
      seat <- byBot.get(p.id)
      mind <- minds.get(p.id)
    do BotAi.think(w, p, mind, seat.squad, mates(seat.squad))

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
   * （带归属者的掉落保护）；尸体照怪的时长留着，BotSquads.RespawnMs 后在图上随机一处重刷。
   */
  private[world] def slain(p: Player): Unit =
    byBot.get(p.id).foreach { seat =>
      val tier  = seat.slot.tier
      val owner = minds.get(p.id).flatMap(heldClaim).map(_._2)
      w.grid.vacate(p)
      owner.foreach { o =>
        w.vitals.killExp(o, tier.exp)
        val ward = Some(Ward(o.charName, w.now + Rates.lootWardMs))
        p.worn.toList.sortBy(_._1.ordinal).foreach { (_, it) =>
          if BotSquads.drops(tier) then w.dropAt(p.cell, Loot.Item(it), ward)
        }
      }
      minds.get(p.id).foreach(_.claim = None)
      seat.corpseGoneAt = Some(w.now + World.CorpseMs)
      seat.respawnAt = w.now + BotSquads.RespawnMs
    }

  /** 尸体清掉：人和它的宝宝离开本图 */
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

  /** 在 near 附近刷出这个位的人机：穿一身本档本职业的装备、带药、学会技能，满血满蓝。 */
  private def spawn(s: Seat, near: Cell): Unit =
    val rng  = w.rngOf
    val cell = w.freeCellNear(near, 4).filter(BotAi.allowed(w, _)).getOrElse(near)
    val sex  = if rng.random(2) == 0 then Sex.Male else Sex.Female
    val slot = s.slot
    val p    = Player(w.newActorId(), slot.name, slot.job, sex, 1 + rng.random(2), cell, Dir.fromCode(rng.random(8)), w.now, Pilot.Bot)
    p.level = slot.tier.level
    BotSquads.outfit(slot.tier.tier, slot.job, sex).foreach((place, name) => w.newItem(name).foreach(p.worn(place) = _))
    BotSquads.supplies(slot.tier, slot.job).zipWithIndex.foreach { case ((name, count), i) =>
      if i < p.bag.length then p.bag(i) = w.newItem(name).map(_.copy(count = count))
    }
    p.skills ++= BotSquads.skills(slot.job).filter(sk => w.catalog.skill(sk.id).isDefined).map(sk => LearnedSkill(sk.id, BotSquads.SkillLevel, 0, None))
    p.longHitOn = true
    p.attackMode = AttackMode.All
    w.vitals.restore(p, Hp(Int.MaxValue), Mp(Int.MaxValue))
    w.enter(p)
    w.out.sound(p.cell, Sounds.spaceIn)
    s.bot = Some(p)
    s.corpseGoneAt = None
    byBot(p.id) = s
    minds(p.id) = BotMind(w.now)

/** 一组人机（同档同组号）：集火同一个目标（focus），换目标有冷却（BotTactics.SwitchCooldownMs）。 */
final class Squad(val tier: GearTier, val index: Int):
  /** 正在打的：玩家（或身边没玩家时打它的宝宝） */
  private[world] var focus: Option[ActorId] = None
  /** 上次换目标的时刻 */
  private[world] var focusSince: Millis = Millis.zero
  /** 上次全组重新挑目标的时刻（几个人共用一次判断） */
  private[world] var decidedAt: Millis = Millis(-1)
  /** 地盘：没目标时回这里（开图时挑，离门口远，#1440） */
  private[world] var home: Option[Cell] = None

/** 一个人机此刻的心思：下次想事的时刻、归属、上次喝药。 */
final class BotMind(born: Millis):
  private[world] var nextThink: Millis = born
  private[world] var claim: Option[Claim] = None
  private[world] var lastPotion: Millis = Millis.zero
