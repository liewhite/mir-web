package mir.world

import mir.core.*
import mir.model.*
import mir.data.ItemKind
import mir.protocol.Look
import mir.rules.{Drugs, BotSquads, BotTactics, Rng, SpellRules, TrialRules}
import mir.tuning.{BotKin, Tuning}
import mir.model.Skill

import scala.collection.mutable

/**
 * 人机（#1440，规则和用户定的数在 mir.rules.BotSquads，打法在 BotAi）：本图的人机位、刷出与重刷、挨打归属、死了给经验掉装备。
 * 人机是 Player 的一种（Bot），放在对象表里和真人一样走、打、放技能；这里只管它们的生老病死和组。
 * 挨打的归属和怪共用 Vitals 的一份（Claimable，#1542）。
 * 三种来路：攻沙巴克放的（enlist，#1441：带旗、往皇宫冲的从皇宫门换到皇宫那张图 → Outbox.botsLeaving → 目的地图 admit），死了不重刷；
 * 试炼房的对手（challenge，#1515），死了不重刷；卧龙山庄守在各站点的组（garrison，#1570，站哪由 Manor 照表定），死了过一阵整组补齐。
 * 牛魔寺庙大厅刷人机（开图刷、死了重刷、门口保护区）11-29 撤掉，代码 12-01 #1536 删了。
 */
final class Bots(w: World):
  private given Rng = w.rngOf

  /**
   * 一个人机位：现在占着它的人机（死了的尸体也算，直到清掉）；recruit：刷出来什么样（现查，卧龙山庄换表后补齐的按新表，查不到就不刷）；
   * spoils：死了给什么。
   */
  private final class Seat(val squad: Squad, val recruit: () => Option[Recruit], val spoils: Spoils):
    var bot: Option[Bot]             = None
    var corpseGoneAt: Option[Millis] = None

  private val squads = mutable.ArrayBuffer.empty[Squad]
  private val seats  = mutable.ArrayBuffer.empty[Seat]
  private val byBot = mutable.Map.empty[ActorId, Seat]

  /** 人机在想什么（BotAi 用） */
  private[world] val minds = mutable.Map.empty[ActorId, BotMind]

  /** 本图有攻沙巴克的人机（活的或还没清掉的尸体）：没真人也要推进（World.awake） */
  private[world] def enlisted: Boolean = squads.exists(_.side.isDefined) && seats.exists(_.bot.isDefined)

  /**
   * 攻沙巴克（#1441）放一批人机：每组在 at 附近刷出，带旗 side，按 order 打（守岗或往皇宫冲）；死了不重刷。
   */
  private[world] def enlist(side: Banner, list: Vector[SiegeSquad]): Unit =
    list.foreach { sq =>
      val q = squadFor(sq.key, side, sq.order)
      seat(q, sq.at, sq.recruits.map((tier, job) => BotSquads.Slot(tier, sq.key, job)).map(slot => (() => Some(Recruit.of(slot)), Spoils.Worn(slot))))
    }

  /** 给组 q 加人机位（各自刷出来什么样、死了给什么），马上在 at 附近刷出：攻沙巴克、试炼房、卧龙山庄共用 */
  private def seat(q: Squad, at: Cell, list: Seq[(() => Option[Recruit], Spoils)]): Unit =
    list.foreach { (recruit, spoils) =>
      val s = Seat(q, recruit, spoils)
      seats += s
      spawn(s, at)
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
    val d = t.data
    val p = w.roster.place(d, t.carried, Some(t.side))(Bot(_, d.name, d.job, d.sex, d.hair, _, d.dir, w.now))
    p.attackMode = AttackMode.All
    val s = Seat(q, () => Some(Recruit.of(t.slot)), Spoils.Worn(t.slot))
    s.bot = Some(p)
    seats += s
    byBot(p.id) = s
    minds(p.id) = BotMind(w.now)

  /**
   * 放一组不带旗的人机（守着 at、按 watch 警戒，没目标在 at 一带转）：recruits 是各人的档位和职业，刷在 at 附近，死了不重刷；
   * spoils 定死了给什么，level 不给就照 bots.tsv 那一档，supplies 不给就带 bots.tsv 那一档的药和符。
   * 组号接着本图已有的往下编（名字里的「·N」不重）。
   */
  private[world] def muster(
      recruits: List[(GearTier, Job)],
      at: Cell,
      watch: Watch,
      spoils: BotSquads.Slot => Spoils,
      level: Option[Int] = None,
      supplies: (GearTier, Job) => List[(ItemName, Int)] = (t, j) => BotSquads.supplies(BotSquads.tierOf(t), j)
  ): Unit =
    val q = Squad(nextKey, None, BotOrder.Hold(at, watch))
    squads += q
    seat(q, at, recruits.map { (tier, job) =>
      val slot = BotSquads.Slot(tier, q.key, job)
      (() => Some(Recruit.of(slot, level.getOrElse(slot.rules.level), supplies(tier, job))), spoils(slot))
    })

  private def nextKey: Int = squads.map(_.key).maxOption.fold(0)(_ + 1)

  /**
   * 试炼房（#1515）放对手：一个 tier 档、job 职业、level 级（和挑战者同级，用户 12-01 #1519）的人机，刷在 at 附近、
   * 警戒 trial-room.tsv 的 foeGuard 格（整间房），房里就它一个、不用叫帮手；死了不重刷，不给经验、不掉身上的装备，由 Trials 发试炼的奖励。
   */
  private[world] def challenge(tier: GearTier, job: Job, level: Int, at: Cell): Unit =
    muster(List(tier -> job), at, Watch(TrialRules.FoeGuard, help = 0), _ => Spoils.Trial, Some(level), TrialRules.foeSupplies)

  /** 试炼收场：对手人机连宝宝清掉 */
  private[world] def dismissTrial(): Unit = drop(_.spoils == Spoils.Trial)

  /** 攻沙巴克打完：这场的人机（带旗的）连宝宝清掉 */
  private[world] def dismiss(): Unit = drop(_.squad.side.isDefined)

  /** 攻方进了皇宫：守岗的组改成沿路回防皇宫（用户 11-29 17:33） */
  private[world] def fallBack(): Unit =
    squads.foreach { q =>
      q.order match
        case BotOrder.Hold(_, _, Some(retreat)) =>
          q.order = retreat
          mates(q).foreach(b => minds.get(b.id).foreach(_.forget()))
        case _ => ()
    }

  /** 这些人机位连人带宝宝清掉，空了的组一起去掉 */
  private def drop(gone: Seat => Boolean): Unit =
    val out = seats.filter(gone)
    out.foreach(s => s.bot.foreach(clear))
    seats --= out
    squads.filterInPlace(q => seats.exists(_.squad eq q))

  // ---------------- 守站点的组（卧龙山庄，#1570） ----------------

  /**
   * 放一组守站点的人机（站哪由 Manor 照表定）：tag 认这一组（换表时按它增删）；recruits 是组里每个人（现查，查不到不刷）；
   * 守 home 一带，按 watch 警戒（BotAi.watch：警戒圈里的人都打，身边的人机挨打一起记仇，追出去就放下目标回来）；不满血不满蓝就喝药（Thirst.Full）；
   * 死了的位留着，refillMs（现查）后整组补齐（Standing）。
   */
  private[world] def garrison(tag: String, recruits: List[() => Option[Recruit]], spoils: Spoils, home: Cell, watch: Watch, refillMs: () => Option[Long]): Unit =
    val q = Squad(nextKey, None, BotOrder.Hold(home, watch))
    q.thirst = Thirst.Full
    q.standing = Some(Standing(tag, refillMs))
    squads += q
    seat(q, home, recruits.map(_ -> spoils))
    report(q)(Chronicle.ManorMustered(home, mates(q).map(_.charName)))

  /** 守站点的组（tag → 组），Manor 换表时对着表增删 */
  private[world] def garrisons: Map[String, Squad] = squads.flatMap(q => q.standing.map(_.tag -> q)).toMap

  /** 撤掉一组守站点的人机（换表删了那个站点） */
  private[world] def disband(tag: String): Unit = drop(_.squad.standing.exists(_.tag == tag))

  /** 守站点的组改站点、警戒范围和叫帮手范围（换表挪了站点、改了范围） */
  private[world] def regarrison(tag: String, home: Cell, watch: Watch): Unit =
    garrisons.get(tag).foreach(_.order = BotOrder.Hold(home, watch))

  /**
   * 卧龙山庄这一组的档位名号：只有 manor-ranks.tsv「boss报告」写了「是」的档才有（#1620），别的组和别的档为空。
   */
  private def watchedRank(q: Squad): Option[String] =
    seats.find(_.squad eq q).map(_.spoils).collect { case Spoils.Manor(rank) if mir.rules.ManorRules.watched(rank) => rank }

  /** 这一组要盯（watchedRank）就报一条给服务端记日志 */
  private def report(q: Squad)(e: => Chronicle): Unit =
    watchedRank(q).foreach(_ => w.out.chronicle(e))

  /** 这一组最早几点补齐：死第一个人起过补齐时长（不缺人、或表里没这档了为空） */
  private def refillAt(q: Squad): Option[Millis] =
    for
      st    <- q.standing
      since <- q.vacantSince
      ms    <- st.refillMs()
    yield since + ms

  /** 卧龙山庄「boss报告」档各组此刻的样子（管理命令「各 boss 现在怎样」查，#1620） */
  private[world] def garrisonSpots: Vector[GarrisonSpot] =
    squads.toVector.flatMap { q =>
      for
        rank <- watchedRank(q)
        post <- BotOrder.anchor(q.order)
      yield
        val members = seats.toVector.filter(_.squad eq q).map { s =>
          val alive = s.bot.filter(b => !b.dead && w.present(b))
          GarrisonMember(
            s.bot.map(_.charName).orElse(s.recruit().map(_.name)).getOrElse(rank),
            alive.map(b => BossAlive(b.cell, b.hp, b.stats.maxHp))
          )
        }
        GarrisonSpot(mir.rules.ManorRules.rank(rank).fold(rank)(_.name), post, members, refillAt(q))
    }

  /**
   * 补齐（#1570，用户 12-02：一组死后 15 分钟补齐整组）：从死第一个人起过了 refillMs、而且这组没在打人（或已死光）时，
   * 把死了的位按现在的表刷回地盘。表里查不到这档了（换表删了）就不补。
   */
  private def refill(): Unit = squads.toVector.foreach { q =>
    for
      st    <- q.standing
      since <- q.vacantSince
      ms    <- st.refillMs()
      if w.now >= since + ms
      mine   = seats.filter(_.squad eq q)
      vacant = mine.filter(s => s.bot.forall(_.dead))
      if vacant.size == mine.size || mine.flatMap(_.bot).forall(b => targetOf(b).isEmpty)
    do
      q.vacantSince = None
      vacant.foreach { s =>
        s.bot.foreach(clear)
        s.bot = None
        BotOrder.anchor(q.order).foreach(spawn(s, _))
      }
      BotOrder.anchor(q.order).foreach(post => report(q)(Chronicle.ManorMustered(post, vacant.toVector.flatMap(_.bot).map(_.charName))))
  }

  // ---------------- 每步 ----------------

  /** 每次 tick：尸体到点清掉（连它的宝宝），不补的人机位跟着撤掉；守站点的组到点补齐。 */
  private[world] def run(): Unit =
    seats.toVector.foreach { s =>
      s.corpseGoneAt.filter(_ <= w.now).foreach { _ =>
        s.bot.foreach(clear)
        s.corpseGoneAt = None
        if s.squad.standing.isDefined then s.bot = None else seats -= s
      }
    }
    refill()

  private[world] def think(p: Bot): Unit =
    for
      seat <- byBot.get(p.id)
      mind <- minds.get(p.id)
    do
      BotAi.think(w, p, mind, seat.squad, mates(seat.squad))
      breach(p, seat)

  /** 往别的图冲的组（BotOrder.March）：走到通往那张图的门旁边就过去（#1441 从盟重进皇宫） */
  private def breach(p: Bot, seat: Seat): Unit = (seat.squad.order, seat.spoils) match
    case (BotOrder.March(_, to, _, next), Spoils.Worn(slot)) if !p.dead && w.present(p) =>
      w.catalog.routesByMap.getOrElse(w.mapId, Nil).find(r => r.to == to && r.at.chebyshev(p.cell) <= 1).foreach { r =>
        val data = w.roster.snapshot(p).copy(place = mir.world.Place(r.to, r.target))
        val carried = w.roster.carriedOf(p.id).getOrElse(Carried())
        w.out.sound(p.cell, Sounds.spaceOut)
        w.out.botLeaves(BotTransfer(data, carried, slot, seat.squad.side.getOrElse(Banner.Attack), next))
        clear(p)
        seats -= seat
      }
    case _ => ()

  /** 同组活着、在图上的人机（含自己） */
  private def mates(q: Squad): Vector[Bot] =
    seats.iterator.filter(_.squad eq q).flatMap(_.bot).filter(b => !b.dead && w.present(b)).toVector

  /** 人机正在打谁（各自选，BotAi.watch） */
  private[world] def targetOf(p: Player): Option[ActorId] = minds.get(p.id).flatMap(_.focus)

  /** 本图人机的组（测试、BotAi 看） */
  private[world] def squadOf(p: Player): Option[Squad] = byBot.get(p.id).map(_.squad)

  /**
   * 人机死了（Vitals.kill 调）：归属者拿经验（已含倍率；照打怪经验分给附近队友）、身上每件装备按掉率掉地上
   * （交给 Vitals.shed，和玩家被杀共用；带归属者的掉落保护），另照人机爆率表掉火龙珠等（#1625）；尸体照怪的时长留着。
   * 守站点的组记下从什么时候起缺人（补齐从这时算）；「boss报告」档的报一条死亡日志（#1620）。killer：最后一下是谁打的（宝宝算主人）。
   */
  private[world] def slain(p: Bot, killer: Option[String]): Unit =
    byBot.get(p.id).foreach { seat =>
      val owner = w.vitals.claimant(p)
      val lost: Vector[ItemInstance] = seat.spoils match
        case Spoils.Worn(slot) =>
          val tier = slot.rules
          owner.toVector.flatMap { o =>
            w.vitals.killExp(o, tier.exp)
            w.vitals.shed(p, BotSquads.deathDrop(tier), Some(o.charName)) ++ extras(BotKin.Siege(slot.tier), p, o)
          }
        case Spoils.Trial =>
          w.trials.foeDown()
          Vector.empty
        case Spoils.Manor(rank) =>
          val dropped = for
            o  <- owner
            rk <- mir.rules.ManorRules.rank(rank)
          yield
            w.vitals.killExp(o, rk.exp)
            w.vitals.shed(p, mir.rules.ManorRules.deathDrop(rk), Some(o.charName)) ++ extras(BotKin.Manor(rank), p, o)
          dropped.getOrElse(Vector.empty)
      p.claim = None
      seat.corpseGoneAt = Some(w.now + World.CorpseMs)
      val q = seat.squad
      if q.standing.isDefined && q.vacantSince.isEmpty then q.vacantSince = Some(w.now)
      report(q)(Chronicle.ManorSlain(p.charName, p.cell, owner.map(_.charName), killer, lost.map(_.name), refillAt(q)))
    }

  /** 身上装备之外另掉的：人机爆率表 bot-drops.tsv 这类人机的行（#1625），掷法同打怪、不限件数，给归属者 */
  private def extras(kin: BotKin, p: Bot, owner: Player): Vector[ItemInstance] =
    given Rng = w.rngOf
    w.vitals.spill(Tuning.current.botDrops.on(kin), p.cell, owner, identity)

  /** 尸体清掉、换图：人和它的宝宝离开本图 */
  private def clear(p: Bot): Unit =
    p.pets.flatMap(w.actor).foreach(w.remove)
    if w.present(p) then w.remove(p)
    byBot.remove(p.id): Unit
    minds.remove(p.id): Unit

  /**
   * 在 near 附近刷出这个位的人机：穿一身装备、带药、学会技能，满血满蓝；攻沙巴克的带上组的旗；
   * 卧龙山庄的另有走跑快慢和画面放大（#1570）。这个位查不到样子（换表删了那一档）就不刷。
   */
  private def spawn(s: Seat, near: Cell): Unit = s.recruit().foreach { r =>
    val rng  = w.rngOf
    val cell = w.freeCellNear(near, BotTactics.SpawnSpread).filter(BotAi.allowed(w, _)).getOrElse(near)
    val sex  = Sex.fromOrdinal(rng.random(Sex.values.length))
    val hair = 1 + rng.random(2) // 发型 1、2 两种（人物发型素材）
    val p    = Bot(w.newActorId(), r.name, r.job, sex, hair, cell, Dir.fromCode(rng.random(Dir.values.length)), w.now)
    p.level = r.level
    p.gait = r.gait
    p.scale = r.scalePct
    r.outfit(sex).foreach((place, name) => w.newItem(name).foreach(p.worn(place) = _))
    // 这张图不许喝的药不带（试炼房只带蓝药，#1515、#1562；卧龙山庄不带一次回满的，#1570）
    val drugs = Drugs.at(w.mapDef)
    def allowed(name: ItemName): Boolean = w.catalog.item(name).forall(_.kind match
      case k: ItemKind.Potion => drugs.permits(k)
      case _                  => true)
    r.supplies.filter((name, _) => allowed(name)).zipWithIndex.foreach { case ((name, count), i) =>
      if i < p.bag.length then p.bag(i) = w.newItem(name).map(_.copy(count = count))
    }
    p.skills ++= BotSquads.skills(r.job).filter(sk => w.catalog.skill(sk.id).isDefined).map(sk => LearnedSkill(sk.id, BotSquads.SkillLevel, 0, None))
    p.longHitOn = true
    p.attackMode = AttackMode.All
    p.banner = s.squad.side
    w.vitals.restore(p, Hp(Int.MaxValue), Mp(Int.MaxValue))
    w.enter(p)
    w.out.sound(p.cell, Sounds.spaceIn)
    escort(p)
    s.bot = Some(p)
    s.corpseGoneAt = None
    byBot(p.id) = s
    minds(p.id) = BotMind(w.now)
  }

  /**
   * 道士人机开局就带满宝宝（用户 12-02 #1562）：会的每种召唤（骷髅/48 级起白虎、神兽）各召 SpellRules.SummonsEach 只，
   * 不扣符不扣蓝、不占施法时间；之后死了由 BotAi 照常放召唤补。
   */
  private def escort(p: Bot): Unit =
    List(Skill.SummonSkeleton, Skill.SummonShinsu).foreach { s =>
      p.skill(s.id).foreach { learned =>
        w.catalog.monster(SpellRules.summonPet(s, p.level)).foreach { md =>
          (1 to SpellRules.SummonsEach).foreach(_ => w.roster.conjure(p, md, learned.level, p.cell): Unit)
        }
      }
    }

/**
 * 一个人机刷出来什么样：头顶的名字、职业、等级、按性别穿什么、包裹里带的药符药粉（物品名 → 数量），
 * 画面放大（百分数）和走跑快慢（不给照玩家；卧龙山庄按档位，#1570）。
 */
final case class Recruit(
    name: String,
    job: Job,
    level: Int,
    outfit: Sex => Map[EquipSlot, ItemName],
    supplies: List[(ItemName, Int)],
    scalePct: Int = Look.FullScale,
    gait: Option[Gait] = None
)

object Recruit:
  /** 攻沙巴克、试炼房的人机：名字和装备照档位（bots.tsv、bot-outfits.tsv） */
  def of(slot: BotSquads.Slot, level: Int, supplies: List[(ItemName, Int)]): Recruit =
    Recruit(slot.name, slot.job, level, BotSquads.outfit(slot.tier, slot.job, _), supplies)
  def of(slot: BotSquads.Slot): Recruit = of(slot, slot.rules.level, BotSquads.supplies(slot.rules, slot.job))

/**
 * 警戒（#1593：卧龙山庄、试炼房、攻沙巴克共用一套，只是参数不同，见 BotAi.watch）：
 * 离警戒中心 guard 格内的敌人都打；自己或身边 help 格内的人机挨打就记仇，打的人离警戒中心 chase 格以内都追（站在圈外放魔法也跑不掉）。
 */
final case class Watch(guard: Int, help: Int):
  /** 记仇的追多远：警戒范围 + 施法距离（用户 12-03 00:47 #1591 给卧龙山庄定的，#1593 三处通用） */
  def chase: Int = guard + SpellRules.CastRange

/**
 * 一组人机没目标时干什么（优先级低于打人，#1593；打谁统一由 watch 定）：
 *  - Hold：守着 post（卧龙山庄的站点、攻沙巴克的岗位和皇宫中心、试炼房的刷出点），警戒中心就是 post，没目标回去闲逛；
 *    retreat 是叫回防时改成的（攻沙巴克守外围的人机，用户 11-29 17:33）；
 *  - March：沿路点往前冲，走到通往 to 那张图的门旁边就过去，到了那边按 next（攻方冲皇宫、守军回防）；
 *    警戒中心跟着自己走，开打后定在开打的地方，追远了放下、回到路上接着走。
 */
enum BotOrder:
  case Hold(post: Cell, watch: Watch, retreat: Option[BotOrder] = None)
  case March(waypoints: List[Cell], to: MapId, watch: Watch, next: BotOrder)

  def watch: Watch

object BotOrder:
  /** 守着哪儿（往前冲的没有） */
  def anchor(o: BotOrder): Option[Cell] = o match
    case Hold(post, _, _) => Some(post)
    case _                => None

/**
 * 人机死了给什么：Worn 照 bots.tsv 那一档（#1440）给归属者经验、身上每件按档位概率掉地上（slot 也是攻沙巴克换图时带着的人机位）；
 * Trial 是试炼房的对手（#1515），由 Trials 发奖励；Manor 是卧龙山庄的人机（#1570），按 manor-ranks.tsv 这一档给经验、掉装备。
 * Worn、Manor 另掉的（火龙珠等）照人机爆率表 bot-drops.tsv（#1625）。
 */
enum Spoils:
  case Worn(slot: BotSquads.Slot)
  case Trial
  case Manor(rank: String)

/** 攻沙巴克放的一组人机：组号、各人的档位和职业、刷在哪、怎么打。 */
final case class SiegeSquad(key: Int, recruits: Vector[(GearTier, Job)], at: Cell, order: BotOrder)

/** 去别的图的人机（#1441）：存档样子（位置已是目的地）、身上的状态、人机位、旗、到了那边怎么打。 */
final case class BotTransfer(data: CharacterData, carried: Carried, slot: BotSquads.Slot, side: Banner, next: BotOrder)

/** 人机什么时候喝药：Tactics 照 bot-tactics.tsv 的门槛（血少于一半等）；Full 不满血、不满蓝就喝（卧龙山庄，用户 12-02 #1570） */
enum Thirst:
  case Tactics, Full

/** 守站点的组（#1570）：tag 认这一组（Manor 换表时按它增删），refillMs 死了多久补齐（现查，查不到不补） */
final case class Standing(tag: String, refillMs: () => Option[Long])

/** 一组人机：没目标时一起走（order，跟着组里第一个人）；目标各自选（BotMind.focus）；side 是攻沙巴克的旗（别处为空）。 */
final class Squad(val key: Int, val side: Option[Banner], private[world] var order: BotOrder):
  /** 什么时候喝药 */
  private[world] var thirst: Thirst = Thirst.Tactics
  /** 守站点、死了补齐的组（卧龙山庄）；别的为空 */
  private[world] var standing: Option[Standing] = None
  /** 守站点的组从什么时候起缺人（死第一个人的时刻；补齐后清掉） */
  private[world] var vacantSince: Option[Millis] = None

/** 一个人机此刻的心思：下次想事的时刻、上次喝药、正在打谁。 */
final class BotMind(born: Millis):
  private[world] var nextThink: Millis = born
  private[world] var lastPotion: Millis = Millis.zero
  /** 正在打的：玩家（或身边没玩家时打它的宝宝） */
  private[world] var focus: Option[ActorId] = None
  /** 上次换目标的时刻 */
  private[world] var focusSince: Millis = Millis.zero
  /** 开打时的警戒中心（往前冲的定在开打的地方，BotAi.watch）；没目标时为空 */
  private[world] var ground: Option[Cell] = None
  /** 道士上一招放的是辅助（补召、加血、加防、加魔防），有目标时下一招要先攻击（BotAi.taoist，用户 12-03 #1604） */
  private[world] var owesAttack: Boolean = false

  /** 放下目标（改了打法，如守岗改回防） */
  private[world] def forget(): Unit =
    focus = None
    ground = None
