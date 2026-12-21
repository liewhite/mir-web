package mir.world

import mir.core.*
import mir.model.*
import mir.protocol.Tone
import mir.rules.{BotSquads, BotTactics, BountyRules, HireRules, RandomUpgrade, Rng, Side, SpellRules, TrialRules}
import mir.tuning.{BotRank, BotRefill, BotRuleParams, BotSeat, PaidUse, Percent, Tuning}
import mir.model.Skill

import scala.collection.mutable

/**
 * 人机（#1440，规则在 mir.rules.BotSquads，打法在 BotAi，各档的数在人机档表 bot-ranks.tsv）：本图的人机组、刷出与补齐、挨打归属、死了给经验掉装备。
 * 分层（#1714）：这里和组层（BotCrew.scala：同伴、队形）是「组」，BotAi 是所有人机通用的个人打法，只经 Crew 知道组的事。
 * 人机是 Player 的一种（Bot），放在对象表里和真人一样走、打、放技能；这里只管它们的生老病死和组。
 * 挨打的归属和怪共用 Vitals 的一份（Claimable，#1542）。
 * 两种来路：站点上的组（garrison：守点或沿路线巡逻，站哪由 Outposts 照人机站点表 bot-spots.tsv 定，#1570、#1626），死了过一阵整组补齐；
 * 试炼房的对手（challenge，#1515），死了不重刷；跟着主人的（enlist：雇佣兵 #1712、换图跟来的 rejoin），雇来的到期自己走；
 * 赏金猎人（pursue，#1723）：本图在线的目标身上有悬赏就追上来，目标离开本图时收起来交回全服的悬赏登记（World.bounties），悬赏结束就走。
 * 攻沙巴克放的人机（#1441）12-03 #1626 随玩法删掉。
 */
final class Bots(w: World):
  private given Rng = w.rngOf

  /**
   * 一个人机位：组里的哪一位（slot：定了职业，或几个职业里每次刷出随机挑，#1722）、等级（空 = 照人机档表那一档）；
   * job 是这一位此刻（上次刷出时挑定）的职业；现在占着它的人机（死了的尸体也算，直到清掉）。
   */
  private final class Seat(val squad: Squad, val slot: BotSeat, val level: Option[Int]):
    var job: Job                     = slot.options.head
    var bot: Option[Bot]             = None
    var corpseGoneAt: Option[Millis] = None

  private val squads = mutable.ArrayBuffer.empty[Squad]
  private val seats  = mutable.ArrayBuffer.empty[Seat]
  private val byBot = mutable.Map.empty[ActorId, Seat]

  /** 人机在想什么（BotAi 用） */
  private[world] val minds = mutable.Map.empty[ActorId, BotMind]

  /**
   * 这一来路用哪种组层（members：这组此刻活着、在本图的人）：站点上的和临时放的一组几个人（Band，跟着组里第一个人走）、
   * 试炼房对手单人（Solo）、雇来的和跟来的跟着主人（Escort，#1710）、赏金猎人追着悬赏的目标（Pursue，#1723）。
   * 挑目标的策略跟着组层走（#1743）：守点的守点警戒，跟着主人的护主，追人的追杀。
   */
  private def crewOf(origin: Origin, members: () => Vector[Player]): Crew = origin match
    case Origin.Station(_, order) => Band(order, members)
    case Origin.Drill(order)      => Band(order, members)
    // 房里只有它一个，不叫帮手
    case Origin.Foe(at)           => Solo(BotOrder.Hold(at, Watch(TrialRules.FoeGuard, help = 0)))
    case Origin.Hired(_)          => Escort(masterOf, matesOf)
    case Origin.Tagalong          => Escort(masterOf, matesOf)
    case Origin.Hunter(chase)     => Pursue(() => w.players.find(p => p.charName == chase.target && !p.dead && w.present(p)), members)

  /** 跟着主人的人机的主人：此刻活着、在本图才算（#1710） */
  private def masterOf(me: Player): Option[Player] = me.master.flatMap(w.player).filter(m => !m.dead && w.present(m))

  /**
   * 跟着主人的人机 me 的队友（#1965，用户 12-14 定「编组内的玩家和其雇佣兵算队友」）：主人组队里的其他玩家，
   * 加上主人和这些玩家的人机（雇佣兵、跟来的随从；同一主人的其他雇佣兵 #1848 也在这里）。活着、在本图的，不含自己和主人，不含宝宝（#1708）。
   * 主人不在本图时只剩同一主人的其他人机（组队按主人的名字查，查不到他）。
   */
  private def matesOf(me: Player): Vector[Player] =
    me.master.toVector.flatMap { m =>
      val team   = w.player(m).toVector.flatMap(lord => w.company.mates(lord.charName)).toSet
      val people = w.players.filter(p => team(p.charName) && p.id != m && p.id != me.id && !p.dead && w.present(p)).toVector
      val houses = people.map(_.id).toSet + m
      val bots   = seats.iterator.flatMap(_.bot).filter(b => b.id != me.id && b.master.exists(houses) && !b.dead && w.present(b)).toVector
      people ++ bots
    }

  /** 新开一组（组号接着本图已有的往下编） */
  private def newSquad(rank: String, origin: Origin): Squad =
    lazy val q: Squad = Squad(squads.map(_.key).maxOption.fold(0)(_ + 1), rank, origin, crewOf(origin, () => mates(q)))
    squads += q
    q

  /** 新开一组，给每个职业一个人机位、马上在 at 附近刷出 */
  private def form(rank: String, origin: Origin, slots: List[BotSeat], at: Cell, level: Option[Int] = None): Squad =
    val q = newSquad(rank, origin)
    slots.foreach { slot =>
      val s = Seat(q, slot, level)
      seats += s
      spawn(s, at)
    }
    q

  /** 这一档一组有哪几位（人机档表「一组」；表里没这档了为空） */
  private def slotsOf(rank: String): List[BotSeat] = BotSquads.rank(rank).fold(Nil)(_.seats)

  /** 定了职业的一位 */
  private def fixed(job: Job): BotSeat = BotSeat(List(job))

  /**
   * 放一组不补齐的人机（rank 档、守着 at、按 watch 警戒；level 不给就照档表）：死了按档表给经验掉装备，不重刷。
   * 测试和临时放人机用（站点上的组走 garrison）。
   */
  private[world] def muster(rank: String, at: Cell, watch: Watch, level: Option[Int] = None, jobs: Option[List[Job]] = None): Unit =
    form(rank, Origin.Drill(BotOrder.Hold(at, watch)), jobs.fold(slotsOf(rank))(_.map(fixed)), at, level): Unit

  /**
   * 试炼房（#1515）放对手：rank 档（trial.tsv 的「对手」）、job 职业、level 级（和挑战者同级，用户 12-01 #1519）的人机，刷在 at 附近、
   * 警戒 trial-room.tsv 的 foeGuard 格（整间房），房里就它一个、不用叫帮手；死了不重刷，挑战者赢了才照档表和人机爆率表给经验、掉东西（#1658）。
   */
  private[world] def challenge(rank: String, job: Job, level: Int, at: Cell): Unit =
    form(rank, Origin.Foe(at), List(fixed(job)), at, Some(level)): Unit

  /** 试炼收场：对手人机连宝宝清掉 */
  private[world] def dismissTrial(): Unit = drop(_.squad.origin match
    case Origin.Foe(_) => true
    case _             => false)

  /** 这些人机位连人带宝宝清掉，空了的组一起去掉 */
  private def drop(gone: Seat => Boolean): Unit =
    val out = seats.filter(gone)
    out.foreach(s => s.bot.foreach(clear))
    seats --= out
    squads.filterInPlace(q => seats.exists(_.squad eq q))

  // ---------------- 站点上的组（#1570 卧龙山庄起，#1626 各图通用） ----------------

  /**
   * 放一组站点上的人机：tag 认这一组（换表时按它增删）；rank 档（一组几个职业照档表）；刷在 anchor 附近（空 = 整图随机落点，#1722），
   * 按 order 守点、巡逻或游荡（挑目标用守点警戒）；死了的位留着，照 refill（站点表「补齐分钟」「补齐浮动%」）整组补齐（空 = 不补）。
   * 整图随机一时找不到落点：组和人机位先开着、当作刚缺人，到补齐时刻再找。
   */
  private[world] def garrison(tag: String, rank: String, anchor: Option[Cell], order: BotOrder, refill: Option[BotRefill]): Unit =
    val origin = Origin.Station(Standing(tag, anchor), order)
    landing(rank, anchor) match
      case Some(home) =>
        val q = form(rank, origin, slotsOf(rank), home)
        q.home = home
        q.refill = refill
        report(q)(Chronicle.GarrisonMustered(home, mates(q).map(_.charName)))
      case None =>
        val q = newSquad(rank, origin)
        q.refill = refill
        slotsOf(rank).foreach(slot => seats += Seat(q, slot, None))
        vacate(q)

  /**
   * 站点上的组这次刷在哪：写了中心就是中心；整图随机（#1722）在本图随机找一格能站、人机能去（安全区外、不是传送点）、
   * 离每个真人至少 landingAway 格（bot-rules.tsv）的，试 randomSpotTries 次找不到为空。
   */
  private def landing(rank: String, anchor: Option[Cell]): Option[Cell] =
    anchor.orElse {
      val away  = Tuning.current.botRules(BotRuleParams.landingAway)
      val avoid = BotSquads.rank(rank).forall(shuns(_, owned = false))
      w.grid.randomSpotWhere(c => BotAi.allowed(w, c, avoid) && w.players.forall(_.cell.chebyshev(c) >= away)).toOption
    }

  /** 站点上的组开始缺人（已在缺的不动）：记下时刻，按站点的补齐浮动掷补齐时刻的浮动（#1722；0 不掷） */
  private def vacate(q: Squad): Unit =
    if q.standing.isDefined && q.vacantSince.isEmpty then
      q.vacantSince = Some(w.now)
      q.refillShiftMs = q.refill.filter(_.jitterPct > 0)
        .fold(0L)(r => r.afterMs * (w.rngOf.random(r.jitterPct + r.jitterPct + 1) - r.jitterPct) / Percent.Whole)

  /** 站点上的组（tag → 组），Outposts 换表时对着表增删 */
  private[world] def garrisons: Map[String, Squad] = squads.flatMap(q => q.standing.map(_.tag -> q)).toMap

  /** 撤掉一组站点上的人机（换表删了那个站点） */
  private[world] def disband(tag: String): Unit = drop(_.squad.standing.exists(_.tag == tag))

  /**
   * 换表后对着表再认一组站点上的人机：组成（档表「一组」的职业和先后、名字模板、阵营，#1743）和现查的表不一样了就整组撤掉、按新表马上重刷
   * （在场的东西跟现查的表走，#1572、#1629）；一样就接着用，只改打法（范围、叫帮手范围、路线；巡逻的路线变了就从头走）和补齐。
   */
  private[world] def regarrison(tag: String, order: BotOrder, refill: Option[BotRefill]): Unit =
    garrisons.get(tag).foreach { q =>
      q.standing.filter(_ => !matchesRank(q)) match
        case Some(st) =>
          disband(tag)
          garrison(tag, q.rank, st.anchor, order, refill)
        case None =>
          reorder(q, order)
          q.refill = refill
    }

  /**
   * 换表后（World.retune）在场人机的阵营按现在的档重设，它带着的宝宝跟着认（#1747：原来只有站点上的组会因阵营变了整组重刷，
   * 试炼对手、赏金猎人一直带着旧阵营名）。档已不在表里的照旧（阵营表不许删已有的阵营，CampTable.swapErrors，查得到）。
   */
  private[world] def recamp(): Unit =
    for
      s  <- seats.toVector
      b  <- s.bot
      rk <- BotSquads.rank(s.squad.rank)
      camp = Camp.Bots(rk.camp) if b.side != camp
    do
      b.side = camp
      w.retinue.recamp(b)

  /** 站点上的组（Band）换打法；别的组层没有守点巡逻可换 */
  private def reorder(q: Squad, order: BotOrder): Unit = q.crew match
    case f: Formation => f.reorder(order)
    case _            => ()

  /** 这组的人机位和档表现在写的一样：职业一个个对得上（先后也算），在的人机名字是现在的名字模板、阵营是现在的阵营（#1743） */
  private def matchesRank(q: Squad): Boolean =
    val mine = seats.filter(_.squad eq q).toList
    BotSquads.rank(q.rank).exists { rk =>
      mine.map(_.slot) == rk.seats && mine.forall(s => s.bot.forall(b => b.charName == rk.nameOf(s.job) && b.camp == Camp.Bots(rk.camp)))
    }

  /**
   * 还没上图的人机（刷出、追上来时挑落点）避不避开安全区：有主人的跟主人站一边、不避（同宝宝，#1712）；
   * 没主人的看档表那一档的阵营（camps.tsv「安全区」，Side.shunsSafeZone，#1743）。上了图的走路按 Hostility.shunsSafeZone 现查。
   */
  private def shuns(rk: BotRank, owned: Boolean): Boolean = !owned && Side.shunsSafeZone(Side.Bots(rk.camp))

  /** 这一组的档表那一档要不要盯（「boss报告」，#1620）：要盯就报一条给服务端记日志 */
  private def report(q: Squad)(e: => Chronicle): Unit =
    if q.standing.isDefined && BotSquads.rank(q.rank).exists(_.watched) then w.out.chronicle(e)

  /** 这一组最早几点补齐：死第一个人起过补齐时长（加掷好的浮动；不缺人、站点不补为空） */
  private def refillAt(q: Squad): Option[Millis] =
    for
      _     <- q.standing
      since <- q.vacantSince
      r     <- q.refill
    yield since + r.afterMs + q.refillShiftMs

  // ---------------- 停服快照（#1748） ----------------

  /** 站点上缺人的组：哪几位死了或空着、从几点起缺人、掷好的补齐浮动（活着的不存，开服照表满血放回） */
  private[world] def freezeGarrisons(): List[FrozenGarrison] =
    squads.toList.flatMap { q =>
      for
        st    <- q.standing
        since <- q.vacantSince
      yield
        val mine = seatsOf(q)
        FrozenGarrison(st.tag, mine.zipWithIndex.collect { case (s, i) if s.bot.forall(_.dead) => i }.toList, since, q.refillShiftMs,
          mine.map(_.slot.options).toList)
    }

  /**
   * 开图满员放好各组之后接上快照：停服时缺人的组撤下那几位、接着从原来的时刻等补齐（补齐分钟照现在的表）。认不出的组
   * （换表删了站点）、各位职业对不上的组（档表改了「一组」，#1775 起逐位比，原来只看位数）照开图满员放，同没有快照。开图时报的「刷出」改成只报留下的人。返回接上了几组。
   */
  private[world] def thawGarrisons(frozen: List[FrozenGarrison]): Int =
    val have = garrisons
    frozen.flatMap(f => have.get(f.tag).map(_ -> f)).count { (q, f) =>
      val mine = seatsOf(q)
      val fits = f.seats == mine.map(_.slot.options).toList
      if fits then
        val mustered = Chronicle.GarrisonMustered(q.home, mates(q).map(_.charName))
        f.fallen.map(mine).foreach { s =>
          s.bot.foreach(clear)
          s.bot = None
          s.corpseGoneAt = None
        }
        q.vacantSince = Some(f.since)
        q.refillShiftMs = f.shiftMs
        w.out.retract(mustered)
        val left = mates(q).map(_.charName)
        if left.nonEmpty then report(q)(Chronicle.GarrisonMustered(q.home, left))
      fits
    }

  /** 这一组的人机位（按档表「一组」的先后） */
  private def seatsOf(q: Squad): Vector[Seat] = seats.toVector.filter(_.squad eq q)

  /** 「boss报告」档各组此刻的样子（管理命令「各 boss 现在怎样」查，#1620） */
  private[world] def garrisonSpots: Vector[GarrisonSpot] =
    squads.toVector.flatMap { q =>
      for
        st <- q.standing
        rk <- BotSquads.rank(q.rank) if rk.watched
      yield
        val members = seats.toVector.filter(_.squad eq q).map { s =>
          val alive = s.bot.filter(b => !b.dead && w.present(b))
          GarrisonMember(s.bot.map(_.charName).getOrElse(rk.nameOf(s.job)), alive.map(b => BossAlive(b.cell, b.hp, b.stats.maxHp)))
        }
        GarrisonSpot(rk.title, q.home, members, refillAt(q))
    }

  /**
   * 补齐（#1570，用户 12-02：一组死后 15 分钟补齐整组）：从死第一个人起过了补齐时长、而且这组没在打人（或已死光）时，
   * 把死了的位按现在的表刷回站点中心（整图随机的重挑一个落点，挑不到就再等一个补齐时长，#1722）。站点不补就不补；表里查不到这档了（换表删了）刷不出人。
   */
  private def refill(): Unit = squads.toVector.foreach { q =>
    for
      st    <- q.standing
      at    <- refillAt(q)
      if w.now >= at
      mine   = seats.filter(_.squad eq q)
      vacant = mine.filter(s => s.bot.forall(_.dead))
      if vacant.size == mine.size || mine.flatMap(_.bot).forall(b => targetOf(b).isEmpty)
    do
      q.vacantSince = None
      landing(q.rank, st.anchor) match
        case None => vacate(q)
        case Some(home) =>
          q.home = home
          vacant.foreach { s =>
            s.bot.foreach(clear)
            s.bot = None
            spawn(s, home)
          }
          report(q)(Chronicle.GarrisonMustered(home, vacant.toVector.flatMap(_.bot).map(_.charName)))
  }

  // ---------------- 每步 ----------------

  /** 每次 tick：尸体到点清掉（连它的宝宝），不补的人机位跟着撤掉；站点上的组到点补齐。 */
  private[world] def run(): Unit =
    seats.toVector.foreach { s =>
      s.corpseGoneAt.filter(_ <= w.now).foreach { _ =>
        s.bot.foreach(clear)
        s.corpseGoneAt = None
        if s.squad.standing.isDefined then s.bot = None else seats -= s
      }
    }
    squads.filterInPlace(q => seats.exists(_.squad eq q))
    lapse()
    pursue()
    refill()

  /** 有主人的（#1709）先过拴绳（离主人太远瞬移回去，同宝宝；主人让休息时不拴），再照打法想事情 */
  private[world] def think(p: Bot): Unit =
    for
      seat <- byBot.get(p.id)
      mind <- minds.get(p.id)
    do
      if p.master.isDefined && !p.dead && !w.hostility.resting(p) then w.retinue.leash(p): Unit
      BotAi.think(w, p, mind, seat.squad.crew)

  /** 同组活着、在图上的人机（含自己） */
  private def mates(q: Squad): Vector[Bot] =
    seats.iterator.filter(_.squad eq q).flatMap(_.bot).filter(b => !b.dead && w.present(b)).toVector

  /**
   * 人机一家的差事（#1865）：领头的人机 p 此刻该不该打 a，照它挑目标的策略（Targeting.wants：守点是警戒圈里的真人一家、追杀是悬赏目标一家，
   * 都另加结了仇的）。它的宝宝找目标问这里（Houses.followerWants），所以宝宝只打主人能打的。不归 Bots 管的人机为否。
   */
  private[world] def wants(p: Bot, a: Actor): Boolean =
    (for
      seat <- byBot.get(p.id)
      mind <- minds.get(p.id)
    yield seat.squad.crew.aim.wants(w, p, mind, a)).getOrElse(false)

  /** 人机正在打谁（各自选，BotAi.watch） */
  private[world] def targetOf(p: Player): Option[ActorId] = minds.get(p.id).flatMap(_.focus)

  /** 本图人机的组（测试、BotAi 看） */
  private[world] def squadOf(p: Player): Option[Squad] = byBot.get(p.id).map(_.squad)

  /** 这个人机在人机档表里的那一档（现查生效的表；表里没这档了为空） */
  private[world] def rankOf(b: Bot): Option[BotRank] = squadOf(b).flatMap(q => BotSquads.rank(q.rank))

  /** 钉在原地的人机：档表「推不动」的那档（#1652；冲撞、抗拒火环、狮子吼、气功波、寒冰掌都认它，#1775、#1779 合成一处） */
  private[world] def unpushable(b: Bot): Boolean = rankOf(b).exists(_.unpushable)

  /**
   * 人机死了（Vitals.kill 调）：归属者拿经验（档表的经验，已含倍率；照打怪经验分给附近队友）、身上每件装备按档表的掉率掉地上
   * （交给 Vitals.shed，和玩家被杀共用；带归属者的掉落保护），另照人机爆率表掉火龙珠等（#1625）。试炼房的对手交给 Trials 判胜负，
   * 算赢才照同样的表给挑战者（#1658，用户 12-04 定和卧龙山庄统一）。
   * 尸体照怪的时长留着。站点上的组记下从什么时候起缺人（补齐从这时算）；「boss报告」档的报一条死亡日志（#1620），雇佣兵报一条契约结束（#1882）。
   * by：最后一下的来源（已不在图上、没人杀为空）；赏金结算按背后的主人算（宝宝、雇佣兵算主人），日志写明是主人的哪个雇佣兵（Retinue.blame）。
   */
  private[world] def slain(p: Bot, by: Option[Actor]): Unit =
    byBot.get(p.id).foreach { seat =>
      val q      = seat.squad
      val owner  = w.vitals.spoilsTo(p)
      val killer = by.flatMap(w.retinue.ownerOf).map(_.charName)
      // 照档表给经验、掉身上装备、掷人机爆率表，掉的东西归 o
      def spoil(o: Player): Vector[ItemInstance] =
        BotSquads.rank(q.rank).fold(Vector.empty[ItemInstance]) { rk =>
          w.vitals.killExp(o, rk.exp)
          w.vitals.shed(p, BotSquads.deathDrop(rk), Some(o.charName)) ++ extras(rk, p, o)
        }
      val lost: Vector[ItemInstance] = q.origin match
        case Origin.Foe(_) => w.trials.foeDown(spoil)
        case _             => owner.fold(Vector.empty[ItemInstance])(spoil)
      p.claim = None
      q.origin match
        case Origin.Hired(h) =>
          p.master.flatMap(w.player).foreach { o =>
            w.out.notice(o, s"你的雇佣兵${p.charName}死了", Tone.Bad)
            val end = if o.dead then HireEnd.MasterDied else HireEnd.Slain(by.map(foe))
            w.out.chronicle(Chronicle.HireEnded(o.charName, p.charName, h.tier, h.job, h.left(w.now).leftMs, end))
          }
        case Origin.Hunter(c) => w.bounties.fell(c.id, p.charName, p.cell, killer, w.now)
        case _                => ()
      seat.corpseGoneAt = Some(w.now + World.CorpseMs)
      vacate(q)
      report(q)(Chronicle.GarrisonSlain(p.charName, p.cell, owner.map(_.charName), by.flatMap(w.retinue.lastHit), lost, refillAt(q)))
    }

  /**
   * 日志里写打死雇佣兵的是谁（#1882）：背后有玩家的写玩家（经过雇佣兵的写明哪个，Retinue.blame），没主人的人机和它的宝宝写人机名，
   * 野怪写怪名
   */
  private def foe(a: Actor): String =
    w.retinue.blame(a).map(n => s"「$n」")
      .orElse(w.retinue.ownerOf(a).map(b => s"人机「${b.charName}」"))
      .getOrElse(a match
        case m: Monster => s"怪物「${m.defn.name.value}」"
        case _          => "不明来源")

  /** 有主人的人机在日志里怎么称呼（#1882）：雇来的是「雇佣兵」，别的（测试里放的、没契约跟来的随从）是「人机随从」 */
  private[world] def title(b: Bot): String = squadOf(b).map(_.origin) match
    case Some(Origin.Hired(_)) => "雇佣兵"
    case _                     => "人机随从"

  /** 身上装备之外另掉的：人机爆率表 bot-drops.tsv 这档的行（#1625），掷法同打怪、不限件数，给归属者 */
  private def extras(rk: BotRank, p: Bot, owner: Player): Vector[ItemInstance] =
    given Rng = w.rngOf
    w.vitals.spill(Tuning.current.botDrops.on(rk.key, p.job), p.cell, owner, identity)

  /**
   * 人机离开本图（尸体清掉、到期、收起、换表撤掉都走这里）：人和它的随从离开本图，有主人的从主人的随从名单里拿掉
   * （#1737：原来只在死时拿掉，到期、收起的雇佣兵编号一直留在主人名单里；死时 Vitals.kill 已拿过一次，再拿无害）
   */
  private def clear(p: Bot): Unit =
    w.retinue.release(p): Unit
    w.retinue.depart(p)
    if w.present(p) then w.remove(p)
    byBot.remove(p.id): Unit
    minds.remove(p.id): Unit

  // ---------------- 有主人的人机（#1709 跟着换图，#1710 跟着主人走） ----------------

  /**
   * 给 owner 刷一个跟着他的人机（rank 档、job 职业、level 级，不给照档表）：在主人身边刷出、认他做主人，
   * 自己一组、跟着主人走、挑目标用护主（Escort）；死了不重刷。返回刷出的人机（档表没这档、定不出等级为空）。
   * 可以刷在安全区里（主人在城里，同宝宝）。没有契约、不会自己走（测试里放的；雇佣兵走 hire）。
   */
  private[world] def enlist(rank: String, job: Job, owner: Player, level: Option[Int] = None): Option[Bot] =
    attend(rank, job, owner, Origin.Tagalong, level)

  /** 在主人身边刷一个跟着他的人机（自己一组，来路是雇来的或跟来的），认他做主人 */
  private def attend(rank: String, job: Job, owner: Player, origin: Origin, level: Option[Int] = None): Option[Bot] =
    val q = form(rank, origin, List(fixed(job)), owner.cell, level)
    mates(q).headOption.map { b =>
      w.retinue.bind(b, owner)
      b
    }

  // ---------------- 雇佣兵（#1712） ----------------

  /**
   * 给 owner 雇一个 tier 档、job 职业的雇佣兵（钱和名额 PlayerOps.hire 查过）：照人机雇佣表 bot-hire.tsv 那一档引用的人机刷在主人身边，
   * 跟 termMs（雇时挑的时长，#1744）。返回刷出的人机（表里没这档、刷不出为空）。
   */
  private[world] def hire(owner: Player, tier: GearTier, job: Job, termMs: Long): Option[Bot] =
    engage(owner, Hire(w.newUid().value, tier, job, OnlineClock.running(termMs, w.now)))

  /**
   * 存档里的契约放回身边（上线、从试炼房出来）：照现在的雇佣表刷一个新的（满血满药），接着算剩下的时长。
   * 表里没这一档了就作废，告诉主人。
   */
  private[world] def rehire(owner: Player, h: Hireling): Unit =
    if engage(owner, Hire.resume(h, w.now)).isEmpty then
      w.out.notice(owner, s"${h.tier.label}${h.job.label}雇佣兵现在不雇了，契约作废", Tone.System)
      w.out.chronicle(Chronicle.HireEnded(owner.charName, HireRules.nameOf(h.tier, h.job), h.tier, h.job, h.leftMs, HireEnd.Withdrawn))

  private def engage(owner: Player, h: Hire): Option[Bot] =
    HireRules.open(h.tier).toOption.flatMap(row => attend(row.rank, h.job, owner, Origin.Hired(h)))

  /** p 雇着、此刻在本图跟着的雇佣兵（活着的）和各自的契约，按雇的先后 */
  private[world] def hirelings(p: Player): Vector[(Bot, Hire)] =
    seats.toVector.flatMap { s =>
      s.squad.origin match
        case Origin.Hired(h) => s.bot.filter(b => !b.dead && b.master.contains(p.id)).map(_ -> h)
        case _               => None
    }

  /**
   * 到了该走的时候就走（连它的宝宝）：雇佣兵契约到期（告诉主人）、赏金猎人追的悬赏结束了（目标被杀、到时间、作废）。
   * 别的来路没有期限。
   */
  private def lapse(): Unit = squads.toVector.foreach { q =>
    q.origin match
      case Origin.Hired(h) if h.clock.over(w.now) =>
        leave(q)(b => b.master.flatMap(w.player).foreach { o =>
          w.out.notice(o, s"雇佣兵${b.charName}的雇佣期满，走了", Tone.System)
          w.out.chronicle(Chronicle.HireEnded(o.charName, b.charName, h.tier, h.job, 0L, HireEnd.Expired))
        })
      case Origin.Hunter(c) if !w.bounties.active(c.id) => leave(q)(_ => ())
      case _                                             => ()
  }

  /** 一组人机自己走掉（到期、收起）：每个活着的先 farewell（告诉谁一声），再放消失的声音，连宝宝清掉、组撤掉 */
  private def leave(q: Squad)(farewell: Bot => Unit): Unit =
    mates(q).foreach { b =>
      farewell(b)
      w.out.sound(b.cell, Sounds.spaceOut)
    }
    drop(_.squad eq q)

  /** 人机随从离开本图（主人换图、下线）：连它的随从一起收起，人机位、组撤掉（换图的由新图 rejoin 重开） */
  private[world] def dismiss(b: Bot): Unit = drop(_.bot.exists(_ eq b))

  /** 换图要带走的一个人机随从：档和它此刻的存档 data（不在人机位上的为 None） */
  private[world] def retainer(b: Bot, data: CharacterData): Option[Retainer] =
    byBot.get(b.id).map { s =>
      val hire = s.squad.origin match
        case Origin.Hired(h) => Some(h.left(w.now))
        case _               => None
      Retainer(s.squad.rank, data, hire)
    }

  /**
   * 跟着主人换图来的人机随从放回本图（Roster.place 调）：照存档原样建出来（装备极品、血蓝、技能、它的宝宝都照旧），
   * 档位带来的画面放大、走跑快慢、自带属性现查档表；认回主人，自己一组、跟着主人（Escort，#1710；挑目标用护主）。
   */
  private[world] def rejoin(owner: Player, r: Retainer): Unit =
    BotSquads.rank(r.rank) match
      case Some(_) =>
        val q = newSquad(r.rank, r.hire.fold(Origin.Tagalong)(h => Origin.Hired(Hire.resume(h, w.now))))
        w.retinue.bind(revive(q, r.rank, r.data), owner)
      // 档已不在表里（换表改名、删了，#1747）：照原样放回会变成没打法、不喝药、放大快慢不对的样子。有契约的照现在的雇佣表重雇（满血满药、接着算剩下的时长），没契约的不放回
      case None => r.hire.foreach(rehire(owner, _))

  /**
   * 照存档原样建出一个人机（装备极品、血蓝、技能、剩的药符、它的宝宝都照旧，落在 d.place），坐进 q 的一个新人机位：
   * 跟着主人换图来的随从（rejoin）、收起来又追上来的赏金猎人（#1723）共用。档位带来的画面放大、走跑快慢、自带属性现查档表。
   */
  private def revive(q: Squad, rank: String, d: CharacterData): Bot =
    val s = Seat(q, fixed(d.job), Some(d.level))
    seats += s
    // 档位先挂上，进图重算属性时自带属性（bot-stats.tsv）才算得进去
    val p = w.roster.place(d, Carried()) { (id, cell) =>
      val b = Bot(id, d.name, d.job, d.sex, d.hair, cell, d.dir, w.now)
      b.rank = Some(rank)
      BotSquads.rank(rank).foreach { rk =>
        b.gait = rk.gait.map(g => Gait(g.walkMs, g.runMs))
        b.scale = rk.scalePct
        b.side = Camp.Bots(rk.camp)
        // 存档里只有包裹、没记药的用途：照现在的表认（换图前后表一般没换；档已不在表里的雇佣兵由 rejoin 照现表重雇，#1747）
        b.drugs = BotSquads.drugs(rk, d.job)
      }
      b
    }
    seat(s, p)
    p

  // ---------------- 赏金猎人（#1723） ----------------

  /** 悬赏的猎人几点追上来（悬赏 id → 时刻）：目标在本图、这份的猎人还没上图时定，目标离开本图就清掉 */
  private val due = mutable.Map.empty[Long, Millis]

  /**
   * 每步（结束了的悬赏猎人已由 lapse 收走）：本图在线的目标身上还没上图的悬赏，到时刻就追上来
   * （进图、刚被悬赏后 bountyCatchUpMs；试炼房不跟）。没地方放（目标周围都是安全区等）就再等一轮。
   */
  private def pursue(): Unit =
    due.filterInPlace((id, _) => w.bounties.active(id))
    if !BountyRules.barred(w.mapDef) then
      for
        p <- w.players.toVector if w.present(p)
        b <- w.bounties.on(p.charName) if b.pack != Pack.Afield
      do
        val at = due.getOrElseUpdate(b.id, w.now + BountyRules.catchUpMs)
        if w.now >= at then
          due.remove(b.id)
          val avoid = BountyRules.open(b.tier).toOption.flatMap(r => BotSquads.rank(r.rank)).forall(shuns(_, owned = false))
          arrival(p.cell, avoid) match
            case None       => due(b.id) = w.now + BountyRules.catchUpMs
            case Some(spot) => w.bounties.launch(b.id).foreach(dispatch(p, _, spot))

  /**
   * 猎人追上来放在哪：离目标 bountyArriveMin～bountyArriveMax 格、人机能去的一格；那一圈没有（目标深在城里）就一圈圈往外找（每圈远一倍），
   * 出了图还没有为空。
   */
  private def arrival(from: Cell, avoid: Boolean): Option[Cell] =
    val edge = math.max(w.terrain.width, w.terrain.height)
    @scala.annotation.tailrec def ring(near: Int, far: Int): Option[Cell] =
      BotAi.ringSpot(w, from, near, far, avoid) match
        case found @ Some(_)       => found
        case None if far >= edge   => None
        case None                  => ring(far, far + far)
    ring(BountyRules.arriveMin, BountyRules.arriveMax)

  /**
   * 一份悬赏的猎人追上来放在 spot：刚下的单照现在的悬赏表那一档刷 alive 个（满血满药），收起来过的照原样放回（不回满）；
   * 告诉目标。表里没这一档了就作废。
   */
  private def dispatch(p: Player, b: Bounty, spot: Cell): Unit =
    val nobody = b.pack match
      case Pack.Stowed(hunters)     => hunters.isEmpty
      case Pack.Fresh | Pack.Afield => b.alive <= 0
    BountyRules.open(b.tier).toOption.map(_.rank) match
      case None => w.bounties.void(b.id, w.now)
      // 没人可派（登记里活着的已是 0，正常走不到：最后一个死时就结束了）：作废，免得永远挂着（#1737）
      case Some(_) if nobody => w.bounties.void(b.id, w.now)
      case Some(rank) =>
        val origin = Origin.Hunter(Chase(b.id, b.target))
        val q = b.pack match
          case Pack.Stowed(hunters) =>
            val fresh = newSquad(rank, origin)
            hunters.foreach(d => revive(fresh, rank, d.copy(place = Place(w.mapId, spot))))
            fresh
          case Pack.Fresh | Pack.Afield =>
            form(rank, origin, List.fill(b.alive)(fixed(b.job)), spot)
        // 一个都没摆下（空地刚被占等）：同 arrival 找不到空地，猎人照原样交回登记、等下一轮再追（#1747；
        // #1737 曾作废，雇主收到「这一档不雇了」、钱不退，说错了原因）
        if mates(q).isEmpty then
          drop(_.squad eq q)
          w.bounties.stow(b.id, b.pack match
            case Pack.Stowed(hunters)     => hunters
            case Pack.Fresh | Pack.Afield => Nil)
          due(b.id) = w.now + BountyRules.catchUpMs
        else w.out.notice(p, s"${mates(q).size} 个赏金猎人追上来了（${b.employer}的悬赏，还剩 ${BountyRules.leftText(b.leftMs)}）", Tone.Bad)

  /**
   * 目标离开本图（换图、下线）：追他的猎人各自此刻的样子（血蓝、剩的药符、它的宝宝）收起来交回悬赏登记、从图上消失，
   * 等他到了别的图再追上去；停表。人机不会被悬赏。
   */
  private[world] def flee(p: Player): Unit = p match
    case _: Bot => ()
    case _: Person =>
      w.bounties.on(p.charName).foreach(b => due.remove(b.id))
      squads.toVector.foreach { q =>
        q.origin match
          case Origin.Hunter(c) if c.target == p.charName =>
            w.bounties.stow(c.id, mates(q).toList.map(w.roster.snapshot))
            leave(q)(_ => ())
          case _ => ()
      }
      w.bounties.depart(p.charName, w.now)

  /** 目标进了本图（上线、换图）：开表（试炼房不计时）；猎人由 pursue 到点放出 */
  private[world] def hunted(p: Person): Unit = w.bounties.arrive(p.charName, !BountyRules.barred(w.mapDef), w.now)

  /** 真人死了：杀他的是追他的赏金猎人（它的宝宝算它）就告诉悬赏登记：他身上的悬赏全部结束（用户 12-07 定：被杀死一次） */
  private[world] def felled(p: Person, killer: Option[ActorId]): Unit =
    for
      k <- killer.flatMap(w.actor).flatMap(w.retinue.ownerOf)
      q <- squadOf(k)
    do
      q.origin match
        case Origin.Hunter(c) if c.target == p.charName => w.bounties.caught(p.charName, k.charName, w.now)
        case _                                           => ()

  /** 人机坐上这个位，开始想事情 */
  private def seat(s: Seat, p: Bot): Unit =
    s.bot = Some(p)
    s.corpseGoneAt = None
    byBot(p.id) = s
    minds(p.id) = BotMind(w.now)

  /**
   * 在 near 附近刷出这个位的人机：照档表那一档起名字、定等级、穿套装（每件照打怪爆装备掷极品，#1689）、带药符，学会技能，满血满蓝，画面放大和走跑快慢（#1570）。
   * 表里查不到这档了（换表删了）或定不出等级就不刷。
   */
  private def spawn(s: Seat, near: Cell): Unit =
    for
      rk    <- BotSquads.rank(s.squad.rank)
      level <- s.level.orElse(rk.level)
    do
      val rng  = w.rngOf
      // 随机职业的位每次刷出重挑（#1722）；定了的不掷，随机数序列和以前一样
      s.job = s.slot.options match
        case List(j) => j
        case opts    => opts(rng.random(opts.size))
      // 找能去的空格（#1747：原来只看最近的一格，它在安全区里就刷在 near 上）
      val cell = w.freeCellNear(near, Tuning.current.botRules(BotRuleParams.spawnSpread), BotAi.allowed(w, _, shuns(rk, s.squad.origin.owned))).getOrElse(near)
      val sex  = Sex.fromOrdinal(rng.random(Sex.values.length))
      val hair = 1 + rng.random(2) // 发型 1、2 两种（人物发型素材）
      val p    = Bot(w.newActorId(), rk.nameOf(s.job), s.job, sex, hair, cell, Dir.fromCode(rng.random(Dir.values.length)), w.now)
      p.level = level
      p.gait = rk.gait.map(g => Gait(g.walkMs, g.runMs))
      p.scale = rk.scalePct
      p.rank = Some(rk.key)
      p.side = Camp.Bots(rk.camp)
      // 身上每件照怪物爆装备的规则掷一次极品和加持久（用户 12-06 #1689 定：人机因此变强，死了掉下来带着这份极品）
      BotSquads.outfit(rk, s.job, sex).foreach { (place, name) =>
        for d <- w.catalog.item(name); it <- w.newItem(name) do p.worn(place) = RandomUpgrade.monsterDrop(it, d, w.mapId)(using rng)
      }
      // 带的药符照档表，不看这张图的许喝药规矩（带了就喝，用户 12-07 #1707）
      BotSquads.supplies(rk, s.job).zipWithIndex.foreach { case ((name, count), i) =>
        if i < p.bag.length then p.bag(i) = w.newItem(name).map(_.copy(count = count))
      }
      p.drugs = BotSquads.drugs(rk, s.job)
      // 新技能照学习等级学（#1772）
      p.skills ++= BotSquads.learned(s.job, level, BotTactics.of(rk)(mir.tuning.BotParams.skillLevel), w.catalog.skill)
        .map((sk, lv) => LearnedSkill(sk.id, lv, 0, None))
      p.longHitOn = true
      p.attackMode = AttackMode.All
      w.vitals.restore(p, Hp(Int.MaxValue), Mp(Int.MaxValue))
      w.enter(p)
      w.out.sound(p.cell, Sounds.spaceIn)
      escort(p)
      seat(s, p)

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
 * 一组人机怎么来的（#1738：原来由站点、雇佣、追杀三个可空字段拼出来，能拼出「既雇佣又追杀」）。用哪种组层（Bots.crewOf）、
 * 死了给什么、补不补、到不到期都从它推：
 *  - Station：站点上的组（#1570、#1626）：standing 认站点，order 是开组时的打法（换表改打法后以组层 Formation.order 为准）；死了的位照站点的补齐（Squad.refill）整组补齐；
 *  - Drill：测试和临时放的一组（Bots.muster），按 order 守点或巡逻，死了不补；
 *  - Foe：试炼房的对手（#1515），守着 at；死了交给 Trials 判胜负，算赢才照档表和人机爆率表给挑战者（#1658）；
 *  - Hired：雇佣兵（#1712），跟着主人，契约到期自己走；死了告诉主人；
 *  - Tagalong：跟着主人、没有契约的人机（测试里放的、跟着主人换图来的），同雇佣兵护主；
 *  - Hunter：赏金猎人（#1723），追悬赏的目标，悬赏结束就走；死了报给悬赏登记。
 * 除了试炼房的对手，死了都照人机档表那一档给归属者经验、身上每件按掉率掉地上，另掉的照 bot-drops.tsv（#1625）。
 * 组层（Bots.crewOf）连同挑目标的策略也从它推（#1743）：站点、临时、试炼房对手守点警戒，雇来的和跟来的护主，赏金猎人追杀。
 */
enum Origin:
  case Station(standing: Standing, order: BotOrder)
  case Drill(order: BotOrder)
  case Foe(at: Cell)
  case Hired(contract: Hire)
  case Tagalong
  case Hunter(chase: Chase)

  /** 花钱叫来的是哪种用途（人机雇佣表「用途」）；别的来路为空 */
  def paid: Option[PaidUse] = this match
    case Hired(_)  => Some(PaidUse.Hire)
    case Hunter(_) => Some(PaidUse.Bounty)
    case Station(_, _) | Drill(_) | Foe(_) | Tagalong => None

  /**
   * 有主人：跟主人站一边，阵营、安全区都照主人（同宝宝）。花钱叫来的照用途（PaidUse.owned，「有没有主人」只在那一处定，#1747），
   * 跟来的（测试里放的随从）有，站点、临时、试炼对手没有。
   */
  def owned: Boolean = this match
    case Tagalong                         => true
    case Station(_, _) | Drill(_) | Foe(_) => false
    case Hired(_) | Hunter(_)             => paid.exists(_.owned)

/** 站点上的组（#1570）：tag 认这一组（Outposts 换表时按它增删），anchor 站点中心（补齐刷在这里；空 = 整图随机落点，每次重挑，#1722） */
final case class Standing(tag: String, anchor: Option[Cell])

/**
 * 一组人机的账（Bots 管：刷出、补齐、换表重刷、死了给什么）：rank 人机档表的哪一档（组里都是这一档），origin 怎么来的；
 * crew 是给个人打法层看的组层（同伴、警戒、没目标时去哪，BotCrew.scala，#1714；由 origin 定）；目标各自选（BotMind.focus）。
 */
final class Squad(val key: Int, val rank: String, val origin: Origin, private[world] val crew: Crew):
  /** 站点上、死了补齐的组认哪个站点；别的来路为空 */
  def standing: Option[Standing] = origin match
    case Origin.Station(st, _) => Some(st)
    case _                     => None
  /** 站点上的组怎么补齐（站点表「补齐分钟」「补齐浮动%」；开组、换表时照表写上，空 = 不补；别的来路为空） */
  private[world] var refill: Option[BotRefill] = None
  /** 站点上的组从什么时候起缺人（死第一个人的时刻；补齐后清掉） */
  private[world] var vacantSince: Option[Millis] = None
  /** 这次补齐时刻的浮动（毫秒，可负；开始缺人时掷，#1722） */
  private[world] var refillShiftMs: Long = 0L
  /** 站点上的组上次刷在哪（写了中心的就是中心；boss 现状里报的站点位置） */
  private[world] var home: Cell = Cell(0, 0)

/** 一组赏金猎人追的悬赏（#1723）：id 是全服悬赏登记里的那一份，target 目标的角色名 */
final case class Chase(id: Long, target: String)

/** 在场雇佣兵的契约（#1712）：clock 只算主人在线的时间（在场时一直走着）；存档、换图时换成剩多久（Hireling） */
final case class Hire(ticket: Long, tier: GearTier, job: Job, clock: OnlineClock):
  def left(now: Millis): Hireling = Hireling(ticket, tier, job, math.max(0L, clock.left(now)))

object Hire:
  /** 从存档、换图带来的契约接着算 */
  def resume(h: Hireling, now: Millis): Hire = Hire(h.ticket, h.tier, h.job, OnlineClock.running(h.leftMs, now))

/** 一个人机此刻的心思：下次想事的时刻、上次喝药、正在打谁。 */
final class BotMind(born: Millis):
  private[world] var nextThink: Millis = born
  private[world] var lastPotion: Millis = Millis.zero
  /** 正在打的：玩家（或身边没玩家时打它的宝宝） */
  private[world] var focus: Option[ActorId] = None
  /** 上次换目标的时刻 */
  private[world] var focusSince: Millis = Millis.zero
  /** 开打时的警戒中心（巡逻的定在开打的地方，BotAi.watch）；没目标时为空 */
  private[world] var ground: Option[Cell] = None
  /** 道士上一招放的是辅助（补召、加血、加防、加魔防），有目标时下一招要先攻击（BotAi.taoist，用户 12-03 #1604） */
  private[world] var owesAttack: Boolean = false
  /** 上次做了事（走动、出手）或没目标的时刻：有目标时离现在太久算发呆（BotAi.watchdog，#1707） */
  private[world] var lastActive: Millis = born
  /** 上次在施法距离内挪步的时刻（走位打分 BotSteps，隔 dodgeGapMs 才再挪，#1853；原躲近战 #1716） */
  private[world] var lastStep: Millis = Millis.zero
  /** 上次想事情时身上有魔法盾（没了就马上再想一次，BotAi.think，#1716） */
  private[world] var shielded: Boolean = false
  /** 看门狗报了发呆（走不到、找不到路）的目标和报的时刻：botStallMs 内不当目标，换别的打（BotAi.watchdog，#1860） */
  private[world] var shunned: Map[ActorId, Millis] = Map.empty

  /** 放下目标 */
  private[world] def forget(): Unit =
    focus = None
    ground = None
