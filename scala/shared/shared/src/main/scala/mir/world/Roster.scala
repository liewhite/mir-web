package mir.world

import mir.core.*
import mir.model.*
import mir.protocol.*
import mir.data.MonsterDef

/** 玩家怎么进的这张图：上线（登录、顶号、掉线重连）还是从别的图换过来（#1968：死亡补报只在上线时发） */
enum Entry:
  case Login, Travel

/** 玩家进出本图：上线进图（从存档建人、带上宝宝和状态）、下线、存档快照、传送和换图。 */
final class Roster(w: World):

  /**
   * 玩家进图：位置用存档里的格子（被占就找附近空格）。返回他在本图的对象编号。
   * account 是登录的账号（卧龙山庄没开放时按它放行，#1570）；本机模式、测试为空。
   * 数据表里已不存在的物品、技能丢掉（旧存档不会把游戏弄坏）。entry：上线还是换图过来。
   */
  def join(data: CharacterData, carried: Carried = Carried(), account: Option[String] = None, entry: Entry = Entry.Login): ActorId =
    val p = place(data, carried)(Person(_, data.name, data.job, data.sex, data.hair, _, data.dir, w.now, account))
    // 死着下线（含页面在后台时死了、接着掉线）的已在城里复活：补报死在哪、被谁杀、掉了什么（#1915）。
    // 只在上线时补：死着被送出图的（试炼打赢后在房里死了，#1968）当时已看到死亡提示，不报「你下线前……」
    if entry == Entry.Login && data.hp.value <= 0 then w.out.notice(p, data.death.fold(DeathNote.unrecorded)(_.replay(w.catalog)), Tone.Bad)
    p.guild = w.hall.badge(p.charName)
    w.trials.arrive(p)
    w.bots.hunted(p)
    p.id

  /**
   * 把一个角色放上本图（真人上线换图、跟着雇主换图的人机，Bots.rejoin）：make 用编号和落脚格建出角色。
   * 存档里的宝宝放回身边，换图跟来的人机随从（Carried.retainers，#1709）交给 Bots 放回。
   */
  private[world] def place[P <: Player](data: CharacterData, carried: Carried)(make: (ActorId, Cell) => P): P =
    val cell = w.freeCellNear(data.place.cell).getOrElse(data.place.cell)
    val p    = make(w.newActorId(), cell)
    def valid(it: ItemInstance): Option[ItemInstance] = w.catalog.item(it.name).map(_ => it)
    p.level = data.level
    p.exp = data.exp
    p.gold = restoreGold(p, data.gold)
    data.bag.take(Capacity.bag).zipWithIndex.foreach((it, i) => p.bag(i) = it.flatMap(valid))
    data.belt.take(Capacity.belt).zipWithIndex.foreach((it, i) => p.belt(i) = it.flatMap(valid))
    data.worn.foreach((s, it) => valid(it).foreach(p.worn(s) = _))
    p.storage.load(data.storage.flatMap(valid), data.shelves)
    Inventory.normalize(w.catalog, p) // 旧存档补数量、同名可叠的并成一叠（#1159）
    p.skills ++= data.skills.filter(s => w.catalog.skill(s.id).isDefined)
    p.settings = data.settings
    p.longHitOn = data.longHitOn
    p.wideHitOn = data.wideHitOn
    p.social = data.social
    p.pkPoints = math.max(0, data.pkPoints)
    p.attackMode = data.attackMode
    carried.statuses.foreach(t => p.statuses.put(t.status, t.until))
    p.statuses.until(StatusKind.Paralyzed).foreach(p.busyUntil = _)
    // 不许喝的药（试炼房只许蓝药，#1515、#1562）：池里没回完的也不接着回
    val drugs = mir.rules.Drugs.at(w.mapDef)
    // 下一拍从进图起算（#1737：停服重启后带回来的节拍是停服前的时刻，会一口补回停服期间欠的拍）
    val nextTick = w.now + mir.rules.Refill.tickMs(p.level).toLong
    p.refill = carried.refill.map(r => Refilling(mir.rules.Refill.admitted(r.pools, drugs), nextTick)).filterNot(_.pools.isEmpty)
    p.trial = carried.trial.orElse(data.trial) // 换图带着走的、掉线时留在存档里的（#1516）
    carried.pkDecayAt.foreach(p.pkDecayAt = _)
    p.petMode = carried.petMode
    p.brawlAt = carried.brawlAt
    p.revivedAt = carried.revivedAt
    p.positionMovedAt = carried.positionMovedAt
    p.probedAt = carried.probedAt
    p.swordCharge = carried.sword
    p.cooldown ++= carried.cooldowns.filter((_, until) => until > w.now)
    w.vitals.restore(p, data.hp, data.mp)
    w.enter(p)
    w.out.tell(p, ServerMsg.EnterMap(p.id, w.mapId, p.cell, p.dir, w.now))
    w.out.sound(p.cell, Sounds.spaceIn)
    val (kept, dropped) = PetData.capTamed(data.pets ++ carried.pets)
    if dropped > 0 then
      w.out.notice(p, s"诱惑来的宝宝最多 ${mir.rules.SpellRules.TamedMax} 只，多出的 $dropped 只已经散去", Tone.System)
    // 试炼房里（#1515，用户 12-01 定）、卧龙山庄（#1570）：诱惑宝宝寄存在身上，出来时寄存的随存档带到下一张图放回
    val (pets, parked) =
      if barsTamed(p) then kept.partition(pd => mir.rules.SpellRules.isSummoned(pd.kind)) else (kept, Nil)
    p.parkedPets = parked
    if parked.nonEmpty then parkedNote(p, parked.size)
    pets.foreach(bring(p, _))
    w.vitals.refreshPets(p) // 下线、换图期间换了表的按现在的表算（#1588；召唤的加成仍是召唤那一刻的，#1827）
    recall(p, data.hires, carried.retainers)
    p

  /**
   * 人机随从放回身边：换图跟来的（retainers）照原样放回；雇佣兵（#1712）的契约 hires 里没跟来的（上线、从试炼房出来）照现在的表刷新的，
   * 同一份契约（ticket）跟来了就不再刷。这张图雇佣兵不许进（试炼房）就都在外面等、不计时（同诱惑宝宝寄存）。
   */
  private def recall(p: Player, hires: List[Hireling], retainers: List[Retainer]): Unit =
    val barred           = mir.rules.HireRules.barred(w.mapDef)
    val (benched, back)  = retainers.partition(r => barred && r.hire.isDefined)
    val came             = retainers.flatMap(_.hire).map(_.ticket).toSet
    val (wait, summon)   = hires.filterNot(h => came(h.ticket)).partition(_ => barred)
    back.foreach(w.bots.rejoin(p, _))
    summon.foreach(w.bots.rehire(p, _))
    p.parkedHires = benched.flatMap(_.hire) ++ wait
    if p.parkedHires.nonEmpty then w.out.notice(p, s"雇佣兵不能进这里，${p.parkedHires.size} 个在外面等你（等的时候不计时），出去后回到身边", Tone.System)

  /**
   * 召出一只召唤宝宝 md（召唤技能 lv 级、按主人现在的道术上限加成）放在 at 附近：召唤法术和人机道士开局带满宝宝（#1562）共用。
   * 不查名额、不扣符扣蓝（调用方管）。放不下为 None。
   */
  private[world] def conjure(p: Player, md: MonsterDef, lv: Int, at: Cell): Option[Monster] =
    // 人机一边的宝宝不刷进安全区（#1747）：宝宝站主人那一边，按主人查
    w.spawner.spawnMonster(md, None, at, 1, w.grid.sideAllows(p)).map { m =>
      w.retinue.bind(m, p)
      m.petLevel = lv
      MonsterAi.petPace(m)
      val how = mir.rules.Summoning(lv, p.stats.sc.hi)
      m.summoning = Some(how)
      w.vitals.shape(m, how.body(md))
      m
    }

  /** 把一只宝宝（存档里的样子）放到主人身边 */
  private def bring(p: Player, pd: PetData): Unit =
    w.catalog.monster(pd.kind).map(petBeside(p, _)).foreach { m =>
      w.retinue.bind(m, p)
      m.petLevel = pd.level
      MonsterAi.petPace(m)
      m.summoning = pd.summoning
      w.vitals.shape(m, pd.body, Some(pd.hp))
      m.cover = Cover.Open
    }

  /** 诱惑来的宝宝不让带的地方：试炼房、卧龙山庄（召唤的骷髅神兽照带；许不许在表里，SpellRules.tamedBan） */
  private def tamedBan(p: Player): Option[mir.rules.TamedBan] = mir.rules.SpellRules.tamedBan(w.mapDef)
  private def barsTamed(p: Player): Boolean = tamedBan(p).isDefined

  private def parkedNote(p: Player, n: Int): Unit =
    tamedBan(p).foreach(b => w.out.notice(p, b.parkedNote(n), Tone.System))

  /**
   * 刷回一只宝宝（上线、换图）：先放主人身边，再往外最多 PetSearchRadius 格找空格；还找不到（窄通道里人怪站满）
   * 就叠在主人脚下（同玩家穿怪，一格可以叠着几个，宝宝走开就分开），并记一行日志。宝宝一定带得回来（#1402：
   * 原先只找 3 格，十几只宝宝在窄处放不下的直接丢了、也没提示）。
   */
  private def petBeside(p: Player, d: MonsterDef): Monster =
    w.spawner.spawnMonster(d, None, p.cell, 1, w.grid.sideAllows(p))
      .orElse(w.freeCellNear(p.cell, Roster.PetSearchRadius, w.grid.sideAllows(p)).map(w.spawner.place(d, None, _)))
      .getOrElse {
        w.out.chronicle(Chronicle.PetStacked(p.charName, d.name, p.cell))
        w.spawner.place(d, None, p.cell)
      }

  /**
   * 玩家下线：取出存档（带着活着的宝宝，#1383；雇佣兵只存契约，#1712），人和随从从图上消失。
   */
  def leave(id: ActorId): Option[CharacterData] = w.player(id).map { p =>
    w.bots.flee(p)
    w.trials.left(p, TrialExit.Dropped)
    w.casino.dropped(p) // 牌桌上的筹码先换回金币（#1774）；已全押的留在这一手里，打完分到的记待领（#1779）
    val data = snapshot(p)
    w.remove(p)
    w.retinue.depart(p)
    data
  }

  /**
   * 存档里的金币：#2100 之前加钱不查上限，过了 21.47 亿翻成负数（12-17 线上刚子）。负数按翻一次还原（Gold.unwrapped），
   * 身上放到上限，多出的记成交易所待领（花掉一些后自动到账，Consignments），并记一条日志。不是负数原样。
   */
  private def restoreGold(p: Player, saved: Gold): Gold =
    if saved.value >= 0 then saved
    else
      val real         = saved.unwrapped.value
      val (kept, over) = mir.rules.Purse.addUpTo(Gold.zero, real)
      val owed        = w.exchange.credit(p.charName, over, "身上放不下的金币", held = false)
      w.out.chronicle(Chronicle.GoldRestored(p.charName, saved.value, real, owed.fold(0L)(_ => over)))
      w.out.checkpoint(p) // 马上存档：待领已写库，存档还是负数时再读一次会再记一笔
      kept

  /** 在线玩家的存档（定时保存用）。 */
  def snapshot(id: ActorId): Option[CharacterData] = w.player(id).map(snapshot)

  private[world] def snapshot(p: Player): CharacterData =
    val (stored, shelves) = p.storage.save
    CharacterData(
      name = p.charName, job = p.job, sex = p.sex, hair = p.hair, level = p.level, exp = p.exp, gold = withChips(p),
      hp = Hp(p.hp), mp = Mp(p.mp), place = Place(w.mapId, p.cell), dir = p.dir,
      bag = p.bag.toVector, belt = p.belt.toVector, worn = p.worn.toMap, storage = stored, shelves = shelves,
      skills = p.skills.toList, settings = p.settings, longHitOn = p.longHitOn, wideHitOn = p.wideHitOn,
      social = p.social, pkPoints = p.pkPoints, attackMode = p.attackMode, pets = petsOf(p), trial = p.trial,
      hires = w.bots.hirelings(p).map(_._2.left(w.now)).toList ++ p.parkedHires,
      death = if p.dead then p.death else None
    )

  /**
   * 存档里的金币：身上的加上牌桌上记账的筹码（#1774，见 Casino：服务端崩溃时拿回上一手结束时的筹码；人机不会入座）。
   * 入座时已挡住加起来超过金币上限的情况。
   */
  private def withChips(p: Player): Gold =
    mir.rules.Purse.addUpTo(p.gold, w.casino.banked(p))._1

  /**
   * 活着的召唤宝宝各占哪个召唤名额（SpellRules.summonedAs：白虎算骷髅、大神兽算神兽），一只一项。
   * 召唤时查名额、人机补召、发给本人（SelfStatus.summoned，挂机自动召唤照它数，#1511）都用它。
   */
  private[world] def summoned(p: Player): List[MonsterName] =
    w.retinue.petsOf(p).toList.filter(!_.dead).flatMap(m => mir.rules.SpellRules.summonedAs(m.defn.name))

  /** 活着的宝宝：此刻的形态、血、身板、等级；加上寄存着的诱惑宝宝（#1440）。 */
  private def petsOf(p: Player): List[PetData] =
    w.retinue.petsOf(p).toList.filter(!_.dead).map(m => PetData(m.defn.name, m.hp, m.body, m.petLevel, m.summoning)) ++ p.parkedPets

  /**
   * 把玩家送到某处：同图直接挪过去（像重新进图），别的图交给服务端。
   * 随从（宝宝、有主人的人机，#1709）：同图传送时进攻模式跟过去、休息模式留在原地（#1386，原版宝宝只在 MonsterObject.Run 里离主人太远时瞬移回去，
   * 休息时跳过）。换图一律跟着走（宝宝随存档、人机随 Carried.retainers）：原版休息的宝宝留在旧图、切回进攻才飞过来，
   * 本服每张图是单独的世界，宝宝离开主人的图要改存档和跨图通信，没做。
   */
  private[world] def transfer(p: Player, to: Place): Unit =
    p.engaged = None
    w.casino.left(p) // 传走就离开牌桌，筹码换回金币（#1774）
    if to.map == w.mapId then
      val c = w.freeCellNear(to.cell).getOrElse(p.cell)
      w.grid.teleportActor(p, c)
      p.arrivedAt = w.now
      if p.petMode == PetMode.Attack then w.retinue.gather(p, c)
      w.resetView(p)
      w.out.tell(p, ServerMsg.EnterMap(p.id, w.mapId, p.cell, p.dir, w.now))
      w.out.sound(p.cell, Sounds.spaceIn)
    else
      w.bots.flee(p) // 追他的赏金猎人收起来，到了新图再追上去（#1723）
      w.trials.left(p, TrialExit.Moved)
      w.out.sound(p.cell, Sounds.spaceOut)
      w.out.depart(Departure(p.id, snapshot(p).copy(place = to), carried(p).copy(retainers = retainers(p, to))))
      w.remove(p)
      w.retinue.depart(p)

  /** 在线玩家不进存档、要跟着人走的东西（停服快照用，#1279）。 */
  def carriedOf(id: ActorId): Option[Carried] = w.player(id).map(carried)

  /** 换图、停服时带走的：身上的限时状态、没回完的药和治疗量、下次降 PK 值的时刻、宝宝模式、上次打架的时刻、人机随从（宝宝在存档里，#1383）、剑术蓄力和技能冷却（#1833）。 */
  private def carried(p: Player): Carried =
    // 下毒的人留在这张图：编号到了别的图（或重启后）不算数
    val statuses = p.statuses.all.map {
      case Timed(q: Status.Poisoned, until) => Timed(q.copy(by = None), until)
      case t                                 => t
    }
    Carried(
      Nil, statuses, p.refill, Some(p.pkDecayAt), p.petMode, p.brawlAt, p.trial, retainers(p, Place(w.mapId, p.cell)), p.revivedAt,
      p.swordCharge, p.cooldown.toMap.filter((_, until) => until > w.now), p.positionMovedAt, p.probedAt
    )

  /** 换图跟着走的人机随从（#1709）：活着的，各自的存档（含它的宝宝）落到 to，交给新图的 Bots.rejoin 放回 */
  private def retainers(p: Player, to: Place): List[Retainer] =
    w.retinue.followersOf(p).toList.collect { case b: Bot if !b.dead => w.bots.retainer(b, snapshot(b).copy(place = to)) }.flatten

object Roster:
  /** 刷回宝宝时离主人最远找多少格的空格（25×25 格）；再找不到就叠在主人脚下（#1402）。 */
  def PetSearchRadius: Int = mir.tuning.Tuning.current.world(mir.tuning.WorldParams.petPlaceRadius)
