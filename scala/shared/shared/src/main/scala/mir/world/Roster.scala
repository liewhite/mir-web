package mir.world

import mir.core.*
import mir.model.*
import mir.protocol.*
import mir.data.MonsterDef

/** 玩家进出本图：上线进图（从存档建人、带上宝宝和状态）、下线、存档快照、传送和换图。 */
final class Roster(w: World):

  /**
   * 玩家进图：位置用存档里的格子（被占就找附近空格）。返回他在本图的对象编号。
   * account 是登录的账号（卧龙山庄没开放时按它放行，#1570）；本机模式、测试为空。
   * 数据表里已不存在的物品、技能丢掉（旧存档不会把游戏弄坏）。
   */
  def join(data: CharacterData, carried: Carried = Carried(), account: Option[String] = None): ActorId =
    val p = place(data, carried, w.muster.bannerOf(data.name))(Person(_, data.name, data.job, data.sex, data.hair, _, data.dir, w.now, account))
    p.guild = w.hall.badge(p.charName)
    w.trials.arrive(p)
    p.id

  /**
   * 把一个角色放上本图：真人上线换图（join），或攻沙巴克里从别的图冲过来的人机（Bots.admit，#1441）。
   * make 用编号和落脚格建出真人或人机；banner 是攻沙巴克里站哪边（宝宝跟主人）。
   */
  private[world] def place[P <: Player](data: CharacterData, carried: Carried, banner: Option[Banner])(make: (ActorId, Cell) => P): P =
    val cell = w.freeCellNear(data.place.cell).getOrElse(data.place.cell)
    val p    = make(w.newActorId(), cell)
    def valid(it: ItemInstance): Option[ItemInstance] = w.catalog.item(it.name).map(_ => it)
    p.level = data.level
    p.exp = data.exp
    p.gold = data.gold
    data.bag.take(Capacity.bag).zipWithIndex.foreach((it, i) => p.bag(i) = it.flatMap(valid))
    data.belt.take(Capacity.belt).zipWithIndex.foreach((it, i) => p.belt(i) = it.flatMap(valid))
    data.worn.foreach((s, it) => valid(it).foreach(p.worn(s) = _))
    p.storage ++= data.storage.flatMap(valid)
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
    // 不许喝的药（试炼房只许蓝药，#1515、#1562）：没回完的也不接着回
    val drugs = mir.rules.Drugs.at(w.mapDef)
    p.potions = carried.potions.filter(c => drugs.permits(c.hpPerTick, c.mpPerTick))
    p.trial = carried.trial.orElse(data.trial) // 换图带着走的、掉线时留在存档里的（#1516）
    carried.pkDecayAt.foreach(p.pkDecayAt = _)
    p.petMode = carried.petMode
    p.brawlAt = carried.brawlAt
    p.banner = banner
    w.vitals.restore(p, data.hp, data.mp)
    w.enter(p)
    w.out.tell(p, ServerMsg.EnterMap(p.id, w.mapId, p.cell, p.dir, w.now))
    w.out.sound(p.cell, Sounds.spaceIn)
    val (kept, dropped) = PetData.capTamed(data.pets ++ carried.pets)
    if dropped > 0 then
      w.out.notice(p, s"诱惑来的宝宝最多 ${mir.rules.SpellRules.TamedMax} 只，多出的 $dropped 只已经散去", Tone.System)
    // 攻沙巴克的参战者（#1441，用户 11-29 17:34）、试炼房里（#1515，用户 12-01 定）：诱惑宝宝寄存在身上，
    // 出局或打完放回（World.refreshBanners）；出试炼房时寄存的随存档带到下一张图放回
    val (pets, parked) =
      if barsTamed(p) then kept.partition(pd => mir.rules.SpellRules.isSummoned(pd.kind)) else (kept, Nil)
    p.parkedPets = parked
    if parked.nonEmpty then parkedNote(p, parked.size)
    pets.foreach(bring(p, _))
    w.vitals.refreshPets(p) // 下线、换图期间道术变了、换了表的按现在算（#1406、#1588）
    p

  /**
   * 召出一只召唤宝宝 md（召唤技能 lv 级、按主人现在的道术上限加成）放在 at 附近：召唤法术和人机道士开局带满宝宝（#1562）共用。
   * 不查名额、不扣符扣蓝（调用方管）。放不下为 None。
   */
  private[world] def conjure(p: Player, md: MonsterDef, lv: Int, at: Cell): Option[Monster] =
    w.spawner.spawnMonster(md, None, at, 1).map { m =>
      m.adopt(p)
      m.petLevel = lv
      MonsterAi.petPace(m)
      val how = mir.rules.Summoning(lv, p.stats.sc.hi)
      m.summoning = Some(how)
      w.vitals.shape(m, how.body(md))
      p.pets += m.id
      m
    }

  /** 把一只宝宝（存档里的样子）放到主人身边 */
  private def bring(p: Player, pd: PetData): Unit =
    w.catalog.monster(pd.kind).map(petBeside(p, _)).foreach { m =>
      m.adopt(p)
      m.petLevel = pd.level
      MonsterAi.petPace(m)
      m.summoning = pd.summoning
      w.vitals.shape(m, pd.body, Some(pd.hp))
      m.cover = Cover.Open
      m.banner = p.banner
      p.pets += m.id
    }

  /** 诱惑来的宝宝不让带的地方：攻沙巴克的战场（参战时）、试炼房（召唤的骷髅神兽照带；许不许在表里，SpellRules.tamedBan） */
  private def tamedBan(p: Player): Option[mir.rules.TamedBan] = mir.rules.SpellRules.tamedBan(p.banner.isDefined, w.mapDef)
  private def barsTamed(p: Player): Boolean = tamedBan(p).isDefined

  private def parkedNote(p: Player, n: Int): Unit =
    tamedBan(p).foreach(b => w.out.notice(p, b.parkedNote(n), Tone.System))

  /** 刚参战（#1441）：诱惑来的宝宝从图上收起来，连血量身板寄存在身上（随存档带着） */
  private[world] def parkTamed(p: Player): Unit =
    val tamed = if !barsTamed(p) then Nil else p.pets.flatMap(w.actor).collect { case m: Monster if !m.dead && !mir.rules.SpellRules.isSummoned(m.defn.name) => m }.toList
    if tamed.nonEmpty then
      p.parkedPets = p.parkedPets ++ tamed.map(m => PetData(m.defn.name, m.hp, m.body, m.petLevel, m.summoning))
      tamed.foreach { m =>
        w.remove(m)
        p.pets -= m.id
      }
      parkedNote(p, tamed.size)

  /** 出局、打完：寄存的宝宝放回身边 */
  private[world] def releaseParked(p: Player): Unit =
    val back = p.parkedPets
    p.parkedPets = Nil
    back.foreach(bring(p, _))
    if back.nonEmpty then w.out.notice(p, s"寄存的 ${back.size} 只诱惑宝宝回到了你身边", Tone.System)

  /**
   * 刷回一只宝宝（上线、换图）：先放主人身边，再往外最多 PetSearchRadius 格找空格；还找不到（窄通道里人怪站满）
   * 就叠在主人脚下（同玩家穿怪，一格可以叠着几个，宝宝走开就分开），并记一行日志。宝宝一定带得回来（#1402：
   * 原先只找 3 格，十几只宝宝在窄处放不下的直接丢了、也没提示）。
   */
  private def petBeside(p: Player, d: MonsterDef): Monster =
    w.spawner.spawnMonster(d, None, p.cell, 1)
      .orElse(w.freeCellNear(p.cell, Roster.PetSearchRadius).map(w.spawner.place(d, None, _)))
      .getOrElse {
        w.out.chronicle(Chronicle.PetStacked(p.charName, d.name, p.cell))
        w.spawner.place(d, None, p.cell)
      }

  /** 玩家下线：取出存档（带着活着的宝宝，#1383），人和宝宝从图上消失。 */
  def leave(id: ActorId): Option[CharacterData] = w.player(id).map { p =>
    w.trials.left(p, TrialExit.Dropped)
    val data = snapshot(p)
    w.remove(p)
    p.pets.flatMap(w.actor).foreach(w.remove)
    data
  }

  /** 在线玩家的存档（定时保存用）。 */
  def snapshot(id: ActorId): Option[CharacterData] = w.player(id).map(snapshot)

  private[world] def snapshot(p: Player): CharacterData =
    CharacterData(
      name = p.charName, job = p.job, sex = p.sex, hair = p.hair, level = p.level, exp = p.exp, gold = p.gold,
      hp = Hp(p.hp), mp = Mp(p.mp), place = Place(w.mapId, p.cell), dir = p.dir,
      bag = p.bag.toVector, belt = p.belt.toVector, worn = p.worn.toMap, storage = p.storage.toList,
      skills = p.skills.toList, settings = p.settings, longHitOn = p.longHitOn, wideHitOn = p.wideHitOn,
      social = p.social, pkPoints = p.pkPoints, attackMode = p.attackMode, pets = petsOf(p), trial = p.trial
    )

  /**
   * 活着的召唤宝宝各占哪个召唤名额（SpellRules.summonedAs：白虎算骷髅、大神兽算神兽），一只一项。
   * 召唤时查名额、人机补召、发给本人（SelfStatus.summoned，挂机自动召唤照它数，#1511）都用它。
   */
  private[world] def summoned(p: Player): List[MonsterName] =
    p.pets.flatMap(w.actor).toList.collect { case m: Monster if !m.dead => mir.rules.SpellRules.summonedAs(m.defn.name) }.flatten

  /** 活着的宝宝：此刻的形态、血、身板、等级；加上寄存着的诱惑宝宝（#1440）。 */
  private def petsOf(p: Player): List[PetData] =
    p.pets.flatMap(w.actor).collect {
      case m: Monster if !m.dead => PetData(m.defn.name, m.hp, m.body, m.petLevel, m.summoning)
    }.toList ++ p.parkedPets

  /**
   * 把玩家送到某处：同图直接挪过去（像重新进图），别的图交给服务端。
   * 宝宝：同图传送时进攻模式跟过去、休息模式留在原地（#1386，原版宝宝只在 MonsterObject.Run 里离主人太远时瞬移回去，
   * 休息时跳过）。换图一律跟着走：原版休息的宝宝留在旧图、切回进攻才飞过来，本服每张图是单独的世界，宝宝离开主人的图
   * 要改存档和跨图通信，没做。
   */
  private[world] def transfer(p: Player, to: Place): Unit =
    p.engaged = None
    if to.map == w.mapId then
      val c = w.freeCellNear(to.cell).getOrElse(p.cell)
      w.grid.teleportActor(p, c)
      p.arrivedAt = w.now
      if p.petMode == PetMode.Attack then
        p.pets.flatMap(w.actor).foreach(pet => w.freeCellNear(c).foreach(w.grid.teleportActor(pet, _)))
      w.resetView(p)
      w.out.tell(p, ServerMsg.EnterMap(p.id, w.mapId, p.cell, p.dir, w.now))
      w.out.sound(p.cell, Sounds.spaceIn)
    else
      w.trials.left(p, TrialExit.Moved)
      w.out.sound(p.cell, Sounds.spaceOut)
      w.out.depart(Departure(p.id, snapshot(p).copy(place = to), carried(p)))
      w.remove(p)
      p.pets.flatMap(w.actor).foreach(w.remove)

  /** 在线玩家不进存档、要跟着人走的东西（停服快照用，#1279）。 */
  def carriedOf(id: ActorId): Option[Carried] = w.player(id).map(carried)

  /** 换图、停服时带走的：身上的限时状态、没回完的药、下次降 PK 值的时刻、宝宝模式、上次打架的时刻（宝宝在存档里，#1383）。 */
  private def carried(p: Player): Carried =
    // 下毒的人留在这张图：编号到了别的图（或重启后）不算数
    val statuses = p.statuses.all.map {
      case Timed(q: Status.Poisoned, until) => Timed(q.copy(by = None), until)
      case t                                 => t
    }
    Carried(Nil, statuses, p.potions, Some(p.pkDecayAt), p.petMode, p.brawlAt, p.trial)

object Roster:
  /** 刷回宝宝时离主人最远找多少格的空格（25×25 格）；再找不到就叠在主人脚下（#1402）。 */
  def PetSearchRadius: Int = mir.tuning.Tuning.current.world(mir.tuning.WorldParams.petPlaceRadius)
