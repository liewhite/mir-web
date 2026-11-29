package mir.world

import mir.core.*
import mir.model.*
import mir.protocol.*
import mir.data.MonsterDef

/** 玩家进出本图：上线进图（从存档建人、带上宝宝和状态）、下线、存档快照、传送和换图。 */
final class Roster(w: World):

  /**
   * 玩家进图：位置用存档里的格子（被占就找附近空格）。返回他在本图的对象编号。
   * 数据表里已不存在的物品、技能丢掉（旧存档不会把游戏弄坏）。
   */
  def join(data: CharacterData, carried: Carried = Carried()): ActorId =
    val cell = w.freeCellNear(data.place.cell).getOrElse(data.place.cell)
    val p    = Player(w.newActorId(), data.name, data.job, data.sex, data.hair, cell, data.dir, w.now)
    def valid(it: ItemInstance): Option[ItemInstance] = w.catalog.item(it.name).map(_ => it)
    p.level = data.level
    p.exp = data.exp
    p.gold = data.gold
    p.home = data.home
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
    p.potions = carried.potions
    carried.pkDecayAt.foreach(p.pkDecayAt = _)
    p.petMode = carried.petMode
    w.vitals.restore(p, data.hp, data.mp)
    w.enter(p)
    w.out.tell(p, ServerMsg.EnterMap(p.id, w.mapId, p.cell, p.dir, w.now))
    w.out.sound(p.cell, Sounds.spaceIn)
    val (kept, dropped) = PetData.capTamed(data.pets ++ carried.pets)
    if dropped > 0 then
      w.out.notice(p, s"诱惑来的宝宝最多 ${mir.rules.SpellRules.TamedMax} 只，多出的 $dropped 只已经散去", Tone.System)
    // 诱惑宝宝进不去的图（#1440）：寄存在身上，离开这张图时随存档带走
    val (pets, parked) =
      if mir.rules.SpellRules.tamedBanned(w.mapId) then kept.partition(pd => mir.rules.SpellRules.isSummoned(pd.kind))
      else (kept, Nil)
    p.parkedPets = parked
    if parked.nonEmpty then
      w.out.notice(p, s"诱惑来的宝宝进不了这张地图，${parked.size} 只先寄存着，离开这里就回到你身边", Tone.System)
    pets.foreach { pd =>
      w.catalog.monster(pd.kind).map(petBeside(p, _)).foreach { m =>
        m.adopt(p)
        m.petLevel = pd.level
        MonsterAi.petPace(m)
        m.summoning = pd.summoning
        w.vitals.shape(m, pd.body, Some(pd.hp))
        m.cover = Cover.Open
        p.pets += m.id
      }
    }
    w.vitals.refreshSummons(p) // 下线、换图期间道术变了的按现在算（#1406）
    p.id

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
      hp = Hp(p.hp), mp = Mp(p.mp), place = Place(w.mapId, p.cell), dir = p.dir, home = p.home,
      bag = p.bag.toVector, belt = p.belt.toVector, worn = p.worn.toMap, storage = p.storage.toList,
      skills = p.skills.toList, settings = p.settings, longHitOn = p.longHitOn, wideHitOn = p.wideHitOn,
      social = p.social, pkPoints = p.pkPoints, attackMode = p.attackMode, pets = petsOf(p)
    )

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
    p.intent = Intent.Idle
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
      w.out.sound(p.cell, Sounds.spaceOut)
      w.out.depart(Departure(p.id, snapshot(p).copy(place = to), carried(p)))
      w.remove(p)
      p.pets.flatMap(w.actor).foreach(w.remove)

  /** 在线玩家不进存档、要跟着人走的东西（停服快照用，#1279）。 */
  def carriedOf(id: ActorId): Option[Carried] = w.player(id).map(carried)

  /** 换图、停服时带走的：身上的限时状态、没回完的药、下次降 PK 值的时刻、宝宝模式（宝宝在存档里，#1383）。 */
  private def carried(p: Player): Carried =
    // 下毒的人留在这张图：编号到了别的图（或重启后）不算数
    val statuses = p.statuses.all.map {
      case Timed(q: Status.Poisoned, until) => Timed(q.copy(by = None), until)
      case t                                 => t
    }
    Carried(Nil, statuses, p.potions, Some(p.pkDecayAt), p.petMode)

object Roster:
  /** 刷回宝宝时离主人最远找多少格的空格（25×25 格）；再找不到就叠在主人脚下（#1402）。 */
  val PetSearchRadius = 12
