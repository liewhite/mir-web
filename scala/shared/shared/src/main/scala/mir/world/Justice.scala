package mir.world

import mir.core.*
import mir.data.MapFlag
import mir.model.*
import mir.protocol.{Look, Tone}
import mir.rules.{Pk, Rival, Rng, SafeZone}

/**
 * PK（#1225，规则在 mir.rules.Pk / SafeZone，照原版 M2Server）：谁能打谁（玩家之间、玩家和别人的宝宝）、
 * 打清白的人变灰名、杀人涨 PK 值、PK 值在线慢慢降、被玩家杀死掉东西（#1474）。
 * PK 值和灰名只由这里改；名字颜色从它们现算（Player.look），变了由视野自动发出去。
 */
final class Justice(w: World):
  /** 竞技地图（MapFlag.Fight）：打人杀人都不算，死了也不掉东西（原版 boFightZone） */
  private def arena: Boolean = w.mapDef.has(MapFlag.Fight)

  def inSafeZone(a: Actor): Boolean = SafeZone.covers(w.mapDef, a.cell)

  /** 对象背后的玩家：玩家自己，或宝宝的主人（主人要在本图上）。 */
  private[world] def ownerOf(a: Actor): Option[Player] = a match
    case p: Player  => Some(p)
    case m: Monster => m.master.flatMap(w.player)
    case _: Npc     => None

  /**
   * 玩家 a 能不能打 b（玩家之间、玩家打宝宝，双方都在安全区外）：地形上的规则在 Look.duel、攻击模式在 Pk.allows，客户端同两条；
   * 服务端另加一条：双方任一方刚进图、传送 Pk.ArrivalGraceMs 内不算（原版 IsProtectTarget，免得在传送点堵人；客户端不知道别人几时到的，打了也白打）。
   */
  private[world] def duel(a: Actor, b: Actor): Boolean =
    Look.duel(w.mapDef, a.look, a.cell, b.look, b.cell) && !justArrived(a) && !justArrived(b) &&
      (a match
        case p: Player => permits(p, b)
        case _         => false)

  /** 玩家 p 的攻击模式让不让打 b 那一方（玩家或宝宝，#1438）。 */
  private[world] def permits(p: Player, b: Actor): Boolean =
    Pk.allows(p.attackMode, Pk.isRed(p.pkPoints), rivalOf(p, b))

  /**
   * b 背后的人和 p 的关系：自己（自己的宝宝），或别人（同不同队、红不红名）。
   * 主人不在本图的宝宝按外观上的主人名认队友，红名认不出算不是。
   */
  private def rivalOf(p: Player, b: Actor): Rival =
    def mate(name: String) = w.company.mates(p.charName).contains(name)
    ownerOf(b) match
      case Some(o) if o.id == p.id => Rival.Myself
      case Some(o)                 => Rival.Other(mate(o.charName), Pk.isRed(o.pkPoints))
      case None =>
        val host = b.look match
          case m: Look.Monster => m.pet.map(_.masterName)
          case _               => None
        Rival.Other(host.exists(mate), red = false)

  private def justArrived(a: Actor): Boolean = a match
    case p: Player => w.now - p.arrivedAt < Pk.ArrivalGraceMs
    case _         => false

  /**
   * 宝宝 pet 会不会去打 b（b 是别的玩家或别人的宝宝；原版 IsAttackTarget 有主人那一段）：
   * 主人最近 Grudge.Ms 内挨过 b 那边的人打、主人正打着 b 或 b 的主人、b 正打着主人或主人的宝宝、b 正打着这只宝宝；
   * b 在安全区里不打；主人的攻击模式不让打的也不打（#1438，如主人和平模式时宝宝不碍人、编组模式不碍队友）。
   * b 是野怪、守卫的另归 Look.hostile / Hostility.guardVsPet 管。
   */
  private[world] def petDefends(pet: Monster, b: Actor): Boolean =
    (for
      master <- pet.master.flatMap(w.player)
      rival  <- ownerOf(b) if rival.id != master.id
    yield
      val hitMaster = master.assailant.exists(g => g.by == rival.id && w.now - g.at <= Grudge.Ms)
      val hunted    = huntOf(master).exists(t => t == b.id || t == rival.id)
      val mine      = (id: ActorId) => id == master.id || id == pet.id || master.pets.contains(id)
      val threat    = targetOf(b).exists(mine)
      !inSafeZone(b) && permits(master, b) && (hitMaster || hunted || threat)
    ).getOrElse(false)

  /** 玩家正打着谁（最近出手的目标，Player.engaged） */
  private def huntOf(p: Player): Option[ActorId] = p.foe(w.now)

  /** 这个对象正打着谁：玩家看按住攻击的目标，怪看它的目标 */
  private def targetOf(a: Actor): Option[ActorId] = a match
    case p: Player  => huntOf(p)
    case m: Monster => m.target
    case _: Npc     => None

  /**
   * victim 挨了 by 一下（打中、下毒；Vitals.damage 和下毒时调）。只算玩家亲手打的（原版宝宝打人不让主人变灰）：
   *  - 挨打的是玩家：记下是谁打的（宝宝护主用）；
   *  - 挨打的是玩家或他的宝宝：按 Pk.brands 让打人的变灰 Pk.FlagMs（原版 SetPKFlag，已灰的重新计时）。
   */
  private[world] def assaulted(victim: Actor, by: Actor): Unit = by match
    case a: Player if !arena && !a.isBot =>
      victim match
        case v: Player if v.id != a.id => v.assailant = Some(Grudge(a.id, w.now))
        case _                         => ()
      // 打人机和它的宝宝是打怪（#1440），不变灰
      ownerOf(victim).filter(v => v.id != a.id && !v.isBot).foreach { v =>
        if Pk.brands(v.pkPoints, v.brawler, a.pkPoints) then
          val was = a.brawler
          a.statuses.put(Status.Brawler, w.now + Pk.FlagMs)
          if !was then w.out.notice(a, s"你先动手打了 ${v.charName}，名字变灰 ${Pk.FlagMs / 1000} 秒：这期间别人还手、杀你都不算犯罪", Tone.Bad)
      }
    case _ => ()

  /**
   * 玩家 v 死了（Vitals.kill 调，killer 是最后一下的来源）：
   *  - 凶手（玩家，或宝宝的主人）杀的不是红名：v 不是灰名就算谋杀，PK 值 +Pk.KillPoints；v 是灰名就是正当防卫，不加；
   *  - 凶手是别的玩家（或他的宝宝），不管 v 红不红名：照 Pk.SlainByPlayer 掉东西（#1474）；被怪、守卫、人机杀死不掉。
   * 竞技地图里、攻沙巴克参战时（#1441）都不算。最后报一条 Chronicle.PlayerSlain 给服务端记日志（#1338）。
   */
  private[world] def died(v: Player, killer: Option[ActorId]): Unit =
    val by = killer.flatMap(w.actor)
    val (verdict, lost) =
      if arena then (DeathVerdict.Arena, Vector.empty)
      else if v.banner.isDefined then (DeathVerdict.Siege, Vector.empty) // 攻沙巴克战死（#1441）：出局，不算 PK、不掉东西
      else
        // 被人机或它的宝宝杀是普通死亡（#1440）
        val person   = by.flatMap(ownerOf).filter(k => k.id != v.id && !k.isBot)
        val murderer = person.filter(_ => !Pk.isRed(v.pkPoints))
        val verdict  = murderer.fold(DeathVerdict.Ordinary) { k =>
          if Pk.isMurder(v.pkPoints, v.brawler) then
            setPoints(k, k.pkPoints + Pk.KillPoints)
            w.out.notice(k, s"你犯了谋杀罪！！！PK 值 ${k.pkPoints}${standingNote(k.pkPoints)}", Tone.Bad)
            w.out.notice(v, s"你被 ${k.charName} 杀害了！！！", Tone.Bad)
            DeathVerdict.Murder
          else
            w.out.notice(k, "[你受到正当规则保护。]", Tone.Good)
            DeathVerdict.SelfDefense
        }
        (verdict, person.fold(Vector.empty[ItemName])(k => scatter(v, k, Pk.SlainByPlayer)))
    w.out.chronicle(Chronicle.PlayerSlain(v.charName, v.level, v.cell, slayer(by), verdict, v.pkPoints, lost))

  /** 宝宝死了（Vitals.kill 调）：告诉主人是被谁打死的，并报一条 Chronicle.PetSlain 给服务端记日志（#1400）。 */
  private[world] def petDied(pet: Monster, master: Player, killer: Option[ActorId]): Unit =
    if !master.isBot then petDiedOfPerson(pet, master, killer)

  private def petDiedOfPerson(pet: Monster, master: Player, killer: Option[ActorId]): Unit =
    val by   = slayer(killer.flatMap(w.actor))
    val name = pet.defn.name.value
    val text = killerText(by, master).fold(s"你的宝宝 $name 死了")(k => s"你的宝宝 $name 被 $k 打死了")
    w.out.notice(master, text, Tone.Bad)
    w.out.chronicle(Chronicle.PetSlain(master.charName, pet.defn.name, pet.petLevel, pet.cell, by))

  /** 给主人看的凶手说法；没有来源（自爆、下毒的人已离开）为空。 */
  private def killerText(by: Slayer, master: Player): Option[String] = by match
    case Slayer.Mob(m)                                    => Some(m.value)
    case Slayer.Human(n) if n == master.charName          => Some("你自己")
    case Slayer.Human(n)                                  => Some(s"玩家 $n")
    case Slayer.Bot(n)                                    => Some(s"人机 $n")
    case Slayer.Pet(m, Some(h)) if h == master.charName   => Some(s"你的另一只宝宝 ${m.value}")
    case Slayer.Pet(m, host)                              => Some(s"${host.getOrElse("别人")} 的宝宝 ${m.value}")
    case Slayer.Unknown                                   => None

  /** 打死玩家或宝宝的那一下是谁（日志用） */
  private def slayer(by: Option[Actor]): Slayer = by match
    case Some(p: Player)  => if p.isBot then Slayer.Bot(p.charName) else Slayer.Human(p.charName)
    case Some(m: Monster) => m.master.fold(Slayer.Mob(m.defn.name))(id => Slayer.Pet(m.defn.name, w.player(id).map(_.charName)))
    case Some(_: Npc) | None => Slayer.Unknown

  private def standingNote(points: Int): String =
    if Pk.isRed(points) then "，名字变红：守卫见了就砍"
    else if Pk.level(points) == 1 then "，名字变黄"
    else ""

  /** PK 值在线每 Pk.DecayMs 降 1（原版 DecPKPoint）；每次 tick 对每个玩家调。 */
  private[world] def decay(p: Player): Unit =
    if w.now >= p.pkDecayAt then
      p.pkDecayAt = w.now + Pk.DecayMs
      if p.pkPoints > 0 then
        val wasRed = Pk.isRed(p.pkPoints)
        setPoints(p, p.pkPoints - 1)
        if wasRed && !Pk.isRed(p.pkPoints) then w.out.notice(p, "PK 值降到 200 以下，名字不再是红色", Tone.Good)
        else if p.pkPoints == 0 then w.out.notice(p, "PK 值降到 0，名字恢复白色", Tone.Good)

  private def setPoints(p: Player, n: Int): Unit = p.pkPoints = math.max(0, n)

  /** 被 killer 杀死：身上、包裹（含快捷栏）每件按 d 的几率掉在身边；身上掉了东西要重算属性。返回掉了的东西。 */
  private def scatter(v: Player, killer: Player, d: Pk.DeathDrop): Vector[ItemName] =
    val rng: Rng = w.rngOf
    def held(places: Seq[ItemPlace], percent: Int) =
      places.flatMap(place => Inventory.at(v, place).map(place -> _)).filter(_ => rng.random(100) < percent)
    val worn = held(v.worn.keys.toList.sortBy(_.ordinal).map(ItemPlace.Worn(_)), d.wornPercent)
    val bag  = held(v.bag.indices.map(ItemPlace.Bag(_)) ++ v.belt.indices.map(ItemPlace.Belt(_)), d.bagPercent)
    val lost = worn ++ bag
    lost.foreach { (place, it) =>
      Inventory.put(v, place, None)
      w.dropAt(v.cell, Loot.Item(it))
    }
    if worn.nonEmpty then w.vitals.recalc(v)
    if lost.nonEmpty then
      val names = lost.map(_._2.name.value).mkString("、")
      w.out.notice(v, s"被 ${killer.charName} 杀死，掉了：$names", Tone.Bad)
    lost.map(_._2.name).toVector
