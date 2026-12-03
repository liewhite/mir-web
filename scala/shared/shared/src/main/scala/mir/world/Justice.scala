package mir.world

import mir.core.*
import mir.data.MapFlag
import mir.protocol.{Look, Tone}
import mir.model.{GuildTie, KillerKind}
import mir.rules.{DeathDrops, Pk, SafeZone}

/**
 * PK（#1225，规则在 mir.rules.Pk / SafeZone，照原版 M2Server）：谁能打谁（玩家之间、玩家和别人的宝宝）、
 * 打清白的人变灰名、杀人涨 PK 值、PK 值在线慢慢降、死了掉东西（#1474；#1573 起按凶手类别查死亡掉落表）。
 * PK 值和灰名只由这里改；名字颜色从它们现算（Player.look），变了由视野自动发出去。
 */
final class Justice(w: World):
  /** 竞技地图（MapFlag.Fight）：打人杀人都不算（原版 boFightZone）；死了不掉东西写在死亡掉落表（#1578） */
  private def arena: Boolean = w.mapDef.has(MapFlag.Fight)

  def inSafeZone(a: Actor): Boolean = SafeZone.covers(w.mapId, a.cell)

  /** 对象背后的玩家：玩家自己，或宝宝的主人（主人要在本图上）。 */
  private[world] def ownerOf(a: Actor): Option[Player] = a match
    case p: Player  => Some(p)
    case m: Monster => m.master.flatMap(w.player)
    case _: Npc     => None

  /** 对象背后的真人（ownerOf 里不是人机的）：PK 只在真人之间算，打人机和它的宝宝、被它们打都是打怪（#1440）。 */
  private[world] def personOf(a: Actor): Option[Person] = ownerOf(a).collect { case p: Person => p }

  /**
   * 玩家 a 能不能打 b（玩家之间、玩家打宝宝，双方都在安全区外）：地形上的规则在 Look.duel、攻击模式在 Pk.allows，客户端同两条；
   * 服务端另加一条：双方任一方刚进图、传送 Pk.ArrivalGraceMs 内不算（原版 IsProtectTarget，免得在传送点堵人；客户端不知道别人几时到的，打了也白打）。
   */
  private[world] def duel(a: Actor, b: Actor): Boolean =
    Look.duel(w.mapId, a.look, a.cell, b.look, b.cell) && !justArrived(a) && !justArrived(b) &&
      (a match
        case p: Player => permits(p, b)
        case _         => false)

  /**
   * 玩家 p 的攻击模式让不让打 b 那一方（玩家或宝宝，#1438）：和客户端共用 Look.modeAllows，这里只给队友名单和本图上的玩家。
   * 主人不在本图的宝宝按外观上的主人名认队友，红名认不出算不是。
   */
  private[world] def permits(p: Player, b: Actor): Boolean =
    val mates = w.company.mates(p.charName)
    Look.modeAllows(p.attackMode, p.id, p.look, b.id, b.look, mates.contains, kinOf(p), w.player(_).map(_.look))

  /** 和 p 同会或联盟的人（#1603，行会攻击模式不打他们） */
  private def kinOf(p: Player)(name: String): Boolean =
    w.hall.tie(p.charName, name).exists(t => t == GuildTie.Same || t == GuildTie.Ally)

  /**
   * a、b 两个人在打行会战（#1603，原版 GetGuildRelation = 2：两会互相宣战、双方都在安全区外）：
   * 这时互杀不加 PK 值（原版 guildwarkill）。
   */
  private def atWar(a: Player, b: Player): Boolean =
    !inSafeZone(a) && !inSafeZone(b) && w.hall.tie(a.charName, b.charName).contains(GuildTie.War)

  private def justArrived(a: Actor): Boolean = a match
    case p: Player => w.now - p.arrivedAt < Pk.ArrivalGraceMs
    case _         => false

  /**
   * 宝宝 pet 会不会去打 b（b 是别的玩家或别人的宝宝；原版 IsAttackTarget 有主人那一段）：两条任一条（#1542 用户 12-01 同意由四条减成两条）——
   *  - 主人或同主人的宝宝（含它自己）Grudge.Ms 内挨过 b 那边（b 的主人或他的宝宝）的打（Actor.hitBy）；
   *  - 主人正打着 b 或 b 的主人。
   * 去掉的是「b 只把主人、宝宝选成目标还没打中就先动手」。
   * b 在安全区里不打；主人的攻击模式不让打的也不打（#1438，如主人和平模式时宝宝不碍人、编组模式不碍队友）。
   * b 是野怪、守卫的另归 Look.hostile / Hostility.guardVsPet 管。
   */
  private[world] def petDefends(pet: Monster, b: Actor): Boolean =
    (for
      master <- pet.master.flatMap(w.player)
      rival  <- ownerOf(b) if rival.id != master.id
    yield
      val ours    = master +: master.pets.toVector.flatMap(w.actor)
      val wounded = ours.exists(_.recentHitter(w.now).flatMap(w.actor).flatMap(ownerOf).exists(_.id == rival.id))
      val hunted  = master.foe(w.now).exists(t => t == b.id || t == rival.id)
      !inSafeZone(b) && permits(master, b) && (wounded || hunted)
    ).getOrElse(false)

  /**
   * victim 挨了 by 一下（打中、下毒；Vitals.noteAssault 调）。只算真人亲手打真人或他的宝宝（原版宝宝打人不让主人变灰；
   * 打人机和它的宝宝是打怪，#1440）：按 Pk.brands 让打人的变灰 Pk.FlagMs（原版 SetPKFlag，已灰的重新计时）。
   */
  private[world] def assaulted(victim: Actor, by: Actor): Unit = by match
    case a: Person if !arena =>
      personOf(victim).filter(_.id != a.id).foreach { v =>
        if Pk.brands(v.pkPoints, v.brawler, a.pkPoints) then
          val was = a.brawler
          a.statuses.put(Status.Brawler, w.now + Pk.FlagMs)
          if !was then w.out.notice(a, s"你先动手打了 ${v.charName}，名字变灰 ${Pk.FlagMs / 1000} 秒：这期间别人还手、杀你都不算犯罪", Tone.Bad)
      }
    case _ => ()

  /**
   * 玩家 v 死了（Vitals.kill 调，killer 是最后一下的来源）：
   *  - 两人的行会在打行会战、都在安全区外（#1603）：不算 PK；
   *  - 否则凶手（玩家，或宝宝的主人）杀的不是红名：v 不是灰名就算谋杀，PK 值 +Pk.KillPoints；v 是灰名就是正当防卫，不加；
   *  - 不管谁杀的、红不红名：按地图 × 凶手类别（killerKind）查死亡掉落表掉东西（DeathDrops.slainBy，#1573、#1578；试炼房、带 FIGHT 的图（竞技场、城里店铺等室内图，#1587）表里写的不掉）。
   * 竞技地图里不算 PK（掉不掉照表）；攻沙巴克参战时（#1441）不算 PK、不掉东西。最后报一条 Chronicle.PlayerSlain 给服务端记日志（#1338）。
   */
  private[world] def died(v: Player, killer: Option[ActorId]): Unit =
    val by = killer.flatMap(w.actor)
    val (verdict, lost) =
      if arena then (DeathVerdict.Arena, scatter(v, by))
      else if v.banner.isDefined then (DeathVerdict.Siege, Vector.empty) // 攻沙巴克战死（#1441）：出局，不算 PK、不掉东西
      else
        // 被人机或它的宝宝杀是普通死亡（#1440）
        val person   = by.flatMap(personOf).filter(_.id != v.id)
        val murderer = person.filter(_ => !Pk.isRed(v.pkPoints))
        val verdict  = murderer.fold(DeathVerdict.Ordinary) { k =>
          if atWar(v, k) then
            w.out.notice(k, s"[行会战] 你杀了 ${v.charName}，不算 PK", Tone.Good)
            w.out.notice(v, s"[行会战] 你被 ${k.charName} 杀了", Tone.Bad)
            DeathVerdict.GuildWar
          else if Pk.isMurder(v.pkPoints, v.brawler) then
            setPoints(k, k.pkPoints + Pk.KillPoints)
            w.out.notice(k, s"你犯了谋杀罪！！！PK 值 ${k.pkPoints}${standingNote(k.pkPoints)}", Tone.Bad)
            w.out.notice(v, s"你被 ${k.charName} 杀害了！！！", Tone.Bad)
            DeathVerdict.Murder
          else
            w.out.notice(k, "[你受到正当规则保护。]", Tone.Good)
            DeathVerdict.SelfDefense
        }
        (verdict, scatter(v, by))
    w.out.chronicle(Chronicle.PlayerSlain(v.charName, v.level, v.cell, slayer(by), verdict, v.pkPoints, lost))

  /** 宝宝死了（Vitals.kill 调）：告诉主人是被谁打死的，并报一条 Chronicle.PetSlain 给服务端记日志（#1400）。 */
  private[world] def petDied(pet: Monster, master: Person, killer: Option[ActorId]): Unit =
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
    case Some(p: Person)  => Slayer.Human(p.charName)
    case Some(b: Bot)     => Slayer.Bot(b.charName)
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
        if wasRed && !Pk.isRed(p.pkPoints) then w.out.notice(p, s"PK 值降到 ${Pk.pointsFor(Pk.RedLevel)} 以下，名字不再是红色", Tone.Good)
        else if p.pkPoints == 0 then w.out.notice(p, "PK 值降到 0，名字恢复白色", Tone.Good)

  private def setPoints(p: Player, n: Int): Unit = p.pkPoints = math.max(0, n)

  /**
   * 凶手是哪一类（死亡掉落表的一行）：打死 v 的最后一下的来源。宝宝按主人算（主人不在本图的宝宝算玩家的），
   * 是 v 自己或自己的宝宝、来源已不在图上、没有来源都算「自己」。
   */
  private def killerKind(v: Player, by: Option[Actor]): KillerKind = by match
    case Some(m: Monster) if m.master.isEmpty => if m.isGuard then KillerKind.Guard else KillerKind.Monster
    case Some(a) =>
      ownerOf(a) match
        case Some(o) if o.id == v.id => KillerKind.Oneself
        case Some(_: Bot)            => KillerKind.Bot
        case Some(_: Person)         => KillerKind.Person
        case None                    => a match
            case _: Monster => KillerKind.Person // 主人不在本图的宝宝
            case _          => KillerKind.Oneself
    case None => KillerKind.Oneself

  /** 照死亡掉落表把东西撒在 v 脚边（Vitals.shed，没有掉落保护），告诉死者掉了什么。返回掉了的东西。 */
  private def scatter(v: Player, by: Option[Actor]): Vector[ItemName] =
    val lost = w.vitals.shed(v, DeathDrops.slainBy(w.mapId, killerKind(v, by)), warden = None)
    if lost.nonEmpty then
      val names = lost.map(_.name.value).mkString("、")
      val cause = slayer(by) match
        case Slayer.Pet(m, Some(h)) if h == v.charName => s"被你的宝宝 ${m.value} 杀死"
        case s                                         => killerText(s, v).fold("你死了")(k => s"被 $k 杀死")
      w.out.notice(v, s"$cause，掉了：$names", Tone.Bad)
    lost.map(_.name)
