package mir.world

import mir.core.*
import mir.model.Job
import mir.rules.{Drugs, BotSquads, BotTactics, Rng, SafeZone, SpellRules}
import mir.model.Skill
import mir.terrain.{MeleeReach, Path, Reach}
import mir.tuning.Percent
import mir.world.skills.Amulets
import mir.data.ItemKind
import mir.rules.SkillCost

/**
 * 中心思想（用户 12-01 16:42 #1519）：打伤害，不因为自己的血量改变打法（残血不逃、不缩）。自己的血只用来决定喝不喝药。
 *
 * 人机怎么打（#1440）：每个人机隔 BotTactics.ThinkMs 想一次，用和真人一样的规则出手（Combat.attack / Combat.cast、PlayerOps.useItem、
 * Placement.move），所以伤害、冷却、耗蓝、护身符、施法动作都和玩家一样，不作弊。
 *
 * 选目标（用户 11-29 15:52 补充「尽量不被遛、只打人」）：
 *  - 一组共用一个目标（Squad.focus），只挑玩家：身边 AggroRange 格内的、或 Grudge.Ms（30 秒）内打过组里谁的（宝宝打的算它的主人；
 *    #1542 起和守卫、宝宝护主共用 Actor.hitBy，用户 12-01 同意：以前看一眼就忘，现在 30 秒内都会找回打它的人）；
 *    先挑残血的，再按法师、带宝宝的道士、其他；
 *  - 锁定后不轻易换：目标跑远了接着追，被别人打也不换；只有目标死了、离开本图、进了安全区才放下（隐身骗不了人机：原版隐身只骗怪，
 *    用户 12-02 #1561 定人机照样看得见隐身的玩家；人机的骷髅神兽是怪，照原版看不见，MonsterAi），
 *    或者过了换目标冷却、另一个玩家残血就在身边才改打他；
 *  - 宝宝不当目标：宝宝打它就去打宝宝的主人；只有身边一个能打的玩家都没有时，才打正在打它的宝宝（人穿怪走，宝宝挡不住路）。
 *  - 卧龙山庄守站点的人机不按组共享，各自选（警戒范围 + 身边人机挨打一起记仇，#1591），见 watch。
 *
 * 打法（用户 12-02 #1562 简化成三职业各几条，攻沙巴克和试炼房一样）：
 *  - 战士：追着人砍（人穿怪走，不讲走位），烈火好了贴身砸；身边两个以上敌人开半月、刺杀位出刀、隔两三格直线时野蛮冲撞；
 *  - 法师：魔法盾破了就重开；冰咆哮砸目标；
 *  - 道士：宝宝死了先补召（开局就带满，Bots.escort）；组里（试炼房只有自己）没满血、也没在治愈回血的加血；没神圣战甲术、幽灵盾的补上；
 *    目标没中毒就下毒；其余时间灵魂火符砸人。
 *  - 法师道士够不着（超出施法距离）就走过去；蓝不够放招了就走上去用手砍（closeIn）。不退步拉距离、不躲火墙（三职业都不躲）。
 * 血低于一半喝慢回的药，低于两成用万年雪霜，蓝少喝蓝药；这张图不许喝的不带（试炼房只带蓝药，#1562）；药喝完了也不逃，打到死（#1519）。
 * 没目标时跟着组里第一个人，第一个人回本组地盘。
 * 人机不进安全区、不踩传送点（allowed）。
 */
object BotAi:
  import BotTactics.*

  /** 人机能站的格子：不在安全区、不是传送点 */
  def allowed(w: World, c: Cell): Boolean =
    !SafeZone.covers(w.mapId, c) && !w.catalog.routesByMap.getOrElse(w.mapId, Nil).exists(_.at == c)

  def think(w: World, p: Player, mind: BotMind, squad: Squad, mates: Vector[Player]): Unit =
    if !p.dead && w.now >= mind.nextThink && w.now >= p.busyUntil then
      mind.nextThink = w.now + ThinkMs + w.rngOf.random(ThinkJitterMs)
      val focus = squad.order match
        case BotOrder.Hold(post, leash, _, Reprisal.Watch(help)) => watch(w, p, mind, post, leash, help)
        case _ =>
          decide(w, p, squad, mates)
          squad.focus.flatMap(w.actor).filter(t => valid(w, p, t) && reaches(squad, mates, t))
      // 让神兽知道主人在打谁（神兽变身看主人的目标，MonsterAi）
      p.engaged = focus.map(t => Engaged(t.id, w.now))
      drink(w, p, mind, squad.thirst)
      if w.now >= p.busyUntil then
        p.job match
          case Job.Warrior => warrior(w, p, squad, focus, mates)
          case Job.Wizard  => wizard(w, p, squad, focus, mates)
          case Job.Taoist  => taoist(w, p, squad, focus, mates)
      // 施法间隔一到就再想一次，不多等一整轮（不然约 1 秒才放一下，玩家 0.8 秒一下；#1557 用户 12-02 定）
      if p.spellUntil > w.now && p.spellUntil < mind.nextThink then mind.nextThink = p.spellUntil + w.rngOf.random(ThinkJitterMs)

  // ---------------- 选目标（全组一起） ----------------

  /**
   * 能当目标的：活着、在本图、不在安全区的真人玩家或真人的宝宝，而且是我的敌人
   * （攻沙巴克的人机只打对面带旗的，#1441，Look.hostile）。隐身的照样算（人机是人，原版隐身只骗怪，#1561）。
   */
  private def valid(w: World, me: Player, t: Actor): Boolean =
    !t.dead && w.present(t) && !w.justice.inSafeZone(t) && w.justice.personOf(t).isDefined && w.isEnemy(me, t)

  private def near(members: Vector[Player], a: Actor, r: Int): Boolean = members.exists(_.cell.chebyshev(a.cell) <= r)

  /** 这组的打法让不让打 t（#1441）：守岗的只打离岗位近的，往前冲的只打身边的 */
  private def reaches(squad: Squad, members: Vector[Player], t: Actor): Boolean = squad.order match
    case BotOrder.Roam                    => true
    case BotOrder.Hold(post, leash, _, _) => post.chebyshev(t.cell) <= leash
    case BotOrder.March(_, _, reach, _)   => near(members, t, reach)

  /** 30 秒内打过 bodies 里谁（含他们的宝宝）的：人或宝宝 */
  private def hitters(w: World, bodies: Vector[Player]): Vector[Actor] =
    (bodies ++ bodies.flatMap(_.pets.flatMap(w.actor))).flatMap(_.recentHitter(w.now).flatMap(w.actor)).distinctBy(_.id)

  /**
   * 各自选目标（卧龙山庄守站点的人机，用户 12-03 00:47 #1591：不按组共享目标，不能白嫖、不能拉出来单挑）：
   *  - 警戒：离站点 leash 格内的玩家都打；
   *  - 仇恨：自己和身边 help 格内的人机（含它们的宝宝）30 秒内被谁打过（宝宝打的算主人），那人离站点 leash + 施法距离以内就追着打；
   *  - 目标出了上面的范围（离开警戒圈且不记仇，或跑出 leash + 施法距离）就放下、回站点。
   * 先挑、换目标的规矩同组的（BotTactics：先残血再按职业；锁定后过了冷却、身边有更残的才换）；身边一个能打的人都没有时打正在打我们的宝宝。
   */
  private def watch(w: World, me: Player, mind: BotMind, post: Cell, leash: Int, help: Int): Option[Actor] =
    val chase   = leash + SpellRules.CastRange
    val allies  = w.characters.collect { case b: Bot if !b.dead && w.present(b) && b.cell.chebyshev(me.cell) <= help => b: Player }.toVector
    val hitters = BotAi.hitters(w, allies)
    val grudge  = hitters.flatMap(w.justice.ownerOf).map(_.id).toSet
    def eligible(t: Actor): Boolean =
      val d = post.chebyshev(t.cell)
      valid(w, me, t) && (d <= leash || (d <= chase && w.justice.ownerOf(t).exists(o => grudge(o.id))))
    val people = w.players.filter(eligible).toVector
    val pets   = hitters.collect { case m: Monster if eligible(m) => m }
    def set(t: Actor): Option[Actor] =
      if !mind.focus.contains(t.id) then
        mind.focus = Some(t.id)
        mind.focusSince = w.now
      Some(t)
    val picked = mind.focus.flatMap(w.actor).filter(eligible) match
      case Some(t: Player) =>
        val switchTo = Option.when(w.now - mind.focusSince >= SwitchCooldownMs)(
          people.find(q => q.id != t.id && q.cell.chebyshev(me.cell) <= SwitchNear && lowHp(q) && !lowHp(t))
        ).flatten
        switchTo.fold(Some(t))(set)
      case Some(t) => best(Vector(me), people).fold(Some(t))(set)
      case None    => best(Vector(me), people).orElse(pets.headOption).flatMap(set)
    if picked.isEmpty then mind.focus = None
    picked

  private def decide(w: World, me: Player, squad: Squad, members: Vector[Player]): Unit =
    if squad.decidedAt != w.now then
      squad.decidedAt = w.now
      def near(a: Actor, r: Int) = BotAi.near(members, a, r)
      def valid(t: Actor) = BotAi.valid(w, me, t) && reaches(squad, members, t)
      // 30 秒内打过组里谁的（组里道士的宝宝挨打也算，卧龙山庄用户 12-02 #1570 定「宝宝也算进全组仇恨」）
      val hitters  = BotAi.hitters(w, members)
      val avengers = hitters.flatMap(w.justice.ownerOf).distinctBy(_.id).filter(q => valid(q) && near(q, HelpRange))
      val nearby   = w.players.filter(q => valid(q) && near(q, AggroRange)).toVector
      val people   = (avengers ++ nearby).distinctBy(_.id)
      val pets     = hitters.collect { case m: Monster if valid(m) => m }
      def set(t: Actor): Unit =
        if !squad.focus.contains(t.id) then
          squad.focus = Some(t.id)
          squad.focusSince = w.now
      squad.focus.flatMap(w.actor).filter(valid) match
        case Some(t: Player) =>
          // 锁定了人：过了冷却、身边有更残的人才换
          if w.now - squad.focusSince >= SwitchCooldownMs then
            people.find(q => q.id != t.id && near(q, SwitchNear) && lowHp(q) && !lowHp(t)).foreach(set)
        case Some(_) =>
          // 打着宝宝：一有人就换去打人
          best(members, people).foreach(set)
        case None =>
          best(members, people).orElse(pets.headOption) match
            case Some(t) => set(t)
            case None    => squad.focus = None

  private def lowHp(a: Actor): Boolean = a.hp * Percent.Whole < a.maxHp * SwitchLowHpPct

  /** 按 bot-tactics.tsv 的 targetOrder 逐条比（BotTactics.preyRank；内置：先残血，再法师、带宝宝的道士、其他），都一样按离组里最近的人的距离 */
  private def best(members: Vector[Player], people: Vector[Player]): Option[Player] =
    import scala.math.Ordering.Implicits.seqOrdering
    val order = TargetOrder
    def rank(q: Player): Vector[Boolean] = preyRank(order, lowHp(q), q.job, q.pets.nonEmpty)
    def dist(q: Player): Int = members.map(_.cell.chebyshev(q.cell)).minOption.getOrElse(Int.MaxValue)
    people.minByOption(q => (rank(q), dist(q)))

  // ---------------- 喝药 ----------------

  private def hpPct(p: Player): Int = p.hp * Percent.Whole / math.max(1, p.maxHp)

  /** 包裹里第一瓶合要求、这张图许喝的药 */
  private def potion(w: World, p: Player)(want: ItemKind.Potion => Boolean): Option[ItemUid] =
    val drugs = Drugs.at(w.mapDef)
    p.bag.iterator.flatten.find { it =>
      w.catalog.item(it.name).map(_.kind).exists {
        case k: ItemKind.Potion => drugs.permits(k) && want(k)
        case _                  => false
      }
    }.map(_.uid)

  /**
   * 该喝就喝：血先（急救药、慢回的红药），血不用喝或没有能喝的红药再看蓝（试炼房只带蓝药，#1562）。
   * Thirst.Full（卧龙山庄，#1570）：不满血就喝红药、不满蓝就喝蓝药（没在回的时候），不看门槛。
   */
  private def drink(w: World, p: Player, mind: BotMind, thirst: Thirst): Unit =
    if w.now - mind.lastPotion >= PotionGapMs then
      val healing = p.potions.exists(_.hpPerTick > 0)
      val manaing = p.potions.exists(_.mpPerTick > 0)
      val (hpLine, mpLine) = thirst match
        case Thirst.Tactics => (PotionHpPct, ManaPct)
        case Thirst.Full    => (Percent.Whole, Percent.Whole)
      val forHp =
        if hpPct(p) < UrgentHpPct then potion(w, p)(k => k.instant && k.hp > 0).orElse(Option.when(!healing)(potion(w, p)(k => !k.instant && k.hp > 0)).flatten)
        else if p.hp * Percent.Whole < p.maxHp * hpLine && !healing then potion(w, p)(k => !k.instant && k.hp > 0)
        else None
      def forMp = Option.when(p.mp * Percent.Whole < p.stats.maxMp * mpLine && !manaing)(potion(w, p)(k => !k.instant && k.mp > 0)).flatten
      val pick = forHp.orElse(forMp)
      pick.foreach { uid =>
        if PlayerOps.useItem(w, p, uid).isRight then mind.lastPotion = w.now
      }

  // ---------------- 各职业 ----------------

  /** 烈火、攻杀蓄好了这一刀只打正前方一格（Combat.swing 先挑它们，不出刺杀），要贴身才砍得到 */
  private def reachOf(p: Player): Reach =
    if p.fireReady || p.powerHitReady then Reach.Adjacent else Reach.of(p.longHitOn, p.knows(Skill.LongHit))

  /** 站在这儿就砍得到 t */
  private def canStrike(w: World, p: Player, t: Actor): Boolean = MeleeReach.canStrike(reachOf(p), p.cell, t.cell, w.terrain.walkable)

  /** 贴身砍一刀（法师道士没蓝时也这样还手） */
  private def swing(w: World, p: Player, t: Actor): Unit = Combat.attack(w, p, p.cell.dirTo(t.cell)): Unit

  private def warrior(w: World, p: Player, squad: Squad, focus: Option[Actor], mates: Vector[Player]): Unit = focus match
    case None => idle(w, p, squad, mates)
    case Some(t) =>
      val d = p.cell.chebyshev(t.cell)
      if canStrike(w, p, t) then
        p.wideHitOn = wideFoes(w, p, t) >= WideHitFoes
        if !p.fireReady && d == 1 then cast(w, p, Skill.FireSword, None): Unit
        swing(w, p, t)
      // 冲撞：面前那格要空着、或站着比自己等级低的敌人（墙、同伙挡着就一步都冲不出去，白放还自己撞墙挨一下，#1527）
      else if d >= RushMinDist && d <= RushMaxDist && inLine(p.cell, t.cell) && rushOpen(w, p, p.cell.step(p.cell.dirTo(t.cell))) &&
        cast(w, p, Skill.Rush, Some(t)) then ()
      else
        val path = MeleeReach.path(reachOf(p), walkable(w, p), w.terrain.walkable, p.cell, t.cell, PathNodes)
        follow(w, p, path, run = d > RunBeyond, t.cell)

  private def wizard(w: World, p: Player, squad: Squad, focus: Option[Actor], mates: Vector[Player]): Unit =
    if !p.statuses.has(StatusKind.Shield) && cast(w, p, Skill.MagicShield, None) then ()
    else focus match
      case None => idle(w, p, squad, mates)
      case Some(t) =>
        if p.cell.chebyshev(t.cell) > SpellRules.CastRange then approach(w, p, t.cell)
        else if !cast(w, p, Skill.IceStorm, Some(t)) then closeIn(w, p, t)

  private def taoist(w: World, p: Player, squad: Squad, focus: Option[Actor], mates: Vector[Player]): Unit =
    // 宝宝死了先补召（召满骷髅/48 级起白虎和神兽各 SpellRules.SummonsEach 只，用户 11-29 17:35 #1441；开局就带满，#1562）
    def have(slot: MonsterName) = w.roster.summoned(p).count(_ == slot)
    def inRange(a: Actor) = a.cell.chebyshev(p.cell) <= SpellRules.CastRange
    // 加血：没满血、也没在治愈回血的（用户 12-02 #1562），先加最残的
    val hurt     = mates.filter(m => inRange(m) && m.mending.isEmpty && m.hp < m.maxHp).minByOption(m => m.hp.toDouble / m.maxHp)
    val bare     = mates.find(m => inRange(m) && !m.statuses.has(StatusKind.ArmorUp))
    val unwarded = mates.find(m => inRange(m) && !m.statuses.has(StatusKind.MagicArmorUp))
    val support =
      (have(SpellRules.SkeletonPet) < SpellRules.SummonsEach && cast(w, p, Skill.SummonSkeleton, None)) ||
        (have(SpellRules.ShinsuPet) < SpellRules.SummonsEach && cast(w, p, Skill.SummonShinsu, None)) ||
        hurt.exists(m => cast(w, p, Skill.Healing, Some(m))) ||
        bare.exists(m => cast(w, p, Skill.HolyArmor, Some(m))) ||
        unwarded.exists(m => cast(w, p, Skill.SoulShield, Some(m)))
    if !support then focus match
      case None => idle(w, p, squad, mates)
      case Some(t) =>
        if p.cell.chebyshev(t.cell) > SpellRules.CastRange then approach(w, p, t.cell)
        else
          val done =
            (Amulets.canAddPoison(w, p, t) && cast(w, p, Skill.Poisoning, Some(t))) || cast(w, p, Skill.SoulFireBall, Some(t))
          if !done then closeIn(w, p, t)

  // ---------------- 出手与走位 ----------------

  private def levelOf(a: Actor): Int = a match
    case q: Player  => q.level
    case m: Monster => m.defn.level
    case _: Npc     => 0

  /**
   * 放一个技能（目标为空是对自己），放出去了返回 true；没学会、冷却中、没蓝没符、离上一个魔法不够施法间隔都是 false。
   */
  private def cast(w: World, p: Player, s: Skill, target: Option[Actor]): Boolean =
    p.knows(s) && Combat.cast(w, p, s.id, SpellTarget(target.fold(p.cell)(_.cell), target)) == Outcome.Done

  /** 冲撞面前这格冲得过去：空地，或站着推得动的（比自己等级低的敌人） */
  private def rushOpen(w: World, p: Player, front: Cell): Boolean =
    w.grid.canEnter(front) || w.occupants(front).exists(a => valid(w, p, a) && levelOf(a) < p.level)

  /** 朝 t 砍一刀半月砍得到的敌人（玩家和玩家的宝宝）：和半月实际砍到的格子一致（#1586） */
  private def wideFoes(w: World, p: Player, t: Actor): Int =
    Combat.wideReach(w, p, p.cell.dirTo(t.cell)).count(a => valid(w, p, a))

  private def inLine(a: Cell, b: Cell): Boolean =
    val dx = b.x - a.x
    val dy = b.y - a.y
    dx == 0 || dy == 0 || math.abs(dx) == math.abs(dy)

  private def walkable(w: World, p: Player)(c: Cell): Boolean = w.walkableFor(p)(c) && allowed(w, c)

  /** 走到 to 身边 */
  private def approach(w: World, p: Player, to: Cell): Unit =
    val path = Path.find(walkable(w, p), p.cell, to, PathNodes, adjacent = true)
    follow(w, p, path, run = p.cell.chebyshev(to) > RunBeyond, to)

  /**
   * 法师道士这一下没放出招：贴身就砍；蓝不够放本职业的攻击技能了就走上去砍（用户 12-02 #1562）。
   * 有蓝只是冷却、施法间隔没到（#1525 起放完魔法 0.6 秒就能走、0.8 秒才能再放）就站着等下一招。
   */
  private def closeIn(w: World, p: Player, t: Actor): Unit =
    if w.now >= p.busyUntil && w.now >= p.spellUntil then
      if p.cell.chebyshev(t.cell) <= 1 then swing(w, p, t)
      else if outOfMana(w, p) then approach(w, p, t.cell)

  /** 蓝不够放本职业的攻击技能了（法师冰咆哮、道士灵魂火符）；战士或没学这招的算没蓝 */
  private def outOfMana(w: World, p: Player): Boolean =
    val main = if p.job == Job.Taoist then Skill.SoulFireBall else Skill.IceStorm
    p.skills.find(_.id == main.id).flatMap(l => w.catalog.skill(main.id).map(SkillCost.mana(_, l.level))).forall(p.mp < _)

  /** 沿路走一步；路的前两步同方向且 run 时跑两格。走不了就转过去等一下。 */
  private def follow(w: World, p: Player, path: Option[List[Dir]], run: Boolean, to: Cell): Unit =
    val moved = path match
      case Some(a :: b :: _) if run && a == b => w.grid.move(p, a, run = true) || w.grid.move(p, a, run = false)
      case Some(a :: _)                       => w.grid.move(p, a, run = false)
      case _                                  => false
    if !moved then
      w.grid.face(p, p.cell.dirTo(to))
      p.busyUntil = w.now + StuckWaitMs

  /**
   * 没目标：组里第一个人按这组的打法走，其他人跟着第一个人。
   *  - 闲逛、守岗：回地盘或岗位（Squad.home），在 HomeLeash 格内偶尔走两步（地盘没挑出来就原地闲逛）；
   *  - 往前冲（#1441）：走向下一个路点，到了 2 格内就换下一个；路点走完就走到通往目的图的门旁边（Bots.breach 把人送过去）。
   */
  private def idle(w: World, p: Player, squad: Squad, mates: Vector[Player]): Unit =
    val rng: Rng = w.rngOf
    mates.headOption.filter(_.id != p.id) match
      case Some(lead) if p.cell.chebyshev(lead.cell) > Regroup => approach(w, p, lead.cell)
      case Some(lead) =>
        // 往前冲的不等第一个人：跟紧了也接着往前（不然第一个人一过门，后面的人就停在原地）
        squad.order match
          case BotOrder.March(_, _, _, _) if p.cell.chebyshev(lead.cell) > MarchKeepUp => approach(w, p, lead.cell)
          case BotOrder.March(Nil, to, _, _)                                  => toGate(w, p, to)
          case _                                                               => ()
      case None =>
        squad.order match
          case m @ BotOrder.March(next :: rest, _, _, _) =>
            if p.cell.chebyshev(next) <= WaypointReach then squad.order = m.copy(waypoints = rest)
            else approach(w, p, next)
          case BotOrder.March(Nil, to, _, _) => toGate(w, p, to)
          case _ =>
            squad.home match
              case Some(home) if p.cell.chebyshev(home) > BotSquads.HomeLeash => approach(w, p, home)
              case home =>
                if rng.random(Percent.Whole) < WanderPct then
                  val d    = Dir.fromCode(rng.random(Dir.values.length))
                  val next = p.cell.step(d)
                  if walkable(w, p)(next) && home.forall(_.chebyshev(next) <= BotSquads.HomeLeash) then w.grid.move(p, d, run = false): Unit

  /** 走到通往 to 那张图的最近一扇门旁边 */
  private def toGate(w: World, p: Player, to: MapId): Unit =
    w.catalog.routesByMap.getOrElse(w.mapId, Nil).filter(_.to == to).map(_.at).minByOption(_.chebyshev(p.cell)).foreach(approach(w, p, _))
