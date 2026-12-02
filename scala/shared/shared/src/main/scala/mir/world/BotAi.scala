package mir.world

import mir.core.*
import mir.model.Job
import mir.rules.{BotSquads, BotTactics, Rng, SafeZone, Skill, SpellRules}
import mir.terrain.{MeleeReach, Path, Reach}
import mir.world.skills.Amulets
import mir.data.ItemKind

/**
 * 中心思想（用户 12-01 16:42 #1519）：打伤害、躲伤害，不因为自己的血量改变打法（残血不逃、不缩）。自己的血只用来决定喝不喝药
 * （试炼房不带药）；改打法、加新动作都对照这条，躲闪不能连着来（见 think 里的 mayDodge）。
 *
 * 人机怎么打（#1440）：每个人机隔 BotTactics.ThinkMs 想一次，用和真人一样的规则出手（Combat.attack / Combat.cast、PlayerOps.useItem、
 * Placement.move），所以伤害、冷却、耗蓝、护身符、施法动作都和玩家一样，不作弊。
 *
 * 选目标（用户 11-29 15:52 补充「尽量不被遛、只打人」）：
 *  - 一组共用一个目标（Squad.focus），只挑玩家：身边 AggroRange 格内的、或 Grudge.Ms（30 秒）内打过组里谁的（宝宝打的算它的主人；
 *    #1542 起和守卫、宝宝护主共用 Actor.hitBy，用户 12-01 同意：以前看一眼就忘，现在 30 秒内都会找回打它的人）；
 *    先挑残血的，再按法师、带宝宝的道士、其他；
 *  - 锁定后不轻易换：目标跑远了接着追，被别人打也不换；只有目标死了、离开本图、进了安全区或隐身了才放下，
 *    或者过了换目标冷却、另一个玩家残血就在身边才改打他；
 *  - 宝宝不当目标：宝宝打它就去打宝宝的主人；只有身边一个能打的玩家都没有时，才打正在打它的宝宝（人穿怪走，宝宝挡不住路）。
 * 打法：战士贴身或刺杀位出刀、开烈火、身边两个以上敌人开半月、隔两三格直线时野蛮冲撞，挨了贴身一刀有时换到目标身边另一格再砍；
 * 法师开魔法盾、和目标保持 KeepMin 格以上（贴身先放抗拒火环；同级、背靠墙或身后有人推不开的不放，放了一个都没推动下一下也不放，#1527）、扎堆放冰咆哮/爆裂火焰、目标脚下放火墙、平时雷电术；
 * 道士召神兽、给组里缺血的治愈、给组里的人加神圣战甲术和幽灵盾、给目标补红绿毒、平时灵魂火符，同样保持距离。
 * 走位（用户 12-01 #1519）：法师道士近于 KeepMin（含贴身）时退一步、一定回手一招再退，不连着退；往后退挑离目标远、身后还有路的格子（不钻墙角）；
 * 站在敌人的火墙上就先挪开，追人、退的路都绕开敌人的火墙。
 * 血低于一半喝慢回的药，低于两成用万年雪霜；药喝完了（试炼房本来就不带药）也不逃，打到死（用户 12-01 #1519）。
 * 没目标时跟着组里第一个人，第一个人回本组地盘。
 * 人机不进安全区、不踩传送点（allowed）。
 */
object BotAi:
  import BotTactics.*

  private val PathNodes = 2000

  /** 人机能站的格子：不在安全区、不是传送点 */
  def allowed(w: World, c: Cell): Boolean =
    !SafeZone.covers(w.mapId, c) && !w.catalog.routesByMap.getOrElse(w.mapId, Nil).exists(_.at == c)

  /**
   * 这一次想事时看到的：focus 正在打的、struck 上次想事以来掉了血、burning 敌人的火墙烧着的格子、
   * mayDodge 这一下许不许躲（上一下躲过了就不许）。
   */
  private final case class Sight(focus: Option[Actor], struck: Boolean, burning: Set[Cell], mayDodge: Boolean)

  def think(w: World, p: Player, mind: BotMind, squad: Squad, mates: Vector[Player]): Unit =
    if !p.dead && w.now >= mind.nextThink && w.now >= p.busyUntil then
      mind.nextThink = w.now + ThinkMs + w.rngOf.random(100)
      decide(w, p, squad, mates)
      val focus = squad.focus.flatMap(w.actor).filter(t => valid(w, p, t) && reaches(squad, mates, t))
      // 让神兽知道主人在打谁（神兽变身看主人的目标，MonsterAi）
      p.engaged = focus.map(t => Engaged(t.id, w.now))
      // 躲闪（往后退、踩火挪开、换位）不连着来：躲过一下，下一下就出手。不然玩家一直贴身追、或者拿火墙把自己围起来，
      // 人机就会只躲不打（#1519 用户 16:26 问到）
      val sight = Sight(focus, p.hp < mind.lastHp, burning(w, p), mayDodge = !mind.dodged)
      mind.dodged = false
      drink(w, p, mind)
      mind.lastHp = p.hp
      if w.now >= p.busyUntil then
        // 战士在火上但站这儿就砍得到人：先砍（玩家拿火墙围住自己也得挨刀）
        val striking = p.job == Job.Warrior && focus.exists(t => canStrike(w, p, t))
        if sight.burning(p.cell) && !striking && dodge(mind, sight)(stepOffFire(w, p, sight)) then ()
        else
          p.job match
            case Job.Warrior => warrior(w, p, squad, mind, sight, mates)
            case Job.Wizard  => wizard(w, p, squad, mind, sight, mates)
            case Job.Taoist  => taoist(w, p, squad, mind, sight, mates)
      // 施法间隔一到就再想一次，不多等一整轮（不然约 1 秒才放一下，玩家 0.8 秒一下；#1557 用户 12-02 定）
      if p.spellUntil > w.now && p.spellUntil < mind.nextThink then mind.nextThink = p.spellUntil + w.rngOf.random(100)

  /** 躲一下：这一下许躲才去躲（move），躲成了记下来（下一下不许再躲） */
  private def dodge(mind: BotMind, sight: Sight)(move: => Boolean): Boolean =
    val moved = sight.mayDodge && move
    if moved then mind.dodged = true
    moved

  /** 敌人放的火墙正烧着的格子（自己和同伙的不算） */
  private def burning(w: World, p: Player): Set[Cell] =
    w.activeFields.iterator.collect {
      case Field(_, cell, FieldEffect.Fire(owner, _), _, _) if owner != p.id && w.actor(owner).exists(o => w.isEnemy(p, o)) => cell
    }.toSet

  // ---------------- 选目标（全组一起） ----------------

  /**
   * 能当目标的：活着、在本图、不在安全区、没隐身的真人玩家或真人的宝宝，而且是我的敌人
   * （攻沙巴克的人机只打对面带旗的，#1441，Look.hostile）。
   */
  private def valid(w: World, me: Player, t: Actor): Boolean =
    !t.dead && w.present(t) && !w.justice.inSafeZone(t) && !t.statuses.has(StatusKind.Invisible) &&
      w.justice.personOf(t).isDefined && w.isEnemy(me, t)

  private def near(members: Vector[Player], a: Actor, r: Int): Boolean = members.exists(_.cell.chebyshev(a.cell) <= r)

  /** 这组的打法让不让打 t（#1441）：守岗的只打离岗位近的，往前冲的只打身边的 */
  private def reaches(squad: Squad, members: Vector[Player], t: Actor): Boolean = squad.order match
    case BotOrder.Roam                 => true
    case BotOrder.Hold(post, leash, _) => post.chebyshev(t.cell) <= leash
    case BotOrder.March(_, _, reach, _) => near(members, t, reach)

  private def decide(w: World, me: Player, squad: Squad, members: Vector[Player]): Unit =
    if squad.decidedAt != w.now then
      squad.decidedAt = w.now
      def near(a: Actor, r: Int) = BotAi.near(members, a, r)
      def valid(t: Actor) = BotAi.valid(w, me, t) && reaches(squad, members, t)
      // 30 秒内打过组里谁的
      val hitters = members.flatMap(_.recentHitter(w.now).flatMap(w.actor)).distinctBy(_.id)
      val avengers = hitters.flatMap(w.justice.ownerOf).collect { case q: Player if valid(q) && near(q, HelpRange) => q }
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

  private def lowHp(a: Actor): Boolean = a.hp * 100 < a.maxHp * SwitchLowHpPct

  /** 先残血，再法师、带宝宝的道士、其他，最后按离组里最近的人的距离 */
  private def best(members: Vector[Player], people: Vector[Player]): Option[Player] =
    def rank(q: Player): Int = q.job match
      case Job.Wizard                     => 0
      case Job.Taoist if q.pets.nonEmpty  => 1
      case _                              => 2
    def dist(q: Player): Int = members.map(_.cell.chebyshev(q.cell)).minOption.getOrElse(Int.MaxValue)
    people.minByOption(q => (if lowHp(q) then 0 else 1, rank(q), dist(q)))

  // ---------------- 喝药 ----------------

  private def hpPct(p: Player): Int = p.hp * 100 / math.max(1, p.maxHp)

  /** 包裹里第一瓶合要求的药 */
  private def potion(w: World, p: Player)(want: ItemKind.Potion => Boolean): Option[ItemUid] =
    p.bag.iterator.flatten.find { it =>
      w.catalog.item(it.name).map(_.kind).exists {
        case k: ItemKind.Potion => want(k)
        case _                  => false
      }
    }.map(_.uid)

  private def drink(w: World, p: Player, mind: BotMind): Unit =
    if w.now - mind.lastPotion >= PotionGapMs then
      val healing = p.potions.exists(_.hpPerTick > 0)
      val manaing = p.potions.exists(_.mpPerTick > 0)
      val pick =
        if hpPct(p) < UrgentHpPct then potion(w, p)(k => k.instant && k.hp > 0).orElse(Option.when(!healing)(potion(w, p)(k => !k.instant && k.hp > 0)).flatten)
        else if hpPct(p) < PotionHpPct && !healing then potion(w, p)(k => !k.instant && k.hp > 0)
        else if p.mp * 100 < p.stats.maxMp * ManaPct && !manaing then potion(w, p)(k => !k.instant && k.mp > 0)
        else None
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

  private def warrior(w: World, p: Player, squad: Squad, mind: BotMind, sight: Sight, mates: Vector[Player]): Unit = sight.focus match
    case None => idle(w, p, squad, mates)
    case Some(t) =>
      val reach = reachOf(p)
      val d     = p.cell.chebyshev(t.cell)
      if sight.struck && d == 1 && w.rngOf.random(100) < SidestepPct && dodge(mind, sight)(sidestep(w, p, t.cell, sight)) then ()
      else if canStrike(w, p, t) then
        p.wideHitOn = foesAround(w, p) >= 2
        if !p.fireReady && d == 1 then cast(w, p, Skill.FireSword, None): Unit
        swing(w, p, t)
      // 冲撞：面前那格要空着、或站着比自己等级低的敌人（墙、同伙挡着就一步都冲不出去，白放还自己撞墙挨一下，#1527）
      else if (d == 2 || d == 3) && inLine(p.cell, t.cell) && rushOpen(w, p, p.cell.step(p.cell.dirTo(t.cell))) &&
        cast(w, p, Skill.Rush, Some(t)) then ()
      else
        val path = MeleeReach.path(reach, safe(w, p, sight), w.terrain.walkable, p.cell, t.cell, PathNodes)
          .orElse(MeleeReach.path(reach, walkable(w, p), w.terrain.walkable, p.cell, t.cell, PathNodes))
        follow(w, p, path, run = d > 2, t.cell)

  private def wizard(w: World, p: Player, squad: Squad, mind: BotMind, sight: Sight, mates: Vector[Player]): Unit =
    if !p.statuses.has(StatusKind.Shield) && cast(w, p, Skill.MagicShield, None) then ()
    else sight.focus match
      case None => idle(w, p, squad, mates)
      case Some(t) =>
        val d = p.cell.chebyshev(t.cell)
        // 上一下放的抗拒火环一个都没推动，这一下不放（退开或放别的招），防推不动还一直放（#1527）
        val mayRepel = !mind.repelMissed
        mind.repelMissed = false
        val pushable = if d <= 1 && mayRepel then shovable(w, p) else Vector.empty
        if pushable.nonEmpty && repel(w, p, mind, pushable) then ()
        else if kite(w, p, mind, t.cell, d, sight) then ()
        else if d > SpellRules.CastRange then approach(w, p, t.cell, sight)
        else
          val crowd = w.actorsNow.count(a => a.cell.chebyshev(t.cell) <= SpellRules.BlastRadius && valid(w, p, a))
          val burnt = w.activeFields.exists(_.cell == t.cell)
          val done =
            (crowd >= 2 && (cast(w, p, Skill.IceStorm, Some(t)) || cast(w, p, Skill.FireBang, Some(t)))) ||
              (!burnt && d >= 2 && cast(w, p, Skill.FireWall, Some(t))) ||
              // 雷电还在冷却就放冰咆哮（间隔比雷电短），单挑也不干等（#1557 用户 12-02 定）
              cast(w, p, Skill.Thunder, Some(t)) || cast(w, p, Skill.IceStorm, Some(t)) || cast(w, p, Skill.FireBall, Some(t))
          if !done && w.now >= p.busyUntil && w.now >= p.spellUntil then closeIn(w, p, t, sight)

  private def taoist(w: World, p: Player, squad: Squad, mind: BotMind, sight: Sight, mates: Vector[Player]): Unit =
    // 召满骷髅（48 级起白虎）和神兽各 SpellRules.SummonsEach 只（用户 11-29 17:35 #1441），死了补召
    def have(slot: MonsterName) = w.roster.summoned(p).count(_ == slot)
    def inRange(a: Actor) = a.cell.chebyshev(p.cell) <= SpellRules.CastRange
    val hurt   = mates.filter(m => inRange(m) && m.mending.isEmpty && m.hp * 100 < m.maxHp * HealPct).minByOption(m => m.hp.toDouble / m.maxHp)
    val bare   = mates.find(m => inRange(m) && !m.statuses.has(StatusKind.ArmorUp))
    val unwarded = mates.find(m => inRange(m) && !m.statuses.has(StatusKind.MagicArmorUp))
    // 被贴身先退开再做别的（不站着挨砍补状态）
    val pressed = sight.focus.exists(t => p.cell.chebyshev(t.cell) <= 1 && kite(w, p, mind, t.cell, 1, sight))
    val support = pressed ||
      (have(SpellRules.SkeletonPet) < SpellRules.SummonsEach && cast(w, p, Skill.SummonSkeleton, None)) ||
        (have(SpellRules.ShinsuPet) < SpellRules.SummonsEach && cast(w, p, Skill.SummonShinsu, None)) ||
        hurt.exists(m => cast(w, p, Skill.Healing, Some(m))) ||
        bare.exists(m => cast(w, p, Skill.HolyArmor, Some(m))) ||
        unwarded.exists(m => cast(w, p, Skill.SoulShield, Some(m)))
    if !support then sight.focus match
      case None => idle(w, p, squad, mates)
      case Some(t) =>
        val d = p.cell.chebyshev(t.cell)
        if kite(w, p, mind, t.cell, d, sight) then ()
        else if d > SpellRules.CastRange then approach(w, p, t.cell, sight)
        else
          val done =
            (Amulets.canAddPoison(w, p, t) && cast(w, p, Skill.Poisoning, Some(t))) || cast(w, p, Skill.SoulFireBall, Some(t))
          if !done && w.now >= p.busyUntil && w.now >= p.spellUntil then closeIn(w, p, t, sight)

  // ---------------- 出手与走位 ----------------

  private def levelOf(a: Actor): Int = a match
    case q: Player  => q.level
    case m: Monster => m.defn.level
    case _: Npc     => 0

  /**
   * 放一个技能（目标为空是对自己），放出去了返回 true；没学会、冷却中、没蓝没符、离上一个魔法不够施法间隔都是 false。
   * 不够施法间隔（#1525 起放完魔法 0.6 秒就能走、0.8 秒才能再放）时法师道士不贴上去近身打，站着等下一个魔法。
   */
  private def cast(w: World, p: Player, s: Skill, target: Option[Actor]): Boolean =
    p.knows(s) && Combat.cast(w, p, s.id, SpellTarget(target.fold(p.cell)(_.cell), target)) == Outcome.Done

  /**
   * 身边推得开的敌人：比自己等级低（MagPushArround）、而且被推的那一侧下一格能进（Placement.canShove）。
   * 同级的、背靠墙或身后有人/怪挡着的推不动，不算（用户 12-01 #1527：别推不开还一直放抗拒火环）。
   */
  private def shovable(w: World, p: Player): Vector[Actor] =
    Dir.values.toVector.flatMap(dir => w.occupants(p.cell.step(dir)).filter(a => valid(w, p, a) && levelOf(a) < p.level && w.grid.canShove(a, dir)))

  /** 冲撞面前这格冲得过去：空地，或站着推得动的（比自己等级低的敌人） */
  private def rushOpen(w: World, p: Player, front: Cell): Boolean =
    w.grid.canEnter(front) || w.occupants(front).exists(a => valid(w, p, a) && levelOf(a) < p.level)

  /** 放抗拒火环；放出去了却一个都没推动就记下来（下一下不再放） */
  private def repel(w: World, p: Player, mind: BotMind, around: Vector[Actor]): Boolean =
    val before = around.map(_.cell)
    val done   = cast(w, p, Skill.Repel, None)
    if done then mind.repelMissed = around.map(_.cell) == before
    done

  /** 身边一圈能打到的敌人（玩家和玩家的宝宝） */
  private def foesAround(w: World, p: Player): Int =
    Dir.values.iterator.flatMap(d => w.occupants(p.cell.step(d))).count(a => valid(w, p, a))

  private def inLine(a: Cell, b: Cell): Boolean =
    val dx = b.x - a.x
    val dy = b.y - a.y
    dx == 0 || dy == 0 || math.abs(dx) == math.abs(dy)

  private def walkable(w: World, p: Player)(c: Cell): Boolean = w.walkableFor(p)(c) && allowed(w, c)

  /** 能走、而且没有敌人的火墙 */
  private def safe(w: World, p: Player, sight: Sight)(c: Cell): Boolean = walkable(w, p)(c) && !sight.burning(c)

  /** 走到 to 身边：先找绕开火墙的路，没有再照直走 */
  private def approach(w: World, p: Player, to: Cell, sight: Sight): Unit =
    val path = Path.find(safe(w, p, sight), p.cell, to, PathNodes, adjacent = true)
      .orElse(Path.find(walkable(w, p), p.cell, to, PathNodes, adjacent = true))
    follow(w, p, path, run = p.cell.chebyshev(to) > 2, to)

  private def approach(w: World, p: Player, to: Cell): Unit = approach(w, p, to, Sight(None, false, Set.empty, mayDodge = false))

  /**
   * 法师道士这一下没放出招：贴身就砍；远于 KeepMin，或者没蓝了（试炼房不能喝药，只能砍）就往前凑，不站着不还手。
   */
  private def closeIn(w: World, p: Player, t: Actor, sight: Sight): Unit =
    if p.cell.chebyshev(t.cell) <= 1 then swing(w, p, t)
    else if p.cell.chebyshev(t.cell) > KeepMin || outOfMana(w, p) then approach(w, p, t.cell, sight)

  /** 蓝不够放本职业平时的攻击技能（法师雷电术、道士灵魂火符）了；战士或没学这招的算没蓝 */
  private def outOfMana(w: World, p: Player): Boolean =
    val main = if p.job == Job.Taoist then Skill.SoulFireBall else Skill.Thunder
    p.skills.find(_.id == main.id).flatMap(l => w.catalog.skill(main.id).map(Skill.manaCost(_, l.level))).forall(p.mp < _)

  /** 沿路走一步；路的前两步同方向且 run 时跑两格。走不了就转过去等一下。 */
  private def follow(w: World, p: Player, path: Option[List[Dir]], run: Boolean, to: Cell): Unit =
    val moved = path match
      case Some(a :: b :: _) if run && a == b => w.grid.move(p, a, run = true) || w.grid.move(p, a, run = false)
      case Some(a :: _)                       => w.grid.move(p, a, run = false)
      case _                                  => false
    if !moved then
      w.grid.face(p, p.cell.dirTo(to))
      p.busyUntil = w.now + 200

  /**
   * 法师道士拉开距离：近于 KeepMin（含贴身）就退一步；上一下躲过了这一下不退、一定回手（放招、召唤、加防）。
   * 没蓝了不退（退开也放不了招，只能贴上去砍，closeIn）。退了返回 true；不许退或退不动（被堵死）为 false，站着打。
   */
  private def kite(w: World, p: Player, mind: BotMind, from: Cell, d: Int, sight: Sight): Boolean =
    d < KeepMin && !outOfMana(w, p) && dodge(mind, sight)(retreat(w, p, from, sight))

  /**
   * 往后退（能跑就跑两格）：落脚处要比现在离 from 远、没有火墙；先挑离 from 最远的，一样远挑身后还能接着退的格子多的（不钻墙角）。
   * 退不动返回 false。
   */
  private def retreat(w: World, p: Player, from: Cell, sight: Sight): Boolean =
    val ok   = safe(w, p, sight)
    val now  = p.cell.chebyshev(from)
    def room(c: Cell): Int = Dir.values.count(d => ok(c.step(d)) && c.step(d).chebyshev(from) >= c.chebyshev(from))
    val moves = Dir.values.toVector.flatMap { d =>
      val one = p.cell.step(d)
      if !ok(one) then Vector.empty
      else Vector((d, false, one)) ++ Option.when(ok(p.cell.step(d, 2)))((d, true, p.cell.step(d, 2)))
    }
    moves
      .filter(_._3.chebyshev(from) > now)
      .sortBy((_, run, c) => (-c.chebyshev(from), -room(c), if run then 0 else 1, -c.manhattan(from)))
      .iterator
      .exists((d, run, _) => w.grid.move(p, d, run))

  /** 站在火墙上：挪到旁边没火的一格（战士挑离目标近的，法师道士挑远的）；挪不动为 false */
  private def stepOffFire(w: World, p: Player, sight: Sight): Boolean =
    val ok = safe(w, p, sight)
    val near = p.job == Job.Warrior
    Dir.values.toVector
      .filter(d => ok(p.cell.step(d)))
      .sortBy(d => sight.focus.fold(0)(t => if near then p.cell.step(d).chebyshev(t.cell) else -p.cell.step(d).chebyshev(t.cell)))
      .iterator
      .exists(d => w.grid.move(p, d, run = false))

  /** 战士挨了贴身一刀：换到目标身边另一格（随机挑），换不了为 false */
  private def sidestep(w: World, p: Player, target: Cell, sight: Sight): Boolean =
    val ok = safe(w, p, sight)
    val spots = Dir.values.toVector.filter(d => ok(p.cell.step(d)) && p.cell.step(d).chebyshev(target) == 1)
    spots.nonEmpty && w.grid.move(p, spots(w.rngOf.random(spots.size)), run = false)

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
          case BotOrder.March(_, _, _, _) if p.cell.chebyshev(lead.cell) > 2 => approach(w, p, lead.cell)
          case BotOrder.March(Nil, to, _, _)                                  => toGate(w, p, to)
          case _                                                               => ()
      case None =>
        squad.order match
          case m @ BotOrder.March(next :: rest, _, _, _) =>
            if p.cell.chebyshev(next) <= 2 then squad.order = m.copy(waypoints = rest)
            else approach(w, p, next)
          case BotOrder.March(Nil, to, _, _) => toGate(w, p, to)
          case _ =>
            squad.home match
              case Some(home) if p.cell.chebyshev(home) > BotSquads.HomeLeash => approach(w, p, home)
              case home =>
                if rng.random(100) < 5 then
                  val d    = Dir.fromCode(rng.random(8))
                  val next = p.cell.step(d)
                  if walkable(w, p)(next) && home.forall(_.chebyshev(next) <= BotSquads.HomeLeash) then w.grid.move(p, d, run = false): Unit

  /** 走到通往 to 那张图的最近一扇门旁边 */
  private def toGate(w: World, p: Player, to: MapId): Unit =
    w.catalog.routesByMap.getOrElse(w.mapId, Nil).filter(_.to == to).map(_.at).minByOption(_.chebyshev(p.cell)).foreach(approach(w, p, _))
