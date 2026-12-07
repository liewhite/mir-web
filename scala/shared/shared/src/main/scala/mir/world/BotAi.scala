package mir.world

import mir.core.*
import mir.model.Job
import mir.rules.{Drugs, BotTactics, Rng, SafeZone, SpellRules}
import mir.model.Skill
import mir.terrain.{MeleeReach, Path, Reach, Stride}
import mir.tuning.{BotMove, BotParams, BotThirst, Percent}
import mir.world.skills.Amulets
import mir.data.ItemKind
import mir.rules.SkillCost

/**
 * 中心思想（用户 12-01 16:42 #1519）：打伤害，不因为自己的血量改变打法（残血不逃、不缩）。自己的血只用来决定喝不喝药。
 *
 * 人机怎么打（#1440）：每个人机隔 ThinkMs 想一次，用和真人一样的规则出手（Combat.attack / Combat.cast、PlayerOps.useItem、
 * Placement.move），所以伤害、冷却、耗蓝、护身符、施法动作都和玩家一样，不作弊。
 * 各种旋钮和出招先后都在 bot-tactics.tsv，一种风格一列（#1707）；这一组用哪一列看人机档表「风格」（Squad.tactics），每次想事情现取。
 *
 * 选目标（#1593 起站点上的组、试炼房共用一套，各处只是参数不同：BotOrder.watch；见 watch）：
 *  - 各自选，不按组共享：警戒中心 guard 格内的玩家都打；自己或身边 help 格内的人机挨打就记仇，追到离警戒中心 guard + 施法距离；
 *    #1542 起和守卫、宝宝护主共用 Actor.hitBy，30 秒内都记得；先挑的按 targetOrder（标准：残血，再法师、带宝宝的道士、其他）；
 *  - 锁定后不轻易换：被别人打也不换；目标死了、离开本图、进了安全区、出了范围才放下（隐身骗不了人机：原版隐身只骗怪，
 *    用户 12-02 #1561 定人机照样看得见隐身的玩家；人机的骷髅神兽是怪，照原版看不见，MonsterAi），
 *    或者过了换目标冷却、另一个玩家残血就在身边才改打他；
 *  - 宝宝不当目标：宝宝打它就去打宝宝的主人；只有身边一个能打的玩家都没有时，才打正在打它的宝宝（人穿怪走，宝宝挡不住路）。
 *  - 没目标时干什么是另一层（idle）：守着的回站点闲逛，巡逻的沿路线来回走（#1626）。
 *
 * 出招（#1707 起是表里的一串招式 BotMove，标准风格就是用户 12-02 #1562 定的三职业各几条）：每次想事情从头试，第一招放出去就停。
 * 标准风格：
 *  - 战士：烈火 砍 冲撞——贴身烈火好了就砸，砍得到就砍（身边两个以上敌人开半月、刺杀位出刀），隔两三格直线时野蛮冲撞；
 *  - 法师：魔法盾 冰咆哮——魔法盾破了就重开，冰咆哮砸目标；
 *  - 道士：补召骷髅 补召神兽 治愈 神圣战甲 幽灵盾 下毒 火符——宝宝死了先补召（开局就带满，Bots.escort），组里（试炼房只有自己）
 *    没满血、也没在治愈回血的加血，没神圣战甲术、幽灵盾的补上，目标没中毒就下毒，其余时间灵魂火符砸人。
 * 所有风格都有、不进表的兜底：
 *  - 列表试完都没放成：有目标就「够得着砍、够不着走过去」（fallback）：战士砍得到就砍、砍不到走过去；法师道士超出施法距离走过去，
 *    贴身就砍，列表里的攻击魔法（冰咆哮、火符）都没蓝放了就走上去砍，有蓝只是冷却、施法间隔没到就等下一招（#1562）；不退步、不躲火墙；
 *  - 道士有目标时辅助和攻击轮流：放完一个辅助，下一招必须是攻击（用户 12-03 #1604：被人一直打时一次治愈回不满血，原来会一直加血不还手），
 *    没目标时照旧连着补辅助；
 *  - 看门狗（watchdog）：有目标、StallMs 内没走动没出手就打一条「人机发呆」日志并强行走向目标。
 * 喝药照档表的「喝药」（bot-ranks.tsv）和这一列的门槛（见 drink）；这张图不许喝的不带（试炼房只带蓝药，#1562）；药喝完了也不逃，打到死（#1519）。
 * 没目标时跟着组里第一个人，第一个人守着的回站点、巡逻的沿路线走（idle）。
 * 人机不进安全区、不踩传送点（allowed）。
 */
object BotAi:

  /** 人机能站的格子：不在安全区、不是传送点 */
  def allowed(w: World, c: Cell): Boolean =
    !SafeZone.covers(w.mapId, c) && !w.catalog.routesByMap.getOrElse(w.mapId, Nil).exists(_.at == c)

  def think(w: World, p: Player, mind: BotMind, squad: Squad, mates: Vector[Player]): Unit =
    if !p.dead && w.now >= mind.nextThink && w.now >= p.busyUntil then
      given t: BotTactics = squad.tactics
      mind.nextThink = w.now + t.ThinkMs + w.rngOf.random(t.ThinkJitterMs)
      val focus = watch(w, p, mind, squad.order)
      // 让神兽知道主人在打谁（神兽变身看主人的目标，MonsterAi）
      p.engaged = focus.map(a => Engaged(a.id, w.now))
      drink(w, p, mind, squad.thirst)
      // 喝药占着手（忙）也算在做事
      val step = if w.now >= p.busyUntil then fight(w, p, mind, squad, focus, mates) else Step.Acted
      watchdog(w, p, mind, squad, focus, step)
      // 施法间隔一到就再想一次，不多等一整轮（不然约 1 秒才放一下，玩家 0.8 秒一下；#1557 用户 12-02 定）
      if p.spellUntil > w.now && p.spellUntil < mind.nextThink then mind.nextThink = p.spellUntil + w.rngOf.random(t.ThinkJitterMs)

  // ---------------- 选目标（各自选，#1593） ----------------

  /**
   * 能当目标的：活着、在本图、不在安全区的真人玩家或真人的宝宝，而且是我的敌人（Look.hostile）。
   * 隐身的照样算（人机是人，原版隐身只骗怪，#1561）。
   */
  private def valid(w: World, me: Player, t: Actor): Boolean =
    !t.dead && w.present(t) && !w.justice.inSafeZone(t) && w.justice.personOf(t).isDefined && w.isEnemy(me, t)

  /** 30 秒内打过 bodies 里谁（含他们的宝宝）的：人或宝宝 */
  private def hitters(w: World, bodies: Vector[Player]): Vector[Actor] =
    (bodies ++ bodies.flatMap(_.pets.flatMap(w.actor))).flatMap(_.recentHitter(w.now).flatMap(w.actor)).distinctBy(_.id)

  /**
   * 警戒中心：守着的地方（站点中心、试炼房的刷出点）；巡逻的跟着自己走，开打后定在开打那一刻站的地方
   * （记仇的追到离那儿 guard + 施法距离，跑远了放下、回到路上接着走，不被遛离路线，#1593）。
   */
  private def center(me: Player, mind: BotMind, order: BotOrder): Cell = order match
    case BotOrder.Hold(post, _)   => post
    case BotOrder.Patrol(_, _)    => mind.ground.getOrElse(me.cell)

  /**
   * 选目标（各处共用，#1593；原为卧龙山庄的规矩，用户 12-03 00:47 #1591：不按组共享目标，不能白嫖、不能拉出来单挑）：
   *  - 警戒：离警戒中心 guard 格内的玩家都打；
   *  - 仇恨：自己和身边 help 格内的人机（含它们的宝宝）30 秒内被谁打过（宝宝打的算主人），那人离警戒中心 guard + 施法距离以内就追着打；
   *  - 宝宝打我们（用户 12-03 #1593：不许主人躲在圈外放宝宝打）：那只宝宝在 guard + 施法距离以内，主人站多远都追；
   *  - 目标出了上面的范围（离开警戒圈且不记仇，或跑出 guard + 施法距离）就放下：守着的放下时人在警戒圈外就瞬移回站点
   *    （用户 12-03 #1593：慢慢走回去的几秒会被圈外的人白打），巡逻的接着走。
   * 先挑、换目标（BotTactics）：按 targetOrder；锁定后过了冷却、身边有更残的才换；身边一个能打的人都没有时打正在打我们的宝宝。
   */
  private def watch(w: World, me: Player, mind: BotMind, order: BotOrder)(using t: BotTactics): Option[Actor] =
    val at      = center(me, mind, order)
    val guard   = order.watch.guard
    val chase   = order.watch.chase
    val help    = order.watch.help
    val allies  = w.characters.collect { case b: Bot if !b.dead && w.present(b) && b.cell.chebyshev(me.cell) <= help => b: Player }.toVector
    val hitters = BotAi.hitters(w, (me +: allies).distinctBy(_.id))
    val grudge  = hitters.flatMap(w.justice.ownerOf).map(_.id).toSet
    // 宝宝在追打范围里打我们的主人：不管主人站多远
    val masters = hitters.collect { case m: Monster if at.chebyshev(m.cell) <= chase => m }.flatMap(w.justice.ownerOf).map(_.id).toSet
    def eligible(a: Actor): Boolean =
      val d = at.chebyshev(a.cell)
      def avenged = a match
        case q: Player => masters(q.id)
        case _         => false
      valid(w, me, a) && (d <= guard || (d <= chase && w.justice.ownerOf(a).exists(o => grudge(o.id))) || avenged)
    val people = w.players.filter(eligible).toVector
    val pets   = hitters.collect { case m: Monster if eligible(m) => m }
    def set(a: Actor): Option[Actor] =
      if !mind.focus.contains(a.id) then
        mind.focus = Some(a.id)
        mind.focusSince = w.now
      Some(a)
    val picked = mind.focus.flatMap(w.actor).filter(eligible) match
      case Some(a: Player) =>
        val switchTo = Option.when(w.now - mind.focusSince >= t.SwitchCooldownMs)(
          people.find(q => q.id != a.id && q.cell.chebyshev(me.cell) <= t.SwitchNear && lowHp(q) && !lowHp(a))
        ).flatten
        switchTo.fold(Some(a))(set)
      case Some(a) => best(me, people).fold(Some(a))(set)
      case None    => best(me, people).orElse(pets.headOption).flatMap(set)
    if picked.isEmpty then
      if mind.focus.isDefined then order match
        case BotOrder.Hold(post, _) if me.cell.chebyshev(post) > guard => recall(w, me, post)
        case _                                                          => ()
      mind.focus = None
    mind.ground = picked.map(_ => at)
    picked

  /** 瞬移回站点附近（连宝宝；找不到空地就留在原地，下次放下目标再试） */
  private def recall(w: World, p: Player, post: Cell)(using t: BotTactics): Unit =
    w.freeCellNear(post, t.SpawnSpread).filter(allowed(w, _)).foreach { c =>
      w.out.sound(p.cell, Sounds.spaceOut)
      w.grid.teleportActor(p, c)
      p.pets.flatMap(w.actor).foreach(pet => w.freeCellNear(c).foreach(w.grid.teleportActor(pet, _)))
      w.out.sound(c, Sounds.spaceIn)
    }

  private def lowHp(a: Actor)(using t: BotTactics): Boolean = a.hp * Percent.Whole < a.maxHp * t.SwitchLowHpPct

  /** 按 targetOrder 逐条比（BotTactics.preyRank），都一样按离我的距离 */
  private def best(me: Player, people: Vector[Player])(using t: BotTactics): Option[Player] =
    import scala.math.Ordering.Implicits.seqOrdering
    val order = t.TargetOrder
    def rank(q: Player): Vector[Boolean] = BotTactics.preyRank(order, lowHp(q), q.job, q.pets.nonEmpty)
    people.minByOption(q => (rank(q), me.cell.chebyshev(q.cell)))

  // ---------------- 喝药 ----------------

  private def hpPct(p: Player): Int = p.hp * Percent.Whole / math.max(1, p.maxHp)
  private def mpPct(p: Player): Int = p.mp * Percent.Whole / math.max(1, p.stats.maxMp)

  /** 包裹里第一瓶合要求、这张图许喝的药 */
  private def potion(w: World, p: Player)(want: (ItemName, ItemKind.Potion) => Boolean): Option[ItemUid] =
    val drugs = Drugs.at(w.mapDef)
    p.bag.iterator.flatten.find { it =>
      w.catalog.item(it.name).map(_.kind).exists {
        case k: ItemKind.Potion => drugs.permits(k) && want(it.name, k)
        case _                  => false
      }
    }.map(_.uid)

  /**
   * 该喝就喝，先后（#1707 加太阳水；表头也写了）：
   *  1. 血低于 UrgentHpPct：急救药（urgentPotion），没有就太阳水（sunPotion），再没有喝慢回的红药（没在回血时）；
   *  2. 血低于 SunHpPct 或蓝低于 SunMpPct：太阳水；
   *  3. 血低于门槛、没在回血：慢回的红药；
   *  4. 蓝低于门槛、没在回蓝：蓝药（试炼房只带蓝药，#1562）。
   * 门槛：照打法表的是 PotionHpPct / ManaPct；不满就喝（BotThirst.Full，卧龙山庄，#1570）是满血满蓝。急救药、太阳水按名字认（两种都是一口回血回蓝的），慢回的按种类认。
   */
  private def drink(w: World, p: Player, mind: BotMind, thirst: BotThirst)(using t: BotTactics): Unit =
    if w.now - mind.lastPotion >= t.PotionGapMs then
      val healing = p.potions.exists(_.hpPerTick > 0)
      val manaing = p.potions.exists(_.mpPerTick > 0)
      val (hpLine, mpLine) = thirst match
        case BotThirst.Tactics => (t.PotionHpPct, t.ManaPct)
        case BotThirst.Full    => (Percent.Whole, Percent.Whole)
      def named(key: BotParams.Key[String]) = potion(w, p)((n, _) => n.value == t.k(key))
      def red                               = Option.when(!healing)(potion(w, p)((_, k) => !k.instant && k.hp > 0)).flatten
      def blue                              = Option.when(!manaing)(potion(w, p)((_, k) => !k.instant && k.mp > 0)).flatten
      def sun                               = named(BotParams.sunPotion)
      val urgent = Option.when(hpPct(p) < t.UrgentHpPct)(named(BotParams.urgentPotion).orElse(sun).orElse(red)).flatten
      def sunny  = Option.when(hpPct(p) < t.SunHpPct || mpPct(p) < t.SunMpPct)(sun).flatten
      def forHp  = Option.when(p.hp * Percent.Whole < p.maxHp * hpLine)(red).flatten
      def forMp  = Option.when(p.mp * Percent.Whole < p.stats.maxMp * mpLine)(blue).flatten
      urgent.orElse(sunny).orElse(forHp).orElse(forMp).foreach { uid =>
        if PlayerOps.useItem(w, p, uid).isRight then mind.lastPotion = w.now
      }

  // ---------------- 出招 ----------------

  /** 这一下做成了什么：出了手、走了一步（或喝药等占着手），还是没动（等冷却、走不过去；有目标时看门狗按它判发呆） */
  private enum Step:
    case Acted
    case Struck
    case Waited(why: String)

  /**
   * 有目标没目标都走这里：按这一列的出招先后从头试，第一招放出去就停（道士有目标时上一招是辅助就跳过辅助，#1604）；
   * 都没放成：有目标兜底 fallback，没目标 idle。
   */
  private def fight(w: World, p: Player, mind: BotMind, squad: Squad, focus: Option[Actor], mates: Vector[Player])(using t: BotTactics): Step =
    val alternates = p.job == Job.Taoist
    val skipSupport = alternates && mind.owesAttack && focus.isDefined
    t.moves(p.job).find(m => !(m.support && skipSupport) && perform(w, p, m, focus, mates)) match
      case Some(m) =>
        if alternates then mind.owesAttack = m.support
        Step.Struck
      case None =>
        focus match
          case None =>
            idle(w, p, squad, mates)
            Step.Acted
          case Some(tg) =>
            val step = fallback(w, p, tg)
            if alternates && step == Step.Struck then mind.owesAttack = false
            step

  /** 放一招：条件对、放出去了返回 true（各招的条件见 BotMove 的注释） */
  private def perform(w: World, p: Player, m: BotMove, focus: Option[Actor], mates: Vector[Player])(using t: BotTactics): Boolean =
    def inRange(a: Actor) = a.cell.chebyshev(p.cell) <= SpellRules.CastRange
    def have(slot: MonsterName) = w.roster.summoned(p).count(_ == slot)
    def atFoe(ok: Actor => Boolean)(act: Actor => Boolean) = focus.exists(tg => ok(tg) && act(tg))
    m match
      case BotMove.FireSword =>
        atFoe(tg => canStrike(w, p, tg) && !p.fireReady && p.cell.chebyshev(tg.cell) == 1) { tg =>
          p.wideHitOn = wideFoes(w, p, tg) >= t.WideHitFoes
          cast(w, p, Skill.FireSword, None) && { swing(w, p, tg); true }
        }
      case BotMove.Strike =>
        atFoe(canStrike(w, p, _)) { tg => strike(w, p, tg); true }
      // 冲撞：面前那格要空着、或站着比自己等级低的敌人（墙、同伙挡着就一步都冲不出去，白放还自己撞墙挨一下，#1527）
      case BotMove.Rush =>
        atFoe { tg =>
          val d = p.cell.chebyshev(tg.cell)
          d >= t.RushMinDist && d <= t.RushMaxDist && inLine(p.cell, tg.cell) && rushOpen(w, p, p.cell.step(p.cell.dirTo(tg.cell)))
        }(tg => cast(w, p, Skill.Rush, Some(tg)))
      case BotMove.MagicShield => !p.statuses.has(StatusKind.Shield) && cast(w, p, Skill.MagicShield, None)
      case BotMove.IceStorm    => atFoe(inRange)(tg => cast(w, p, Skill.IceStorm, Some(tg)))
      // 宝宝死了补召（召满骷髅/48 级起白虎和神兽各 SpellRules.SummonsEach 只，用户 11-29 17:35 #1441；开局就带满，#1562）
      case BotMove.SummonSkeleton => have(SpellRules.SkeletonPet) < SpellRules.SummonsEach && cast(w, p, Skill.SummonSkeleton, None)
      case BotMove.SummonShinsu   => have(SpellRules.ShinsuPet) < SpellRules.SummonsEach && cast(w, p, Skill.SummonShinsu, None)
      // 加血：没满血、也没在治愈回血的（用户 12-02 #1562），先加最残的
      case BotMove.Healing =>
        mates.filter(a => inRange(a) && a.mending.isEmpty && a.hp < a.maxHp).minByOption(a => a.hp.toDouble / a.maxHp)
          .exists(a => cast(w, p, Skill.Healing, Some(a)))
      case BotMove.HolyArmor  => mates.find(a => inRange(a) && !a.statuses.has(StatusKind.ArmorUp)).exists(a => cast(w, p, Skill.HolyArmor, Some(a)))
      case BotMove.SoulShield => mates.find(a => inRange(a) && !a.statuses.has(StatusKind.MagicArmorUp)).exists(a => cast(w, p, Skill.SoulShield, Some(a)))
      case BotMove.Poisoning  => atFoe(tg => inRange(tg) && Amulets.canAddPoison(w, p, tg))(tg => cast(w, p, Skill.Poisoning, Some(tg)))
      case BotMove.SoulFireBall => atFoe(inRange)(tg => cast(w, p, Skill.SoulFireBall, Some(tg)))

  /** 招式靠哪个攻击魔法远程打人（法师道士兜底时看还有没有蓝放它们） */
  private def shot(m: BotMove): Option[Skill] = m match
    case BotMove.IceStorm     => Some(Skill.IceStorm)
    case BotMove.SoulFireBall => Some(Skill.SoulFireBall)
    case _                    => None

  /**
   * 兜底（所有风格都有）：够得着砍、够不着走过去。
   *  - 战士：砍得到就砍，砍不到沿近身的路走过去；
   *  - 法师道士：超出施法距离走过去，否则 closeIn。
   */
  private def fallback(w: World, p: Player, tg: Actor)(using t: BotTactics): Step = p.job match
    case Job.Warrior =>
      if canStrike(w, p, tg) then
        strike(w, p, tg)
        Step.Struck
      else
        val path = MeleeReach.path(reachOf(p), walkable(w, p), w.terrain.walkable, p.cell, tg.cell, t.PathNodes)
        walked(follow(w, p, path, tg.cell))
    case Job.Wizard | Job.Taoist =>
      if p.cell.chebyshev(tg.cell) > SpellRules.CastRange then walked(approach(w, p, tg.cell)) else closeIn(w, p, tg)

  private def walked(moved: Boolean): Step = if moved then Step.Acted else Step.Waited("路被挡住或找不到路")

  /** 烈火、攻杀蓄好了这一刀只打正前方一格（Combat.swing 先挑它们，不出刺杀），要贴身才砍得到 */
  private def reachOf(p: Player): Reach =
    if p.fireReady || p.powerHitReady then Reach.Adjacent else Reach.of(p.longHitOn, p.knows(Skill.LongHit))

  /** 站在这儿就砍得到 t */
  private def canStrike(w: World, p: Player, t: Actor): Boolean = MeleeReach.canStrike(reachOf(p), p.cell, t.cell, w.terrain.walkable)

  /** 战士砍一刀：身边敌人够数就开半月 */
  private def strike(w: World, p: Player, tg: Actor)(using t: BotTactics): Unit =
    p.wideHitOn = wideFoes(w, p, tg) >= t.WideHitFoes
    swing(w, p, tg)

  /** 贴身砍一刀（法师道士没蓝时也这样还手） */
  private def swing(w: World, p: Player, t: Actor): Unit = Combat.attack(w, p, p.cell.dirTo(t.cell)): Unit

  /**
   * 法师道士在施法距离内、这一下没放出招：贴身就砍；列表里的攻击魔法都没蓝放了（或列表里没有）就走上去砍（用户 12-02 #1562）。
   * 有蓝只是冷却、施法间隔没到（#1525 起放完魔法 0.6 秒就能走、0.8 秒才能再放）就站着等下一招。
   */
  private def closeIn(w: World, p: Player, tg: Actor)(using t: BotTactics): Step =
    val ready = w.now >= p.busyUntil && w.now >= p.spellUntil
    if ready && p.cell.chebyshev(tg.cell) <= 1 then
      swing(w, p, tg)
      Step.Struck
    else if ready && outOfMana(w, p) then walked(approach(w, p, tg.cell))
    else Step.Waited("在施法距离内等着放招")

  /** 这一列出招里的攻击魔法（冰咆哮、火符）一个都放不了：没学、没蓝，或列表里没有 */
  private def outOfMana(w: World, p: Player)(using t: BotTactics): Boolean =
    t.moves(p.job).flatMap(shot).forall { s =>
      p.skills.find(_.id == s.id).flatMap(l => w.catalog.skill(s.id).map(SkillCost.mana(_, l.level))).forall(p.mp < _)
    }

  /**
   * 看门狗（#1707，用户担心人机发呆罚站）：有目标、StallMs 内没走动没出手，就报一条「人机发呆」（服务端日志）并强行走向目标；
   * 报过后重新计时（一直发呆就每 StallMs 报一次）。没目标、或这一下做了事就重新计时。
   */
  private def watchdog(w: World, p: Player, mind: BotMind, squad: Squad, focus: Option[Actor], step: Step)(using t: BotTactics): Unit =
    (focus, step) match
      case (Some(tg), Step.Waited(why)) =>
        if w.now - mind.lastActive >= t.StallMs then
          w.out.chronicle(Chronicle.BotStalled(p.charName, squad.rank, p.cell, tg.cell, s"$why，${w.now - mind.lastActive} 毫秒没走动没出手"))
          approach(w, p, tg.cell): Unit
          mind.lastActive = w.now
      case _ => mind.lastActive = w.now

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

  /** 冲撞面前这格冲得过去：空地，或站着推得动的（不钉在原地、比自己等级低的敌人） */
  private def rushOpen(w: World, p: Player, front: Cell): Boolean =
    w.grid.canEnter(front) || w.occupants(front).exists(a => valid(w, p, a) && !Shove.anchored(w, a) && levelOf(a) < p.level)

  /** 朝 t 砍一刀半月砍得到的敌人（玩家和玩家的宝宝）：和半月实际砍到的格子一致（#1586） */
  private def wideFoes(w: World, p: Player, t: Actor): Int =
    Combat.wideReach(w, p, p.cell.dirTo(t.cell)).count(a => valid(w, p, a))

  private def inLine(a: Cell, b: Cell): Boolean =
    val dx = b.x - a.x
    val dy = b.y - a.y
    dx == 0 || dy == 0 || math.abs(dx) == math.abs(dy)

  private def walkable(w: World, p: Player)(c: Cell): Boolean = w.walkableFor(p)(c) && allowed(w, c)

  /** 走到 to 身边；迈出去了返回 true */
  private def approach(w: World, p: Player, to: Cell)(using t: BotTactics): Boolean =
    val path = Path.find(walkable(w, p), p.cell, to, t.PathNodes, adjacent = true)
    follow(w, p, path, to)

  /**
   * 沿路迈一下：前两步同向就跑两格、跑不了改走，否则走一格（和玩家点怪、挂机同一条 Stride，#1622）。
   * 走不了就转过去等一下。迈出去了返回 true。
   */
  private def follow(w: World, p: Player, path: Option[List[Dir]], to: Cell)(using t: BotTactics): Boolean =
    val moved = path.flatMap(Stride.along).exists(s => (s.run && w.grid.move(p, s.dir, run = true)) || w.grid.move(p, s.dir, run = false))
    if !moved then
      w.grid.face(p, p.cell.dirTo(to))
      p.busyUntil = w.now + t.StuckWaitMs
    moved

  /**
   * 没目标（优先级低于打人，#1593）：组里第一个人按这组的打法走，其他人跟着第一个人。
   *  - 守着（Hold）：回站点或刷出点，在 HomeLeash 格内偶尔走两步；
   *  - 巡逻（Patrol，#1626）：走向路线上的下一个点，到了 WaypointReach 格内就换下一个，一圈走完从头再来；跟着的人离第一个人超过 MarchKeepUp 就追上去。
   */
  private def idle(w: World, p: Player, squad: Squad, mates: Vector[Player])(using t: BotTactics): Unit =
    val rng: Rng = w.rngOf
    mates.headOption.filter(_.id != p.id) match
      case Some(lead) if p.cell.chebyshev(lead.cell) > t.Regroup => approach(w, p, lead.cell): Unit
      case Some(lead) =>
        squad.order match
          case BotOrder.Patrol(_, _) if p.cell.chebyshev(lead.cell) > t.MarchKeepUp => approach(w, p, lead.cell): Unit
          case _                                                                    => ()
      case None =>
        squad.order match
          case BotOrder.Patrol(loop, _) =>
            val next = loop(squad.leg % loop.size)
            if p.cell.chebyshev(next) <= t.WaypointReach then squad.leg = (squad.leg + 1) % loop.size
            else approach(w, p, next): Unit
          case BotOrder.Hold(home, _) =>
            if p.cell.chebyshev(home) > t.HomeLeash then approach(w, p, home): Unit
            else if rng.random(Percent.Whole) < t.WanderPct then
              val d    = Dir.fromCode(rng.random(Dir.values.length))
              val next = p.cell.step(d)
              if walkable(w, p)(next) && home.chebyshev(next) <= t.HomeLeash then w.grid.move(p, d, run = false): Unit
