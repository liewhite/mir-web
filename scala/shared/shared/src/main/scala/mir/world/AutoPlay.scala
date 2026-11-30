package mir.world

import mir.core.*
import mir.model.{CharSettings, Cover, PickupKind}
import mir.rules.{AutoRules, GearTiers, ItemKind, PotionTier, ScrollEffect, Skill, SpellRules, Upgrade}
import mir.terrain.{MeleeReach, Path, Reach}
import mir.world.skills.Amulets

/**
 * 玩家的自动功能，按角色设置（CharSettings）在服务端执行：自动喝药、按住攻击（打到死）、被打还手、自动打怪、自动随机、自动烈火、自动捡物，
 * 以及自动放的辅助技能（AutoCast：法师魔法盾，道士治愈、战甲、幽灵盾、召唤、隐身）。
 * 照 TS 版 game/controller.ts 移植。玩家亲手走动后 1 秒内不自动走动，免得和摇杆抢。
 */
object AutoPlay:
  import AutoRules.{CastRetryMs, HealBelowPercent, HealRetryMs, ReHideAfterMs}

  def run(w: World, p: Player): Unit =
    if !p.dead then
      autoPotion(w, p)
      fleeRandom(w, p)
      if w.now >= p.busyUntil then autoCast(w, p)
      if w.now >= p.busyUntil then
        p.intent match
          case Intent.Hunt(target, once)     => hunt(w, p, target, once)
          case Intent.Barrage(target, skill) => barrage(w, p, target, skill)
          case Intent.Fetch(item)            => fetch(w, p, item)
          case Intent.Idle                   => idle(w, p)

  private def free(w: World, p: Player): Boolean = w.now >= p.manualUntil

  private def hunt(w: World, p: Player, id: ActorId, once: Boolean): Unit =
    w.actor(id).filter(t => !t.dead && w.canAttack(p, t)) match
      case None => p.intent = Intent.Idle
      case Some(t) =>
        // 贴身，或开着刺杀时隔一格直线，就地出刀；都不是才走（#1264）
        val reach = Reach.of(p.longHitOn, p.knows(Skill.LongHit))
        if MeleeReach.canStrike(reach, p.cell, t.cell, w.terrain.walkable) then
          maybeFire(w, p)
          Combat.attack(w, p, p.cell.dirTo(t.cell))
          if once then p.intent = Intent.Idle
        else if free(w, p) then
          walk(w, p, t.cell, MeleeReach.path(reach, w.walkableFor(p), w.terrain.walkable, p.cell, t.cell, PathNodes))

  /**
   * 持续施法（#1308）：站着对目标接着放，目标死了、没了、超出施法范围就停；
   * 放不出来（没蓝、没符）也停，告诉玩家原因，并记下时刻让自动打怪这一阵先用普通攻击。
   */
  private def barrage(w: World, p: Player, id: ActorId, skill: Skill): Unit =
    w.actor(id).filter(t => !t.dead && w.canAttack(p, t) && p.cell.chebyshev(t.cell) <= SpellRules.CastRange) match
      case None => p.intent = Intent.Idle
      case Some(t) =>
        Combat.cast(w, p, skill.id, SpellTarget(t.cell, Some(t))) match
          case Outcome.Refused(why) =>
            p.intent = Intent.Idle
            p.autoCastTried(skill) = w.now
            w.out.refuse(p, s"持续施法停了：$why")
          case Outcome.Done | Outcome.Busy => ()

  /**
   * 亲手放了一个技能之后（PlayerOps 收到 Cast 时调）：开着持续施法、是攻击技能、对着能打的目标、没被拒，
   * 就转成对它持续施法（取代原来在打的）。别的技能（治愈、加防、施毒……）不打断正在进行的持续施法。
   */
  def castByHand(w: World, p: Player, skillId: SkillId, target: Option[Actor], o: Outcome): Unit =
    for
      skill <- Skill.of(skillId) if p.settings.sustainCast && AutoRules.Sustained(skill) && !o.isInstanceOf[Outcome.Refused]
      t     <- target if !t.dead && w.canAttack(p, t)
    do
      p.intent = Intent.Barrage(t.id, skill)
      p.barrageSkill = Some(skill)

  private def fetch(w: World, p: Player, id: GroundId): Unit =
    w.groundItem(id) match
      case None => p.intent = Intent.Idle
      case Some(g) if g.cell == p.cell =>
        // 同一格常叠着别的掉落，只捡勾了的种类（#1235）
        PlayerOps.pickUp(w, p, worth(w, p, _))
        p.intent = Intent.Idle
      case Some(g) if w.occupant(g.cell).exists(_.id != p.id) =>
        // 有人（怪）站上去了捡不了，先放下，别原地干等（nearestLoot 也跳过有人站着的格子，下一步就去干别的）
        p.intent = Intent.Idle
      case Some(g) =>
        // 捡东西路上被打，开着还手就先回头打它（#1337）
        takeHitter(w, p) match
          case Some(a) => p.intent = engage(barrageSpell(w, p))(a)
          case None    => if free(w, p) then walk(w, p, g.cell, Path.find(w.walkableFor(p), p.cell, g.cell, PathNodes, adjacent = false))

  /** 最近打过自己、开着被打还手、还活着、3 格内的敌人；看过就清掉，下次只认新挨的打。 */
  private def takeHitter(w: World, p: Player): Option[Actor] =
    val hitter = p.lastHitBy.flatMap(w.actor).filter(a => p.settings.autoFightBack && !a.dead && w.isEnemy(p, a) && p.cell.chebyshev(a.cell) <= 3)
    p.lastHitBy = None
    hitter

  /**
   * 闲着时挑下一件事：先还手；然后默认附近能打的怪都打完才捡东西（用户 11-26 #1337：「应该优先自动打怪」，
   * 原来先捡，两只怪一起来时杀完一只就丢下另一只去捡）；开着「自动打怪先捡东西」（#1354，留言板玩家要的，
   * 怪多的地方一直轮不到捡）就反过来，先把附近该捡的捡完再找下一只怪。被打还手总在最前（保命）。
   */
  private def idle(w: World, p: Player): Unit =
    if free(w, p) then
      val hitter = takeHitter(w, p)
      val spell  = barrageSpell(w, p)
      val loot   = () => Option.when(p.settings.autoPickup)(nearestLoot(w, p, 6)).flatten.map(g => Intent.Fetch(g.id))
      val prey   = () => Option.when(p.settings.autoHunt)(nearestPrey(w, p, spell)).flatten.map(engage(spell))
      val chores = if p.settings.pickupFirst then List(loot, prey) else List(prey, loot)
      p.intent = hitter.map(engage(spell)).orElse(chores.iterator.flatMap(_()).nextOption()).getOrElse(Intent.Idle)
      if p.intent == Intent.Idle then autoRandom(w, p)

  /**
   * 自动随机（#1350，用户 11-26：「周围没有怪物就自动使用随机卷轴飞走……直到有怪就停下来打，不然继续飞」）：
   * 开着自动打怪和自动随机、没怪可打也没东西可捡，且落地、上次出手、亲手走动之后都已静下 AutoRules.RandomQuietMs，
   * 就用一张随机传送卷（和双击一样走 PlayerOps.useItem）；只剩卷包就先拆一包。
   * 站在安全区里不飞（城里买东西时别把人飞走），但自己飞来刚好落进安全区的接着飞。
   * 飞不了（没卷、这张图不让随机）提示一次，RandomRetryMs 后再试。
   */
  private def autoRandom(w: World, p: Player): Unit =
    def quiet(t: Millis): Boolean = w.now - t >= AutoRules.RandomQuietMs
    val s = p.settings
    val ready = s.autoHunt && s.autoRandom && w.now >= p.autoFlyPausedUntil &&
      quiet(p.arrivedAt) && quiet(p.manualUntil) && p.revealedAt.forall(quiet) &&
      (!w.justice.inSafeZone(p) || p.autoFlewAt.contains(p.arrivedAt))
    if ready then
      randomScroll(w, p).toRight("包里没有随机传送卷").flatMap(PlayerOps.useItem(w, p, _)) match
        case Right(_) => p.autoFlewAt = Some(w.now)
        case Left(why) =>
          p.autoFlyPausedUntil = w.now + AutoRules.RandomRetryMs
          w.out.refuse(p, s"自动随机停了：$why（${AutoRules.RandomRetryMs / 1000} 秒后再试）")

  /**
   * 血少自动随机（用户 11-30 #1482：「挂机加一个选项，血量低于多少自动使用随机」）：喝完药血还低于设定的百分比就用一张随机传送卷飞走，
   * 不要求开着自动打怪；安全区里不飞。飞完隔 AutoRules.FleeGapMs 才会再飞（落地还在挨打就再飞）；
   * 飞不了（没卷）提示一次，RandomRetryMs 后再试。
   */
  private def fleeRandom(w: World, p: Player): Unit =
    val pct = p.settings.fleeHpPercent
    if pct > 0 && p.hp * 100 < p.stats.maxHp * pct && w.now >= p.fleeNextAt && !w.justice.inSafeZone(p) then
      randomScroll(w, p).toRight("包里没有随机传送卷").flatMap(PlayerOps.useItem(w, p, _)) match
        case Right(_) =>
          p.fleeNextAt = w.now + AutoRules.FleeGapMs
          p.intent = Intent.Idle
        case Left(why) =>
          p.fleeNextAt = w.now + AutoRules.RandomRetryMs
          w.out.refuse(p, s"血少自动随机没飞：$why（${AutoRules.RandomRetryMs / 1000} 秒后再试）")

  /** 身上（快捷栏、包裹）的随机传送卷；没有就取一包随机传送卷包（用它就是拆开） */
  private def randomScroll(w: World, p: Player): Option[ItemUid] =
    val flies = ItemKind.Scroll(ScrollEffect.Random)
    val carried = (p.belt.iterator ++ p.bag.iterator).flatten.flatMap(it => w.catalog.item(it.name).map(it.uid -> _)).toVector
    carried.collectFirst { case (uid, d) if ItemKind.of(d) == flies => uid }
      .orElse(carried.collectFirst { case (uid, d) if w.catalog.bundleContent(d).exists(ItemKind.of(_) == flies) => uid })

  /** 怎么打：有持续施法用的技能就站着放它，否则走过去普通攻击 */
  private def engage(spell: Option[Skill])(a: Actor): Intent =
    spell.fold(Intent.Hunt(a.id, once = false))(Intent.Barrage(a.id, _))

  /**
   * 自动打怪、还手用的攻击技能（#1308）：开着持续施法时，最近亲手持续放过的那个，没有就按 AutoRules.DefaultBarrage 取学会的；
   * 刚放不出来过（BarrageRetryMs 内）的跳过。
   */
  private def barrageSpell(w: World, p: Player): Option[Skill] =
    Option.when(p.settings.sustainCast)((p.barrageSkill.toList ++ AutoRules.DefaultBarrage).find { s =>
      p.knows(s) && p.autoCastTried.get(s).forall(w.now - _ >= AutoRules.BarrageRetryMs)
    }).flatten

  /** 自动打怪一次最多试几只怪的路（由近到远），免得周围怪多又都走不到时每一步算一堆路 */
  private val HuntTries = 3

  /**
   * 自动打怪（#1307）挑的怪：附近看得见的野怪（不是宝宝、没钻地或变石像），不归别人（别人正在打的不抢，队友的可以），
   * 打得着（用技能打时在施法范围内，普通攻击时走得到身边）；取最近的。
   */
  private def nearestPrey(w: World, p: Player, spell: Option[Skill]): Option[Monster] =
    val reach = Reach.of(p.longHitOn, p.knows(Skill.LongHit))
    def reachable(m: Monster): Boolean = spell match
      case Some(_) => p.cell.chebyshev(m.cell) <= SpellRules.CastRange
      case None =>
        MeleeReach.canStrike(reach, p.cell, m.cell, w.terrain.walkable) ||
          MeleeReach.path(reach, w.walkableFor(p), w.terrain.walkable, p.cell, m.cell, PathNodes).isDefined
    w.monsters.iterator
      .filter(m => !m.dead && m.master.isEmpty && m.cover == Cover.Open && w.isEnemy(p, m) && p.cell.chebyshev(m.cell) <= AutoRules.HuntRadius)
      .filter(m => w.vitals.claimant(m).forall(o => w.allied(p, o)))
      .toVector.sortBy(m => p.cell.chebyshev(m.cell)).iterator.take(HuntTries)
      .find(reachable)

  private val PathNodes = 3000

  /** 沿算好的路朝 target 走一步；走不了就转过去等一下。 */
  private def walk(w: World, p: Player, target: Cell, path: Option[List[Dir]]): Unit =
    val moved = path.flatMap(_.headOption).exists(w.grid.move(p, _, run = false))
    if !moved then
      w.grid.face(p, p.cell.dirTo(target))
      p.busyUntil = w.now + 200

  private def maybeFire(w: World, p: Player): Unit =
    val id = Skill.FireSword.id
    if p.settings.autoFireSword && !p.fireReady && p.skill(id).isDefined && !p.cooldown.get(id).exists(_ > w.now) then
      Combat.cast(w, p, id, SpellTarget(p.cell, None)) match
        case _ => ()

  /** 附近最近的、设置里勾了这一类、包裹放得下、不在别人保护期内的地上物品（#1178、#1158）。 */
  private def nearestLoot(w: World, p: Player, radius: Int): Option[GroundItem] =
    w.groundItems.filter { g =>
      // 有别人站着的格子捡不了
      worth(w, p, g.loot) && PlayerOps.mayPick(w, p, g) && p.cell.chebyshev(g.cell) <= radius && w.occupant(g.cell).forall(_.id == p.id)
    }.minByOption(g => p.cell.chebyshev(g.cell))

  /**
   * 自动捡物要不要这件：设置里勾了这一类，且包裹放得下。装备还要过档位门槛（#1301），
   * 设了档位时还跳过别的职业的装备（GearTiers.picks，用户 11-26 定）；
   * 但比身上同部位那件强的（地上名字粉紫的那些，Upgrade.gain）不管什么档都捡（用户 11-25 定）。
   */
  private def worth(w: World, p: Player, loot: Loot): Boolean =
    val s = p.settings
    loot match
      case Loot.Coins(_) => s.pickupKinds(PickupKind.Gold)
      case Loot.Item(it) =>
        w.catalog.item(it.name).exists { d =>
          val kind = ItemKind.pickupKind(d)
          def upgrade = Upgrade.gain(Upgrade.Wearer(p.job, p.sex, p.worn.toMap), d, it.bonus, w.catalog.item).isDefined
          s.pickupKinds(kind) && (kind != PickupKind.Equip || GearTiers.picks(d, s.pickupTier, p.job) || upgrade) && PlayerOps.fits(p, d).isRight
        }

  /**
   * 一个自动技能：哪个设置开关管它、放不出来隔多久再试、现在要不要放、放给谁（aim 返回 None 就是不用放）。
   * 技能照常走 Combat.cast：耗蓝、护身符、施法间隔和手动放一样；没学会就跳过。
   */
  private final case class AutoCast(skill: Skill, on: CharSettings => Boolean, retryMs: Int)(val aim: (World, Player) => Option[SpellTarget])

  private def onSelf(p: Player): SpellTarget = SpellTarget(p.cell, None)

  /** 自己身上没有这个状态就给自己放 */
  private def keepUp(kind: StatusKind)(w: World, p: Player): Option[SpellTarget] =
    Option.when(!p.statuses.has(kind))(onSelf(p))

  /** 自动技能，按先后：保命的治愈最先，隐身最后（放别的技能会现身）。每次只放一个。 */
  private val autoCasts: List[AutoCast] = List(
    AutoCast(Skill.Healing, _.autoHeal, HealRetryMs)(woundedFriend),
    AutoCast(Skill.MagicShield, _.autoMagicShield, CastRetryMs)(keepUp(StatusKind.Shield)),
    AutoCast(Skill.HolyArmor, _.autoHolyArmor, CastRetryMs)(keepUp(StatusKind.ArmorUp)),
    AutoCast(Skill.SoulShield, _.autoSoulShield, CastRetryMs)(keepUp(StatusKind.MagicArmorUp)),
    AutoCast(Skill.Poisoning, _.autoPoison, AutoRules.PoisonRetryMs)(unpoisonedFoe),
    AutoCast(Skill.SummonSkeleton, _.autoSummonSkeleton, CastRetryMs)(shortOf(SpellRules.SkeletonPet)),
    AutoCast(Skill.SummonShinsu, _.autoSummonShinsu, CastRetryMs)(shortOf(SpellRules.ShinsuPet)),
    AutoCast(Skill.Invisible, _.autoInvisible, CastRetryMs)(hideAgain)
  )

  private def autoCast(w: World, p: Player): Unit =
    autoCasts.iterator
      .filter(a => a.on(p.settings) && p.knows(a.skill) && p.autoCastTried.get(a.skill).forall(w.now - _ >= a.retryMs))
      .flatMap(a => a.aim(w, p).map(a.skill -> _))
      .nextOption()
      .foreach { (skill, target) =>
        p.autoCastTried(skill) = w.now
        Combat.cast(w, p, skill.id, target): Unit
      }

  /**
   * 自动治愈术的对象：施法范围内自己这边的（自己、队友、自己和队友的宝宝）里，
   * 血加上还没回完的治疗量仍低于 HealBelowPercent 的，取最缺血的（按比例）。
   * 没开「治疗宝宝」（#1367/#1370，默认关）就只看玩家（自己和队友），宝宝缺血不管。
   */
  private def woundedFriend(w: World, p: Player): Option[SpellTarget] =
    def ratio(a: Actor): Double = (a.hp + a.mending.fold(0)(_.left)).toDouble / math.max(1, a.maxHp)
    def wanted(a: Actor): Boolean = a match
      case _: Player  => true
      case _: Monster => p.settings.autoHealPets
      case _          => false
    w.actorsNow
      .filter(a => !a.dead && wanted(a) && w.allied(p, a) && p.cell.chebyshev(a.cell) <= SpellRules.CastRange)
      .filter(a => ratio(a) * 100 < HealBelowPercent)
      .minByOption(ratio)
      .map(a => SpellTarget(a.cell, Some(a)))

  /**
   * 自动施毒（#1308）：正在打的目标（近身打或持续施法）在施法范围内，身上带的药粉里有它还没中的毒就放；
   * 下哪种由施毒术自己挑（缺哪个补哪个，Amulets.powderFor）。
   */
  private def unpoisonedFoe(w: World, p: Player): Option[SpellTarget] =
    p.intent.foe.flatMap(w.actor)
      .filter(t => !t.dead && w.canAttack(p, t) && p.cell.chebyshev(t.cell) <= SpellRules.CastRange && Amulets.canAddPoison(w, p, t))
      .map(t => SpellTarget(t.cell, Some(t)))

  /** 自动召唤：这种宝宝不满 SpellRules.SummonsEach 只（变了身的大神兽也算神兽） */
  private def shortOf(pet: MonsterName)(w: World, p: Player): Option[SpellTarget] =
    val have = p.pets.flatMap(w.actor).count {
      case m: Monster => SpellRules.summonedAs(m.defn.name).contains(pet)
      case _          => false
    }
    Option.when(have < SpellRules.SummonsEach)(onSelf(p))

  /** 自动隐身：没隐身、不在安全区（不白费护身符）、没在追着怪打、上次出手已过 ReHideAfterMs */
  private def hideAgain(w: World, p: Player): Option[SpellTarget] =
    Option.when(
      !p.statuses.has(StatusKind.Invisible) && !w.justice.inSafeZone(p) && p.intent == Intent.Idle && p.revealedAt.forall(w.now - _ >= ReHideAfterMs)
    )(onSelf(p))

  /**
   * 血蓝低于设定的百分比自动喝药（#1482 分档）：血低于救急线先喝一口回的救急药（太阳水类），
   * 喝完还低于红药线再喝普通红药；红药档只喝普通药。蓝不分档：普通蓝药优先，没有才用救急药。
   * 普通药每 AutoRules.PotionGapMs 最多一次，救急药另计（RescueGapMs）。
   */
  private def autoPotion(w: World, p: Player): Unit =
    val s = p.settings
    def low(cur: Int, max: Int, pct: Int): Boolean = pct > 0 && cur * 100 < max * pct
    def carried: Vector[(ItemUid, ItemKind.Potion)] =
      (p.belt.iterator ++ p.bag.iterator).flatten.flatMap { it =>
        w.catalog.item(it.name).map(ItemKind.of).collect { case k: ItemKind.Potion => it.uid -> k }
      }.toVector
    def drink(uid: Option[ItemUid]): Boolean = uid.exists(PlayerOps.useItem(w, p, _).isRight)
    if w.now - p.lastRescue >= AutoRules.RescueGapMs && low(p.hp, p.stats.maxHp, s.rescueHpPercent) then
      if drink(AutoRules.pickPotion(carried, PotionTier.Rescue, _.hp)) then p.lastRescue = w.now
    if w.now - p.lastPotion >= AutoRules.PotionGapMs then
      val hp = Option.when(low(p.hp, p.stats.maxHp, s.autoHpPercent))(AutoRules.pickPotion(carried, PotionTier.Regular, _.hp)).flatten
      val mp = Option.when(low(p.mp, p.stats.maxMp, s.autoMpPercent)) {
        val have = carried
        AutoRules.pickPotion(have, PotionTier.Regular, _.mp).orElse(AutoRules.pickPotion(have, PotionTier.Rescue, _.mp))
      }.flatten
      if List(hp, mp).count(u => drink(u)) > 0 then p.lastPotion = w.now
