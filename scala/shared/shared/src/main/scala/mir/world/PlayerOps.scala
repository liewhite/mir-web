package mir.world

import mir.core.*
import mir.data.{ItemDef, ItemKind, MerchantService, ScrollEffect}
import mir.model.*
import mir.protocol.{GameCmd, InspectView, ServerMsg, ChatKind, ShelfOp, StorageAccess, Tone}
import mir.tuning.{SocialParams, Tuning, UpgradeStat, WorldParams}
import mir.rules.{GuildRules, Purse}
import mir.rules.{Barter, Drugs, Charges, ManorRules, RandomMove, Durability, ItemSounds, Pace, PocketStorage, Pricing, Purchase, RandomUpgrade, Repair, Rng, Shelves, SpellRules, TrialRules, Forge, BlessOil, Wear, DressSwap, Barber, HireRules, BountyRules, ExchangeRules}
import mir.model.{Skill, SkillAim}

/**
 * 玩家指令的执行：移动、攻击、施法、物品、NPC 买卖存取、设置、说话。
 * 一切都按服务端的状态判定：没有的物品、不够的金币、够不着的 NPC 都拒绝，回 Refused 说明原因。
 */
object PlayerOps:
  import World.Slack

  def handle(w: World, p: Player, cmd: GameCmd): Unit = cmd match
    case GameCmd.Walk(from, dir) => step(w, p, from, dir, run = false)
    case GameCmd.Run(from, dir)  => step(w, p, from, dir, run = true)
    case GameCmd.Turn(dir)       => if !p.dead then w.grid.face(p, dir)
    // 打到死、持续施法、挂机都由客户端接着发指令（#1483），这里只执行一次、记下在打谁
    case GameCmd.Attack(dir, target) =>
      val o = Combat.attack(w, p, dir, Slack)
      engage(w, p, target, o, EngageReach.Melee)
      report(w, p, o)
    case GameCmd.Cast(skill, target, cell, quiet) =>
      val tgt = SpellTarget(cell, target.flatMap(w.actor))
      val o   = Combat.cast(w, p, skill, tgt, Slack)
      if Skill.of(skill).exists(_.aim == SkillAim.Enemy) then engage(w, p, target, o, EngageReach.Spell)
      if !quiet then report(w, p, o)
    case GameCmd.SetSword(art, on) => Combat.setSword(w, p, art, on)
    case GameCmd.SetPetMode(mode)  => setPetMode(w, p, mode)
    case GameCmd.CycleAttackMode   => cycleAttackMode(w, p)
    case GameCmd.TalkTo(npc) =>
      npcFor(w, p, npc, _ => true).fold(w.out.refuse(p, _), n => w.out.tell(p, ServerMsg.NpcOpened(n.id, n.ref)))
    case GameCmd.PickUp =>
      if !p.dead then pickUp(w, p): Unit
    case GameCmd.PickUpOnly(items) =>
      if !p.dead then pickUp(w, p, g => items(g.id)): Unit
    case GameCmd.Revive =>
      if p.dead then w.vitals.revivePlayer(p) else w.out.refuse(p, "你还活着")
    case GameCmd.Teleport(dest) =>
      // 传送菜单：任意地方直接传到目的地（用户 #1139 定，不要钱、不看地图禁传标记）；目的地查现在生效的传送菜单表（#1532）
      mir.tuning.Tuning.current.teleports(dest) match
        case None              => w.out.refuse(p, "没有这个目的地")
        case Some(_) if p.dead => w.out.refuse(p, "你已经死了")
        case Some(t)           => w.roster.transfer(p, Place(t.map, t.at))
    case GameCmd.PositionMove(to) => result(w, p, positionMove(w, p, to))
    case GameCmd.Probe(name)      => result(w, p, probe(w, p, name))
    case GameCmd.UseItem(uid, quiet)    => if quiet then useItem(w, p, uid): Unit else result(w, p, useItem(w, p, uid))
    case GameCmd.Equip(uid, slot)       => result(w, p, equip(w, p, uid, slot))
    case GameCmd.Unequip(slot)          => result(w, p, unequip(w, p, slot, None))
    case GameCmd.MoveItem(uid, to)      => result(w, p, moveItem(w, p, uid, to))
    case GameCmd.DropItem(uid)          => result(w, p, dropItem(w, p, uid))
    case GameCmd.QuickSell(uid, n)      => result(w, p, quickSell(w, p, uid, n))
    case GameCmd.Buy(npc, item, n)      => result(w, p, buy(w, p, npc, item, n))
    case GameCmd.Sell(npc, uid, n)      => result(w, p, sell(w, p, npc, uid, n))
    case GameCmd.Deposit(at, uid, n, shelf) => result(w, p, deposit(w, p, at, uid, n, shelf))
    case GameCmd.Withdraw(at, uid, n)   => result(w, p, withdraw(w, p, at, uid, n))
    case GameCmd.Shelve(op)             => result(w, p, shelve(w, p, op))
    case GameCmd.Forge(npc, item, stat, jewels, gold, chance, back) => result(w, p, forge(w, p, npc, item, stat, (jewels, gold, chance, back)))
    case GameCmd.Repair(npc, uid, kind) => result(w, p, repair(w, p, npc, uid, kind))
    case GameCmd.SwapDress(npc, uid, gold) => result(w, p, swapDress(w, p, npc, uid, Gold(gold)))
    case GameCmd.ChangeHair(npc, style, gold) => result(w, p, changeHair(w, p, npc, style, Gold(gold)))
    case GameCmd.EnterTrial(npc, tier, foe, jewels) => result(w, p, enterTrial(w, p, npc, tier, foe, jewels))
    case GameCmd.EnterManor(npc)                    => result(w, p, enterManor(w, p, npc))
    case GameCmd.Barter(npc, give, get)             => result(w, p, barter(w, p, npc, give, get))
    case GameCmd.Hire(npc, tier, job, minutes, gold) => result(w, p, hire(w, p, npc, tier, job, minutes, gold))
    case GameCmd.Bounty(npc, target, tier, job, count, gold) => result(w, p, bounty(w, p, npc, target, tier, job, count, gold.toLong))
    case GameCmd.ViewBounties(npc)                  => result(w, p, viewBounties(w, p, npc))
    case GameCmd.ExchangeOpen(npc)                  => exchanging(w, p, npc)(_ => ok)
    case GameCmd.ExchangeList(npc, uid, n, price)   => exchanging(w, p, npc)(consign(w, _, uid, n, price))
    case GameCmd.ExchangeBuy(npc, lot, price)       => exchanging(w, p, npc)(buyLot(w, _, lot, price))
    case GameCmd.ExchangeWithdraw(npc, lot)         => exchanging(w, p, npc)(withdrawLot(w, _, lot))
    case GameCmd.FoundGuild(npc, name)              => result(w, p, foundGuild(w, p, npc, name))
    case GameCmd.DeclareWar(npc, guild)             => result(w, p, declareWar(w, p, npc, guild))
    case GameCmd.DealTry(partner)       => w.trades.request(p, partner)
    case GameCmd.DealPut(uid, n)        => w.trades.put(p, uid, n)
    case GameCmd.DealTake(uid)          => w.trades.take(p, uid)
    case GameCmd.DealGold(amount)       => w.trades.gold(p, amount)
    case GameCmd.DealConfirm            => w.trades.confirm(p)
    case GameCmd.DealCancel             => w.trades.cancel(p)
    case GameCmd.PokerSit(npc, stake, buyIn) => result(w, p, npcFor(w, p, npc, _ == MerchantService.Poker).flatMap(n => w.casino.sit(p, n, stake, buyIn)))
    case GameCmd.PokerTopUp(amount)     => result(w, p, w.casino.topUp(p, amount))
    case GameCmd.PokerAct(hand, move)   => result(w, p, w.casino.act(p, hand, move))
    case GameCmd.PokerLeave             => result(w, p, w.casino.leave(p))
    case GameCmd.SetSkillKey(skill, key) => result(w, p, setSkillKey(p, skill, key))
    case GameCmd.UpdateSettings(s) =>
      def pct(v: Int) = v.max(0).min(100)
      p.settings = s.copy(autoHpPercent = pct(s.autoHpPercent), rescueHpPercent = pct(s.rescueHpPercent), fleeHpPercent = pct(s.fleeHpPercent), autoMpPercent = pct(s.autoMpPercent))
    case GameCmd.Say(text) => say(w, p, text)
    case GameCmd.Inspect(target) =>
      inspect(w, p, target).fold(w.out.refuse(p, _), v => w.out.tell(p, ServerMsg.Inspected(v)))

  /**
   * 宝宝模式（#1386，ObjPlay.pas CmdChangeSalveStatus：绿字提示「宝宝模式：休息/进攻」）。
   * 原版没宝宝时不理会；这里照样切，免得宝宝在休息时死了、界面上的「休息」切不回来。
   */
  private def setPetMode(w: World, p: Player, mode: PetMode): Unit =
    if p.petMode != mode then
      p.petMode = mode
      w.out.notice(p, s"宝宝模式：${mode.label}", Tone.Good)

  /** 攻击模式换下一档（#1438，ObjPlay.pas CmdChangeAttackMode：绿字提示「[攻击模式: 全体攻击]」）。 */
  private def cycleAttackMode(w: World, p: Player): Unit =
    p.attackMode = p.attackMode.next
    w.out.notice(p, s"[攻击模式: ${p.attackMode.label}]", Tone.Good)

  /**
   * 出手了（没被拒）、对着够得着的能打的目标：记下在打它（Player.engaged）。
   * target 是客户端报的，要看够不够得着（#1484 审查：否则朝空处挥一刀、报个远处的玩家，就能让自己的宝宝去打他、
   * 对方的宝宝来打自己，而自己没动手不变灰）。
   */
  private def engage(w: World, p: Player, target: Option[ActorId], o: Outcome, reach: Int): Unit =
    if o == Outcome.Done then
      target.flatMap(w.actor).filter(t => p.cell.chebyshev(t.cell) <= reach && w.canAttack(p, t))
        .foreach(t => p.engaged = Some(Engaged(t.id, w.now)))

  /** 记「在打谁」时目标最远几格：近身（刺杀隔一格）、技能射程，各多给 1 格（客户端看到的位置可能落后一步） */
  private object EngageReach:
    def Melee: Int = Tuning.current.world(WorldParams.engageMeleeReach)
    def Spell: Int = SpellRules.CastRange + 1

  private def report(w: World, p: Player, o: Outcome): Unit = o match
    case Outcome.Refused(why, kind) => w.out.refuse(p, why, kind)
    case Outcome.Done | Outcome.Busy => ()

  /** 物品、NPC 操作：Left 是不行的原因。 */
  private type Result = Either[String, Unit]
  private val ok: Result = Right(())

  private def result(w: World, p: Player, r: Result): Unit = r.left.foreach(w.out.refuse(p, _))

  /**
   * 传送戒指定点传送（#1975，规则见 mir.rules.PositionMove）：戴着、图许可、冷却好了、点的格附近有能落脚的，才传。
   * 原版 CmdUserMoveXY：先 SendRefMsg(RM_SPACEMOVE_FIRE)（旁人看到原地散开的特效 + 瞬移声），再 SpaceMove 到那格（落地特效）。
   */
  private def positionMove(w: World, p: Player, to: Cell): Result =
    import mir.rules.PositionMove
    import mir.protocol.Anchor
    for
      _    <- Either.cond(!p.dead, (), "你已经死了")
      _    <- Either.cond(PositionMove.wears(p.worn.values, w.catalog.item), (), "要戴着能定点传送的装备")
      _    <- RandomMove.positionMoveRefusal(w.mapDef).toLeft(())
      _    <- PositionMove.waitRefusal(p.positionMovedAt, w.now).toLeft(())
      cell <- w.freeCellNear(to, PositionMove.snapCells).toRight("那里站不了人，换个地方")
    yield
      p.positionMovedAt = Some(w.now)
      // 原版 SM_SPACEMOVE_HIDE：TScrollHideEffect(250, 10) + s_spacemove_out；落地 SM_SPACEMOVE_SHOW：TCharEffect(260, 10) + s_spacemove_in（transfer 已放）
      w.out.effect("magic", 250, 10, 60, Anchor.OnCell(p.cell))
      w.out.sound(p.cell, Sounds.spaceOut)
      w.roster.transfer(p, Place(w.mapId, cell))
      w.out.effect("magic", 260, 10, 60, Anchor.OnActor(p.id))

  /**
   * 探测项链查人（#2092，规则见 mir.rules.Probe，原版 CmdSearchHuman）：戴着、名字不空、冷却好了才查；
   * 查了就记冷却（不在线也算，同原版），在线回一条系统提示「XX 现在位于 图名 X:Y」，不在线红字提示。先查本图，再问别的图。
   */
  private def probe(w: World, p: Player, raw: String): Result =
    import mir.rules.Probe
    val name = raw.trim
    val ready =
      for
        _ <- Either.cond(Probe.wears(p.worn.values, w.catalog.item), (), Probe.NotWorn)
        _ <- Either.cond(name.nonEmpty, (), Probe.NoName)
        _ <- Probe.waitRefusal(p.probedAt, w.now).toLeft(())
      yield ()
    ready.flatMap { _ =>
      p.probedAt = Some(w.now)
      // 本图大小写完全一样的 → 全服（服务端各图，优先完全一样的）→ 本图不分大小写（测试、本机单人没有别的图）
      val seen = w.sighting(name).filter(_.name == name).orElse(w.whereabouts.locate(name)).orElse(w.sighting(name))
      seen.toRight(Probe.absent(name)).map(s => w.out.notice(p, Probe.found(s.name, s.map, s.cell), Tone.System))
    }

  // ---------------- 查看别人装备 ----------------

  /**
   * 查看另一个玩家身上的装备（#1263，照原版 ClientQueryUserState：对方要在身边视野里，CretInNearXY）：
   * 同图、视野内（World.ViewRange）、活着的别的玩家；只给穿戴中的，不给包裹。
   */
  private[world] def inspect(w: World, p: Player, target: ActorId): Either[String, InspectView] =
    for
      t <- w.player(target).filter(t => (t ne p) && p.cell.chebyshev(t.cell) <= World.ViewRange).toRight("看不到这个玩家")
      _ <- Either.cond(!t.dead, (), s"${t.charName}已经死了")
    yield InspectView(t.charName, t.sex, t.hair, t.standing, t.worn.toMap, t.guild)

  // ---------------- 移动 ----------------

  /** 原版做法：客户端带上起点格，对得上、走得通就回 MoveOk，否则回 MoveDenied 把他拉回服务端的位置。 */
  private def step(w: World, p: Player, from: Cell, dir: Dir, run: Boolean): Unit =
    val n     = if run then 2 else 1
    val clear = (1 to n).forall(k => w.walkableFor(p)(p.cell.step(dir, k)))
    if p.dead || from != p.cell || w.now + Slack < p.busyUntil || !clear then
      w.out.tell(p, ServerMsg.MoveDenied(p.cell, p.dir))
    else
      w.out.tell(p, ServerMsg.MoveOk)
      w.grid.move(p, dir, run): Unit

  // ---------------- 身上的物品 ----------------

  private def defOf(w: World, it: ItemInstance): Either[String, ItemDef] = w.catalog.item(it.name).toRight("数据表里没有这件物品")

  import Inventory.{at, put}

  private def carriedOrWhy(p: Player, uid: ItemUid): Either[String, (ItemPlace, ItemInstance)] =
    Inventory.carried(p, uid).toRight("包裹里没有这件物品")

  private def validPlace(place: ItemPlace): Boolean = place match
    case ItemPlace.Bag(i)  => i >= 0 && i < Capacity.bag
    case ItemPlace.Belt(i) => i >= 0 && i < Capacity.belt
    case ItemPlace.Worn(_) => true

  private def onBelt(k: ItemKind): Boolean = Inventory.beltable(k)

  /** 放到身上：同名可叠的并进已有的一叠，药品、卷轴优先放快捷栏空位；放不下返回 false。 */
  private[world] def addToBag(w: World, p: Player, it: ItemInstance): Boolean = Inventory.add(w.catalog, p, it)

  /** 再拿一件（或一叠）这种东西：只看格子，不限重量（用户 11-23 定）。 */
  private[world] def fits(p: Player, d: ItemDef): Result =
    Either.cond(Inventory.hasRoom(p, d), (), "包裹满了")

  /** 用掉一个（一叠只减一）。 */
  private def consumeOne(w: World, p: Player, uid: ItemUid): Unit =
    Inventory.take(p, uid, Some(1), () => w.newUid()): Unit

  /** 拿走 n 个（None = 整件）。 */
  private def takeOwned(w: World, p: Player, uid: ItemUid, n: Option[Int]): Either[String, ItemInstance] =
    Inventory.take(p, uid, n, () => w.newUid()).toRight("包裹里没有这件物品")

  /** 提示里的叫法：一叠写成「金创药(小量) ×5」。 */
  private def label(it: ItemInstance): String = if it.count > 1 then s"${it.name.value} ×${it.count}" else RandomUpgrade.shownName(it)

  /** p 现在捡不捡得起 g：怪掉的保护期内只有归属者和他的队友行（Ward，#1158）。 */
  def mayPick(w: World, p: Player, g: GroundItem): Boolean =
    g.ward.forall(_.admits(p.charName, w.company.mates(p.charName), w.now))

  /**
   * 捡起脚下的东西（金币直接加）；`take` 挑捡哪些，手动捡取全捡，客户端自动捡物只捡它点名的几件（PickUpOnly）。
   * 别人的保护期内的跳过，一件都没捡到时照原版提示。
   */
  def pickUp(w: World, p: Player, take: GroundItem => Boolean = _ => true): Boolean =
    val (here, warded) = w.groundItems.filter(g => g.cell == p.cell && take(g)).toVector.partition(mayPick(w, p, _))
    val got = here.count { g =>
      receive(w, p, g.loot) match
        case Left(why) =>
          w.out.notice(p, why, Tone.Bad)
          false
        case Right(()) =>
          w.removeGround(g.id)
          true
    }
    if got == 0 && warded.nonEmpty then w.out.notice(p, "在一定时间以内无法捡起此物品！", Tone.Bad)
    got > 0

  /**
   * 把一份东西收到身上（金币加钱，物品进包裹），带捡到的声音和提示；放不下返回原因、什么都不动。
   * 捡起地上的和怪掉的金币、药直接进身上（#1328）共用。
   */
  private[world] def receive(w: World, p: Player, loot: Loot): Either[String, Unit] = loot match
    case Loot.Coins(amount) =>
      Purse.add(p.gold, amount.value).map { g =>
        w.out.selfSound(p, Sounds.money)
        p.gold = g
        w.out.notice(p, s"捡到金币 ${amount.value}", Tone.Item)
      }
    case Loot.Item(it) =>
      for
        d <- defOf(w, it)
        _ <- fits(p, d)
      yield
        w.out.selfSound(p, ItemSounds.click(d))
        addToBag(w, p, it): Unit
        w.out.notice(p, s"捡到 ${label(it)}", Tone.Item)

  /**
   * 这张图许喝哪些药：真人照各图的规矩（试炼房只许蓝药、卧龙山庄不许一次回满的…）；人机不受它管，带了什么就喝什么，
   * 带不带只看人机档表（用户 12-07 #1707：喝不喝只看带没带，不要「带不带」「让不让喝」两个开关）。
   */
  private def drugRule(w: World, p: Player): mir.data.DrugRule = p match
    case _: Bot => mir.data.DrugRule.Any
    case _      => Drugs.at(w.mapDef)

  /** 双击物品：喝药、读书、用卷轴、穿装备、拆药包。 */
  def useItem(w: World, p: Player, uid: ItemUid): Result =
    for
      _          <- Either.cond(!p.dead, (), "你已经死了")
      (place, it) <- carriedOrWhy(p, uid)
      d          <- defOf(w, it)
      r          <- d.kind match
        case k: ItemKind.Potion if !drugRule(w, p).permits(k) => Left(drugRule(w, p).refusal)
        case ItemKind.Potion(hp, mp, instant) =>
          consumeOne(w, p, uid)
          ItemSounds.use(d).foreach(w.out.selfSound(p, _))
          if instant then
            val h = w.vitals.heal(p, hp, mp)
            if h > 0 then w.out.nearby(p.cell, ServerMsg.Heal(p.id, h))
          else
            // 普通药：攒进待回血池蓝池，按节拍慢慢回（Refill，#1728）
            w.vitals.drink(p, hp, mp)
          ok
        case ItemKind.Bundle(_, n) =>
          w.catalog.bundleContent(d) match
            case None => Left("这个包拆不开")
            case Some(one) =>
              // 拆出的几个并成一叠：身上已有这种药就并进去；没有就要一个空位（这包是最后一个时它腾出的格子也算）
              if it.count > 1 && !Inventory.hasRoom(p, one) then Left("包裹满了，拆包需要一个空位")
              else
                consumeOne(w, p, uid)
                w.newItem(one.name).foreach(x => addToBag(w, p, x.copy(count = n)))
                ok
        case ItemKind.Scroll(ScrollEffect.Town | ScrollEffect.Escape) =>
          consumeOne(w, p, uid)
          w.roster.transfer(p, CharacterData.start)
          ok
        case ItemKind.Scroll(ScrollEffect.Random) =>
          // 用不了时卷轴不消耗（EatUseItems 2）；哪些图不许见 RandomMove（试炼房 #1560、NORANDOMMOVE 与 #1481）
          RandomMove.scrollRefusal(w.mapDef).toLeft(()).flatMap(_ => w.randomSpot(using w.rngOf)).map { c =>
            consumeOne(w, p, uid)
            w.roster.transfer(p, Place(w.mapId, c))
          }
        case ItemKind.Scroll(ScrollEffect.Bless) => bless(w, p, uid)
        case ItemKind.Scroll(ScrollEffect.SuperBless) => blessSurely(w, p, uid)
        case ItemKind.Scroll(ScrollEffect.WeaponRepair(kind)) => oilWeapon(w, p, uid, kind)
        case ItemKind.Scroll(ScrollEffect.Other) => Left("这个暂时用不了")
        case ItemKind.Book(_, level) =>
          for
            skill <- w.catalog.skillNamed(d.name.value).toRight("没有这个技能")
            _     <- Either.cond(skill.job == p.job, (), "你的职业学不了这个技能")
            _     <- Either.cond(p.level >= level, (), s"需要 $level 级才能学")
            _     <- Either.cond(p.skill(skill.id).isEmpty, (), "已经学会了")
          yield
            consumeOne(w, p, uid)
            val key = Option.unless(Skill.isPassive(skill.id))((1 to 8).find(k => !p.skills.exists(_.key.contains(k)))).flatten
            p.skills += LearnedSkill(skill.id, 0, 0, key)
            w.vitals.recalc(p)
            w.out.notice(p, s"学会了 ${skill.name}", Tone.Good)
        case ItemKind.Equip(_, _) | ItemKind.Amulet(_) => equip(w, p, uid, None)
        case ItemKind.ExpOrb(exp) =>
          // 火龙珠（#1570）：双击得经验，用掉一颗
          consumeOne(w, p, uid)
          w.vitals.gainExp(p, Exp(exp))
          w.out.checkpoint(p)
          ok
        case ItemKind.Material(_) | ItemKind.Other(_) => Left("这个东西不能直接使用")
    yield r

  /** 用祝福油（#1320，规则见 BlessOil）：手上没武器不消耗；提示照原版。 */
  private def bless(w: World, p: Player, uid: ItemUid): Result =
    for
      wpn <- p.worn.get(EquipSlot.Weapon).toRight("手上没有武器：要给哪把加幸运就先拿在手上")
      wd  <- defOf(w, wpn)
    yield
      given Rng = w.rngOf
      consumeOne(w, p, uid)
      BlessOil(wpn, wd) match
        case BlessOil.Outcome.Blessed(better) =>
          p.worn(EquipSlot.Weapon) = better
          w.out.notice(p, s"武器被加幸运了...（${wpn.name.value} 幸运 ${luckLabel(better)}）", Tone.Good)
        case BlessOil.Outcome.Cursed(worse) =>
          p.worn(EquipSlot.Weapon) = worse
          w.out.notice(p, s"你的武器被诅咒了！（${wpn.name.value} 幸运 ${luckLabel(worse)}）", Tone.Bad)
        case BlessOil.Outcome.NoEffect =>
          w.out.notice(p, s"无效（${wpn.name.value} 幸运 ${luckLabel(wpn)}）", Tone.System)
      w.vitals.recalc(p)
      w.out.checkpoint(p)

  /** 用超级祝福油（#1515，规则见 BlessOil.surely）：手上没武器、幸运已满不消耗。 */
  private def blessSurely(w: World, p: Player, uid: ItemUid): Result =
    for
      wpn    <- p.worn.get(EquipSlot.Weapon).toRight("手上没有武器：要给哪把加幸运就先拿在手上")
      better <- BlessOil.surely(wpn).toRight(s"${wpn.name.value}的幸运已经 +${BlessOil.maxLuck}，加不上了")
    yield
      consumeOne(w, p, uid)
      p.worn(EquipSlot.Weapon) = better
      w.out.notice(p, s"武器被加幸运了...（${wpn.name.value} 幸运 ${luckLabel(better)}）", Tone.Good)
      w.vitals.recalc(p)
      w.out.checkpoint(p)

  /**
   * 用修复油、战神油修手上的武器（#1412，规则见 Repair.oiled）：没武器、持久已满不消耗；
   * 成功提示照原版「武器修复成功...」，后面带上现在的持久。持久 0 的武器修好后重算属性。
   */
  private def oilWeapon(w: World, p: Player, uid: ItemUid, kind: RepairKind): Result =
    for
      wpn   <- p.worn.get(EquipSlot.Weapon).toRight("手上没有武器：要修哪把就先拿在手上")
      fixed <- Repair.oiled(kind, wpn).toRight(s"${wpn.name.value}的持久是满的，不用修")
    yield
      consumeOne(w, p, uid)
      p.worn(EquipSlot.Weapon) = fixed
      w.vitals.recalc(p)
      w.out.notice(p, s"武器修复成功...（${wpn.name.value} 持久 ${Durability.shown(fixed.dura)}/${Durability.shown(fixed.duraMax)}）", Tone.Good)
      w.out.checkpoint(p)

  /** 武器上祝福来的幸运减诅咒，如「+3」「-1」 */
  private def luckLabel(wpn: ItemInstance): String =
    val b = BlessOil.blessing(wpn)
    val n = b.luck - b.curse
    if n > 0 then s"+$n" else s"$n"

  private def canWear(p: Player, d: ItemDef): Result =
    Wear.refusal(d, p.level, p.stats, p.sex).toLeft(())

  /** 穿戴；prefer 指定左右手镯/戒指位。换下来的放回原处。 */
  def equip(w: World, p: Player, uid: ItemUid, prefer: Option[EquipSlot]): Result =
    for
      _          <- Either.cond(!p.dead, (), "你已经死了")
      (place, it) <- carriedOrWhy(p, uid)
      d          <- defOf(w, it)
      slots       = ItemKind.slots(d.kind)
      _          <- Either.cond(slots.nonEmpty, (), "这个不能穿戴")
      _          <- canWear(p, d)
      _          <- Either.cond(prefer.forall(slots.contains), (), "不能放在这个位置")
    yield
      val slot = prefer.orElse(slots.find(s => !p.worn.contains(s))).getOrElse(slots.head)
      val old  = p.worn.get(slot)
      put(p, place, None)
      p.worn(slot) = it
      old.foreach { o =>
        place match
          case ItemPlace.Bag(_) => put(p, place, Some(o))
          case _                => if !addToBag(w, p, o) then put(p, place, Some(o))
      }
      w.vitals.recalc(p)

  /** 脱下：放到指定的空格；没指定就放回包裹（可叠的护身符、药粉并进同名那一叠，#1213），否则第一个空格。 */
  def unequip(w: World, p: Player, slot: EquipSlot, into: Option[ItemPlace]): Result =
    for
      it <- p.worn.get(slot).toRight("这个位置没有装备")
      _ <- into match
        case Some(dest) =>
          Either.cond(at(p, dest).isEmpty, (), "请放到空格子里").map { _ =>
            p.worn.remove(slot)
            put(p, dest, Some(it))
          }
        case None =>
          p.worn.remove(slot)
          Either.cond(addToBag(w, p, it), (), "包裹满了").left.map { why =>
            p.worn(slot) = it
            why
          }
    yield w.vitals.recalc(p)

  /** 在包裹、快捷栏、装备位之间挪（原版拖物品）。 */
  def moveItem(w: World, p: Player, uid: ItemUid, to: ItemPlace): Result =
    if !validPlace(to) then Left("没有这个格子")
    else
      to match
        case ItemPlace.Worn(slot) => equip(w, p, uid, Some(slot))
        case _ =>
          val wornSlot = p.worn.collectFirst { case (s, it) if it.uid == uid => s }
          wornSlot match
            case Some(slot) =>
              to match
                case ItemPlace.Belt(_) => Left("快捷栏只能放药品和卷轴")
                case _                 => unequip(w, p, slot, Some(to))
            case None =>
              for
                (from, it) <- carriedOrWhy(p, uid)
                d          <- defOf(w, it)
                target      = at(p, to)
                _          <- swappable(w, from, to, d, target)
              yield target match
                // 一叠拖到同名的另一叠上：并成一叠（#1159）
                case Some(t) if t.uid != it.uid && t.name == it.name && ItemKind.stacks(d) =>
                  put(p, from, None)
                  put(p, to, Some(t.copy(count = t.count + it.count)))
                case _ =>
                  put(p, from, target)
                  put(p, to, Some(it))

  /** 快捷栏只放药品和卷轴：放上去的和换下来放回快捷栏的都要是。 */
  private def swappable(w: World, from: ItemPlace, to: ItemPlace, d: ItemDef, target: Option[ItemInstance]): Result =
    def beltOk(it: Option[ItemInstance]) = it.forall(t => w.catalog.item(t.name).map(_.kind).exists(onBelt))
    (from, to) match
      case (_, ItemPlace.Belt(_)) if !onBelt(d.kind) => Left("快捷栏只能放药品和卷轴")
      case (ItemPlace.Belt(_), _) if !beltOk(target)        => Left("请放到空格子里")
      case _                                               => ok

  /** 扔到脚下。 */
  def dropItem(w: World, p: Player, uid: ItemUid): Result =
    for
      _          <- Either.cond(!p.dead, (), "你已经死了")
      (place, it) <- carriedOrWhy(p, uid)
    yield
      put(p, place, None)
      w.dropAt(p.cell, Loot.Item(it))

  // ---------------- NPC ----------------

  private[world] def npcFor(w: World, p: Player, id: ActorId, service: MerchantService => Boolean): Either[String, Npc] =
    for
      n <- w.actor(id).collect { case n: Npc => n }.toRight("找不到这个 NPC")
      _ <- Either.cond(!p.dead, (), "你已经死了")
      _ <- Either.cond(p.cell.chebyshev(n.cell) <= Pace.NpcRange, (), "离得太远了")
      _ <- Either.cond(service(n.defn.service), (), s"${n.defn.name}不做这个")
    yield n

  /**
   * 买 count 个（#1304）：金币、格子不够买这么多就整单拒绝并说明最多几个（不擅自少买），规则见 Purchase。
   * 可叠的做成一叠并进身上，不可叠的一件一格。
   */
  def buy(w: World, p: Player, npc: ActorId, name: ItemName, count: Int = 1): Result =
    for
      n <- npcFor(w, p, npc, _ == MerchantService.Shop)
      _ <- Either.cond(w.catalog.goods(n.ref).exists(_.name == name), (), s"${n.defn.name}不卖这个")
      d <- w.catalog.item(name).toRight("数据表里没有这件物品")
      _ <- Purchase.refusal(d, count, p.gold, p.belt.toSeq, p.bag.toSeq).toLeft(())
      cost = Purchase.cost(d, count)
      gold <- Purse.spend(p.gold, cost) // refusal 已查过够不够
    yield
      val batch =
        if ItemKind.stacks(d) then List(Charges.settle(d, ItemInstance.fresh(w.newUid(), d).copy(count = count)))
        else List.fill(count)(Charges.fresh(w.newUid(), d))
      batch.foreach(addToBag(w, p, _))
      p.gold = gold
      val what = if count > 1 then s"${d.name.value} ×$count" else d.name.value
      w.out.notice(p, s"买了 $what，花费 $cost 金币", Tone.Item)

  /** 卖给商店：只收这家店经营的种类。 */
  def sell(w: World, p: Player, npc: ActorId, uid: ItemUid, n: Option[Int] = None): Result =
    for
      shop <- npcFor(w, p, npc, _ == MerchantService.Shop)
      r    <- sellOff(w, p, uid, n, d =>
        Either.cond(shop.defn.itemModes.isEmpty || shop.defn.itemModes.contains(d.mode), (), s"${shop.defn.name}不收这种东西"))
    yield r

  /** 随时出售（#1178）：不用找 NPC，什么都收，价钱同商店。 */
  def quickSell(w: World, p: Player, uid: ItemUid, n: Option[Int] = None): Result =
    for
      _ <- Either.cond(!p.dead, (), "你已经死了")
      r <- sellOff(w, p, uid, n, _ => ok)
    yield r

  /**
   * 卖出身上（包裹或快捷栏，穿着的不算）一件的 n 个（None = 整叠），价钱 Pricing.sell(d, n)（护身符、药粉按次折算）。
   * accepts：收不收这种东西；一文不值的不收（免得白白没了）。
   */
  private def sellOff(w: World, p: Player, uid: ItemUid, n: Option[Int], accepts: ItemDef => Result): Result =
    for
      (_, it) <- carriedOrWhy(p, uid)
      d       <- defOf(w, it)
      _       <- accepts(d)
      _       <- Either.cond(Pricing.sell(d) > 0, (), s"${d.name.value}不值钱，卖不了")
      price    = Pricing.sell(d, Inventory.splitCount(it, n))
      gold    <- Purse.add(p.gold, price) // 原版 IncGold 放不下就不卖
      sold    <- takeOwned(w, p, uid, n)
    yield
      p.gold = gold
      w.out.selfSound(p, Sounds.money)
      w.out.notice(p, s"卖出 ${label(sold)}，得到 $price 金币", Tone.Item)

  /**
   * 能不能在这儿存取仓库（#1487）：在仓库 NPC 处要够得着他；随身仓库哪儿都行，但刚打过架的不行（PocketStorage，
   * 客户端提示同一条）。
   */
  private def storageOpen(w: World, p: Player, at: StorageAccess): Result = at match
    case StorageAccess.AtNpc(npc) => npcFor(w, p, npc, _ == MerchantService.Storage).map(_ => ())
    case StorageAccess.Pocket =>
      for
        _ <- Either.cond(!p.dead, (), "你已经死了")
        _ <- PocketStorage.refusal(p.brawlAt, w.now).toLeft(())
      yield ()

  /** 存进仓库某一页（None = 默认页，#1961）一件的 n 个（None = 整叠），并进这页的同名一叠。 */
  def deposit(w: World, p: Player, at: StorageAccess, uid: ItemUid, n: Option[Int] = None, shelf: Option[String] = None): Result =
    val page = shelf.getOrElse(Shelf.Default)
    for
      _  <- storageOpen(w, p, at)
      _  <- Either.cond(p.storage.has(page), (), s"仓库里没有「$page」页")
      it <- takeOwned(w, p, uid, n)
    yield
      p.storage.store(w.catalog, it, page)
      w.out.notice(p, s"保管了 ${label(it)}", Tone.Item)

  /**
   * 整理仓库的页（#1961，规矩见 Shelves）：建页、改名、删页（东西退回默认页）、把一件挪到别的页。
   * 东西不出仓库，不用在仓库 NPC 旁边、打架后也能做；死了也行（只是整理）。
   */
  def shelve(w: World, p: Player, op: ShelfOp): Result =
    val st = p.storage
    def existing(name: String): Result = Either.cond(st.has(name), (), s"仓库里没有「$name」页")
    op match
      case ShelfOp.Add(raw) =>
        for
          _    <- Shelves.addRefusal(st.names).toLeft(())
          name <- Shelves.name(raw, st.names)
        yield st.add(name)
      case ShelfOp.Rename(from, raw) =>
        for
          _    <- existing(from)
          _    <- Shelves.fixedRefusal(from).toLeft(())
          name <- Shelves.name(raw, st.names.filterNot(_ == from))
        yield st.rename(from, name)
      case ShelfOp.Remove(name) =>
        for
          _ <- existing(name)
          _ <- Shelves.fixedRefusal(name).toLeft(())
        yield st.remove(w.catalog, name)
      case ShelfOp.Move(uid, to) =>
        for
          _ <- existing(to)
          _ <- st.find(uid).toRight("仓库里没有这件物品")
        yield st.move(w.catalog, uid, to)

  /** 从仓库取回一件的 n 个（None = 整叠）。 */
  def withdraw(w: World, p: Player, at: StorageAccess, uid: ItemUid, n: Option[Int] = None): Result =
    for
      _  <- storageOpen(w, p, at)
      it <- p.storage.find(uid).toRight("仓库里没有这件物品")
      d  <- defOf(w, it)
      _  <- fits(p, d)
      got = p.storage.unstore(uid, n, () => w.newUid()).get
    yield
      addToBag(w, p, got)
      w.out.notice(p, s"取回 ${label(got)}", Tone.Item)

  /**
   * 盟重试炼使者：交门票进试炼房（#1515，规则见 TrialRules）。玩家确认时看到的要收走的装备和此刻配出来的不一样就拒绝；
   * 试炼房都有人时不收钱。收了门票就挂上凭证（TrialPass）送进房，房里的事归那张图的 Trials。
   */
  def enterTrial(w: World, p: Player, npc: ActorId, tier: GearTier, foe: Job, seen: Set[ItemUid]): Result =
    for
      _      <- npcFor(w, p, npc, _ == MerchantService.Trial)
      rules  <- TrialRules.open(tier)
      ticket <- TrialRules.ticket(tier, p.bag.flatten, p.gold, w.catalog.item)
      _      <- Either.cond(ticket.uids == seen, (), "包裹里的东西变了，请重新确认要收走的装备")
      gold   <- Purse.spend(p.gold, ticket.fee.value)
      until   = w.now + rules.limitMs
      room   <- w.desk.book(p.charName, until + TrialRules.HoldGraceMs, w.now).toRight("试炼房都有人在用，请稍后再来")
    yield
      ticket.uids.foreach(uid => Inventory.take(p, uid, None, () => w.newUid()))
      p.gold = gold
      w.out.selfSound(p, Sounds.money)
      w.out.notice(p, s"交了门票（${ticket.pieces.map(_.name.value).mkString("、")}，${ticket.fee.value} 金币），进入试炼房", Tone.System)
      p.trial = Some(TrialPass(tier, foe, until))
      w.roster.transfer(p, Place(room, TrialRules.Entry))

  /**
   * 花钱进的场所（#1570 盟重卧龙笔记 → 卧龙山庄，#1759 火龙将军 → 火龙神殿；规则见 ManorRules）：这个 NPC 收哪个场所的门票查 manor.tsv。
   * 没开放时只放行表里的账号；够等级、金币够就扣门票传到入口。
   */
  def enterManor(w: World, p: Player, npc: ActorId): Result =
    val account = p match
      case q: Person => q.account
      case _: Bot    => None
    for
      n <- npcFor(w, p, npc, _ == MerchantService.Manor)
      v <- ManorRules.venueOf(n.defn.name).toRight(s"${n.defn.name}现在不收门票")
      _ <- v.refusal(account, p.level, p.gold).toLeft(())
      g <- Purse.spend(p.gold, v.fee.value)
    yield
      p.gold = g
      w.out.selfSound(p, Sounds.money)
      w.out.notice(p, s"交了门票 ${v.fee.value} 金币，进入${v.name}", Tone.System)
      w.roster.transfer(p, Place(v.map, v.entry))

  /**
   * 在 NPC 那里交物品换物品（#1759，规则见 Barter，能换什么在 barter.tsv）：交包裹里 count 个 give，换一件新的 get。
   * 表里没有这一项（换了表）、个数不够、包裹空不出一格都不收；交出去的刚好腾出一格也算空得出（#1775：原来只差一格就拒）。
   */
  def barter(w: World, p: Player, npc: ActorId, give: ItemName, get: ItemName): Result =
    for
      n <- npcFor(w, p, npc, _ => true)
      o <- Barter.find(n.defn.name, give, get).toRight(s"${n.defn.name}这里换不了这个")
      d <- w.catalog.item(o.get).toRight("数据表里没有这件物品")
      _ <- Barter.refusal(o, Barter.held(p.bag, o.give)).toLeft(())
      // 从包裹里依次拿哪几叠、每叠拿几个
      takes = p.bag.toVector.flatten.filter(_.name == o.give)
        .foldLeft((o.count, Vector.empty[(ItemInstance, Int)])) { case ((left, acc), it) =>
          val k = math.min(left, it.count)
          (left - k, if k > 0 then acc :+ (it -> k) else acc)
        }._2
      _ <- if takes.exists((it, k) => k == it.count) then Right(()) else fits(p, d)
    yield
      takes.foreach((it, k) => Inventory.take(p, it.uid, Some(k), () => w.newUid()): Unit)
      addToBag(w, p, Charges.fresh(w.newUid(), d)): Unit
      w.out.selfSound(p, Sounds.money)
      w.out.notice(p, s"交了 ${o.count} 个${o.give.value}，换到${o.get.value}", Tone.Item)

  /**
   * 盟重雇佣兵头领：交金币雇一个 tier 档、job 职业、跟 minutes 分钟的雇佣兵（#1712，规则见 HireRules；时长 #1744）。seen 是玩家确认时看到的总价，
   * 和此刻查表算的不一样（换了表）就拒绝；时长不是表里能挑的、满额、金币不够不收钱。刷出来了才收钱。人机不雇。
   */
  def hire(w: World, p: Player, npc: ActorId, tier: GearTier, job: Job, minutes: Int, seen: Long): Result =
    for
      who  <- personal(p)
      _    <- npcFor(w, p, npc, _ == MerchantService.Hire)
      row  <- HireRules.open(tier)
      _    <- Either.cond(HireRules.offersTerm(minutes), (), "没有这个时长，请重新选")
      cost  = HireRules.price(row, minutes)
      _    <- Either.cond(cost == seen, (), "雇佣兵的价钱变了，请重新确认")
      _    <- HireRules.refusal(w.bots.hirelings(who).size + who.parkedHires.size, who.gold, row, minutes).toLeft(())
      gold <- Purse.spend(who.gold, cost) // refusal 已查过够不够；要在雇下之前
      b    <- w.bots.hire(who, tier, job, Minutes.ms(minutes)).toRight("这里站不下了，换个地方再雇")
    yield
      who.gold = gold
      w.out.selfSound(who, Sounds.money)
      w.out.notice(who, s"花了 $cost 金币雇了${b.charName}，跟你 ${HireRules.termText(minutes)}（只算你在线的时间）", Tone.Good)
      w.out.chronicle(Chronicle.HireSigned(who.charName, b.charName, tier, job, minutes, cost, w.bots.hirelings(who).size + who.parkedHires.size))
      w.out.checkpoint(who)

  /**
   * 赏金使者：交金币悬赏 target，雇 count 个 tier 档、job 职业的赏金猎人追杀他（#1723，规则见 BountyRules）。seen 是玩家确认时看到的总价，
   * 和此刻查表的不一样就拒绝；个数、金币不对不收钱。目标在不在、几级、上限由全服的悬赏登记查，登记上了才收钱。人机不悬赏。
   */
  def bounty(w: World, p: Player, npc: ActorId, target: String, tier: GearTier, job: Job, count: Int, seen: Long): Result =
    for
      who <- personal(p)
      _   <- npcFor(w, p, npc, _ == MerchantService.Bounty)
      row <- BountyRules.open(tier)
      _   <- BountyRules.refusal(row, count, who.gold, seen).toLeft(())
      cost = BountyRules.price(row, count)
      gold <- Purse.spend(who.gold, cost) // refusal 已查过够不够；要在挂上悬赏之前
      b   <- w.bounties.place(who.charName, target.trim, tier, job, count, w.now)
    yield
      who.gold = gold
      w.out.selfSound(who, Sounds.money)
      w.out.notice(who, s"花了 $cost 金币悬赏${b.target}：$count 个${BountyRules.nameOf(tier, job)}追杀他 ${BountyRules.termText(row)}（只算他在线的时间），结果会告诉你", Tone.Good)
      w.out.checkpoint(who)

  /** 赏金使者的公告板（#1723，谁都能看） */
  def viewBounties(w: World, p: Player, npc: ActorId): Result =
    npcFor(w, p, npc, _ == MerchantService.Bounty).map(_ => w.out.tell(p, ServerMsg.Bounties(w.bounties.board(w.now))))

  // ---------------- 交易所（#1776，规则见 ExchangeRules） ----------------

  /**
   * 在交易所 NPC 那里做一件事（看、挂、买、撤回）：先查 NPC 和是不是真人，做完（成不成都）回一份最新的在卖列表，
   * 好让页面上已经卖掉、撤回的单子马上消失。
   */
  private def exchanging(w: World, p: Player, npc: ActorId)(op: Person => Result): Unit =
    val r = for
      who <- personal(p)
      _   <- npcFor(w, p, npc, _ == MerchantService.Exchange)
    yield who
    r match
      case Left(why) => w.out.refuse(p, why)
      case Right(who) =>
        result(w, who, op(who))
        w.out.tell(who, ServerMsg.Exchange(w.exchange.view(who.charName)))

  /** 挂单：包裹（或快捷栏）里一件的 count 个，标价 price；挂上就从包裹拿走；放在交易栏里的不能挂（页面也挡，服务端为准，#1779） */
  private def consign(w: World, p: Person, uid: ItemUid, count: Int, price: Int): Result =
    for
      (_, it) <- carriedOrWhy(p, uid)
      _       <- Either.cond(!w.trades.staked(p, uid), (), "交易栏里的东西不能挂，先从交易栏拿回来")
      _       <- ExchangeRules.refusal(price, count, it.count, w.exchange.listedBy(p.charName)).toLeft(())
      taken   <- takeOwned(w, p, uid, Some(count))
      // 写库抛错也当没挂上：刚拿出来的放回原处（它腾出的格子还空着）
      lot     <- (try w.exchange.list(p.charName, taken, price, ExchangeRules.feePct, w.now, w.now + ExchangeRules.lotMs)
                  catch case scala.util.control.NonFatal(_) => Left("交易所暂时记不了账，稍后再试"))
                   .left.map { why =>
                     addToBag(w, p, taken): Unit
                     why
                   }
    yield
      w.out.notice(p, s"交易所：挂出 ${label(taken)}，标价 $price 金币；卖出后扣 ${ExchangeRules.fee(price, lot.feePct)} 手续费，你得 ${ExchangeRules.net(price, lot.feePct)}；${ExchangeRules.lotText}没人买退回你的仓库", Tone.Item)
      w.out.checkpoint(p)

  /** 买一单：钱够、包裹放得下、不是自己挂的；seen 是玩家确认时看到的标价 */
  private def buyLot(w: World, p: Person, id: Long, seen: Int): Result =
    for
      lot  <- w.exchange.lot(id).toRight("这一单已经卖掉或撤回了")
      _    <- Either.cond(lot.seller != p.charName, (), "这是你自己挂的，要拿回来请用「撤回」")
      _    <- Either.cond(lot.price == seen, (), "标价变了，请重新确认")
      _    <- ExchangeRules.short(p.gold, lot.price).toLeft(())
      d    <- defOf(w, lot.item)
      _    <- fits(p, d)
      gold <- Purse.spend(p.gold, lot.price.toLong) // short 已查过够不够；要在成交之前
      sold <- w.exchange.sell(id, p.charName, w.now).toRight("这一单已经卖掉或撤回了")
    yield
      p.gold = gold
      addToBag(w, p, sold.item): Unit
      w.out.selfSound(p, Sounds.money)
      w.out.notice(p, s"交易所：花 ${sold.price} 金币买到 ${label(sold.item)}（卖家 ${sold.seller}）", Tone.Good)
      w.out.checkpoint(p)

  /** 卖家撤回自己挂的一单，回包裹（放不下不撤） */
  private def withdrawLot(w: World, p: Person, id: Long): Result =
    for
      lot  <- w.exchange.lot(id).toRight("这一单已经卖掉或撤回了")
      _    <- Either.cond(lot.seller == p.charName, (), "这不是你挂的")
      d    <- defOf(w, lot.item)
      _    <- fits(p, d)
      back <- w.exchange.withdraw(id, w.now).toRight("这一单已经卖掉或撤回了")
    yield
      addToBag(w, p, back.item): Unit
      w.out.notice(p, s"交易所：撤回 ${label(back.item)}", Tone.Item)
      w.out.checkpoint(p)

  /**
   * 行会管理员建行会（#1603，原版 TGuildOfficial.ReQuestBuildGuild）：先看金币和包裹里的建会物品，再问行会那边能不能建（行会名、是不是已在行会里），
   * 建成了才收钱收物（同一个线程里先后做，中间不会变）。人机不建。
   */
  def foundGuild(w: World, p: Player, npc: ActorId, name: String): Result =
    val fee  = Gold(GuildRules.foundGold)
    val item = ItemName(GuildRules.foundItem)
    for
      who  <- personal(p)
      _    <- npcFor(w, p, npc, _ == MerchantService.Guild)
      _    <- Either.cond(p.gold >= fee, (), s"建行会要 ${fee.value} 金币，你的不够")
      horn <- p.bag.flatten.find(_.name == item).toRight(s"建行会要一个${item.value}，你的包裹里没有")
      gold <- Purse.spend(p.gold, fee.value)
      made <- w.hall.found(who.charName, name, w.now)
    yield
      p.gold = gold
      Inventory.take(p, horn.uid, Some(1), () => w.newUid())
      w.out.selfSound(p, Sounds.money)
      w.out.notice(p, s"交了${item.value}和 ${fee.value} 金币，行会 $made 建立了", Tone.Good)
      w.out.checkpoint(p)

  /**
   * 行会管理员申请行会战（#1603，原版 TGuildOfficial.ReQuestGuildWar）：掌门人交金币，行会那边登记两会开战（已在打就重新计时），
   * 登记成了才收钱。
   */
  def declareWar(w: World, p: Player, npc: ActorId, guild: String): Result =
    val fee = Gold(GuildRules.warGold)
    for
      who <- personal(p)
      _   <- npcFor(w, p, npc, _ == MerchantService.Guild)
      gold <- Purse.spend(p.gold, fee.value).left.map(_ => s"申请行会战要 ${fee.value} 金币，你的不够")
      foe <- w.hall.declareWar(who.charName, guild, w.now)
    yield
      p.gold = gold
      w.out.selfSound(p, Sounds.money)
      w.out.notice(p, s"交了 ${fee.value} 金币，和行会 $foe 的行会战已申请", Tone.System)
      w.out.checkpoint(p)

  /** 只有真人能做的事（行会） */
  private def personal(p: Player): Either[String, Person] = p match
    case q: Person => Right(q)
    case _: Bot    => Left("人机不做这个")

  /**
   * 铁匠强化手上武器的一项属性（#1661，规则见 Forge）：收金币和包裹里这项最高的几件首饰，当场定成败；成功这项附加 +1，失败武器不变。
   * 玩家确认时看到的首饰、金币、成功率（seen）和此刻算出的不一样就拒绝，让他重新确认。
   */
  def forge(w: World, p: Player, npc: ActorId, uid: ItemUid, stat: UpgradeStat, seen: (Set[ItemUid], Int, Int, Int)): Result =
    for
      smith       <- npcFor(w, p, npc, _ => true).filterOrElse(s => Forge.offeredBy(s.defn), "这个 NPC 不会强化武器")
      it          <- p.worn.get(EquipSlot.Weapon).toRight(Forge.NoWeapon)
      _           <- Either.cond(it.uid == uid, (), "手上的武器换了，请重新确认")
      q            = Forge.quote(it, stat, p.bag.flatten, w.catalog.item)
      _           <- Forge.refusal(q, p.gold.value).toLeft(())
      _           <- Either.cond((q.uids, q.gold, q.chance, q.back) == seen, (), "包裹里的东西或强化的价钱变了，请重新确认")
      gold        <- Purse.spend(p.gold, q.gold.toLong)
    yield
      given Rng = w.rngOf
      p.gold = gold
      q.uids.foreach(j => Inventory.take(p, j, None, () => w.newUid()))
      val name = RandomUpgrade.shownName(it)
      Forge.attempt(it, q) match
        case Forge.Outcome.Up(better) =>
          p.worn(EquipSlot.Weapon) = better
          w.out.selfSound(p, Sounds.money)
          w.out.notice(p, s"${smith.defn.name}：强化成功！$name ${stat.label} +${q.over + 1}", Tone.Good)
        case Forge.Outcome.Down(worse) =>
          p.worn(EquipSlot.Weapon) = worse
          w.out.notice(p, s"${smith.defn.name}：强化失败，倒退了！$name ${stat.label} 降到 +${q.over - 1}", Tone.Bad)
        case Forge.Outcome.Same =>
          w.out.notice(p, s"${smith.defn.name}：强化失败，$name 没有变化", Tone.Bad)
      w.vitals.recalc(p)
      w.out.checkpoint(p)

  /**
   * 修理包裹里或身上穿着的一件装备（#1411，规则见 Repair）：按此刻的持久算价钱，金币够就收钱补满持久。
   * 穿着的修好后重算属性（持久 0 的装备不加属性，修好就又加上了）。
   */
  def repair(w: World, p: Player, npc: ActorId, uid: ItemUid, kind: RepairKind): Result =
    for
      shop        <- npcFor(w, p, npc, _ => true)
      (place, it) <- Inventory.carried(p, uid).orElse(p.worn.collectFirst { case (s, it) if it.uid == uid => ItemPlace.Worn(s) -> it })
                       .toRight("身上没有这件物品")
      d           <- defOf(w, it)
      _           <- Repair.refusal(shop.defn, kind, d, it).toLeft(())
      cost         = Repair.cost(kind, d, it)
      gold        <- Purse.spend(p.gold, cost.toLong).left.map(_ => s"金币不够，${kind.label}要 $cost 金币")
    yield
      val fixed = Repair.repaired(kind, it)
      p.gold = gold
      put(p, place, Some(fixed))
      place match
        case ItemPlace.Worn(_) => w.vitals.recalc(p)
        case _                 => ()
      w.out.selfSound(p, Sounds.money)
      w.out.notice(p, s"${shop.defn.name}：${d.name.value}${kind.label}好了，花费 $cost 金币，持久 ${Durability.shown(fixed.dura)}/${Durability.shown(fixed.duraMax)}", Tone.Item)

  /**
   * 裁缝铺把包裹里一件衣服换成异性款（#1703，规则见 DressSwap）：收金币、只改名字（编号、极品、持久照旧），扣钱和换名一步做完。
   * 玩家确认时看到的价钱（seen）和此刻查表的不一样就拒绝。
   */
  def swapDress(w: World, p: Player, npc: ActorId, uid: ItemUid, seen: Gold): Result =
    for
      shop        <- npcFor(w, p, npc, _ => true).filterOrElse(s => DressSwap.offeredBy(s.defn), "这个 NPC 不会给衣服换性别")
      (place, it) <- carriedOrWhy(p, uid)
      q           <- DressSwap.check(it, p.gold)
      _           <- Either.cond(q.gold == seen, (), "换性别的价钱变了，请重新确认")
      gold        <- Purse.spend(p.gold, q.gold.value)
    yield
      val made = DressSwap.swapped(it, q)
      p.gold = gold
      put(p, place, Some(made))
      w.out.selfSound(p, Sounds.money)
      w.out.notice(p, s"${shop.defn.name}：${RandomUpgrade.shownName(it)}换成了${RandomUpgrade.shownName(made)}，花费 ${q.gold.value} 金币", Tone.Item)
      w.out.checkpoint(p)

  /** 理发师换发型（#2095）：收这一款的金币、换上，外观变了周围的人下一步就看到（Visibility 比外观） */
  def changeHair(w: World, p: Player, npc: ActorId, style: Int, seen: Gold): Result =
    for
      n <- npcFor(w, p, npc, _ == MerchantService.Barber)
      s <- Barber.check(style, p.hair, p.gold)
      _ <- Either.cond(s.price == seen, (), "这款发型的价钱变了，请重新确认")
      g <- Purse.spend(p.gold, s.price.value)
    yield
      p.gold = g
      p.hair = s.id
      w.out.selfSound(p, Sounds.money)
      w.out.notice(p, s"${n.defn.title}：给你换成了${s.name}，花费 ${s.price.value} 金币", Tone.Item)
      w.out.checkpoint(p)

  // ---------------- 其他 ----------------

  private def setSkillKey(p: Player, id: SkillId, key: Option[Int]): Result =
    for
      i <- Some(p.skills.indexWhere(_.id == id)).filter(_ >= 0).toRight("还没学会这个技能")
      _ <- Either.cond(key.forall(k => k >= 1 && k <= 8), (), "快捷键只能是 F1–F8")
      _ <- Either.cond(!Skill.isPassive(id) || key.isEmpty, (), "被动技能不用设快捷键")
    yield
      key.foreach(k => p.skills.indices.foreach(j => if p.skills(j).key.contains(k) then p.skills(j) = p.skills(j).copy(key = None)))
      p.skills(i) = p.skills(i).copy(key = key)

  /** 说话：附近的人看到；「!」开头全图喊话。 */
  private def say(w: World, p: Player, raw: String): Unit =
    val text = raw.trim.take(Tuning.current.social(SocialParams.sayMaxChars))
    if text.startsWith("!") then
      val msg = text.drop(1).trim
      if msg.nonEmpty then w.players.foreach(w.out.tell(_, ServerMsg.Chat(p.charName, msg, ChatKind.Shout)))
    else if text.nonEmpty then w.out.nearby(p.cell, ServerMsg.Chat(p.charName, text, ChatKind.Say))
