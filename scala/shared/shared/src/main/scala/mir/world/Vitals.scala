package mir.world

import mir.core.*
import mir.model.*
import mir.protocol.*
import mir.rules.DeathDrops.{bagDrops, wornDrops}
import mir.rules.{BloodSuits, Charges, Claim, DropRules, GroupRules, Leveling, ManaGuard, PassiveSkills, Revival, PetBody, Progress, RandomUpgrade, Recovery, Refill, Rng, Rules, SpellRules, Watch}
import mir.model.DeathDrop
import mir.model.Skill
import mir.data.{ItemEffects, ItemKind}
import mir.tuning.{Party, Tuning, WorldParams}

/**
 * 血、蓝与生死：一下攻击的结算、扣血、死亡（经验、掉落）、复活、回血回蓝、属性重算。
 * 对象的血量、蓝量、血上限只在这里改（别处调 heal / spendMp / damage / setMaxHp），死亡也只从这里发生。
 */
final class Vitals(w: World):
  import World.CorpseMs
  private given Rng = w.rngOf

  // ---------------- 挨打 ----------------

  /**
   * 一下攻击的完整结算（所有攻击都走这里）：是不是敌人 → 命中 → 魔法躲避（只看扣魔防的，#1608） → 扣防/魔防 → 伤害系数（damage-vs.tsv，#1918）
   * → damage（红毒、魔法盾、扣血）。
   * by 是攻击方，要还在这张图上、活着、打得了目标（canAttack：敌人、PK，或玩家亲手打守卫；范围攻击在调用方先按 harms 筛）；
   * None 是没有攻击方的伤害（冲撞撞墙自己挨的），不看敌我。
   */
  private[world] def strike(by: Option[Actor], target: Actor, blow: Blow): StrikeResult =
    val reachable = !target.isInstanceOf[Npc] && !target.dead && w.present(target) &&
      by.forall(b => w.present(b) && w.canAttack(b, target))
    if !reachable then StrikeResult.Ignored
    else if blow.accuracy.exists(acc => !Rules.hits(acc, target.agility)) ||
        (blow.defence == Defence.MagicArmor && Rules.evadesMagic(target.magicAvoid)) then
      parried(target, by)
      StrikeResult.Dodged
    else
      val raw = blow.defence match
        case Defence.Armor      => Rules.afterArmor(blow.power, target.ac)
        case Defence.MagicArmor => Rules.afterMagicArmor(blow.power, target.mac)
        case Defence.Pierce     => blow.power
        case Defence.Blast      => Rules.afterArmor(blow.power / 2, target.ac) + Rules.afterMagicArmor(blow.power / 2, target.mac)
      val dmg = by.fold(raw)(versus(_, target, raw))
      if dmg <= 0 then
        parried(target, by)
        StrikeResult.Blocked
      else
        val taken = wound(target, dmg, by.map(_.id), interrupt = blow.staggers, struck = true, shieldable = blow.defence.shieldable)
        StrikeResult.Wounded(dmg, taken)

  /** 扣血：红毒加伤、魔法盾减伤、护身戒指先扣蓝、被打动作、复活戒指、死亡、经验。攻击走 strike；这里直接用的是不判敌我防御的（毒发、秒杀）。 */
  private[world] def damage(target: Actor, amount: Int, source: Option[ActorId], interrupt: Boolean = true, struck: Boolean = true,
      shieldable: Boolean = true): Unit =
    wound(target, amount, source, interrupt, struck, shieldable): Unit

  /**
   * 同 damage，返回这一下过了魔法盾后打掉的数（不算红毒加深、护身戒指扣蓝之前；NPC、已死的是 0）。
   * 虹魔吸血按它算：原版 AttackSuccess 的 nPower 是 GetHitStruckDamage（扣防、魔法盾）之后、StruckDamage（红毒）之前的数（#2088 审查）。
   */
  private def wound(target: Actor, amount: Int, source: Option[ActorId], interrupt: Boolean, struck: Boolean, shieldable: Boolean): Int =
    target match
      case _: Npc => 0
      case _ if target.dead => 0
      case _ =>
        // 中红毒的挨打按它的强度加深（绿毒自己掉的血不算挨打）
        val redPct   = target.statuses.find { case p: Status.Poisoned if p.poison == PoisonKind.Red => p.power }
        val poisoned = redPct.filter(_ => struck).fold(amount)(SpellRules.redPoisonDamage(amount, _))
        // 魔法盾先减（刺杀隔一格那下不进盾，`Defence.shieldable`，#1970），剩下的再过其余几步
        val shielded = target match
          case p: Player if shieldable => shield(p, poisoned)
          case _                       => poisoned
        val dmg = target match
          case p: Player => Wards.foldLeft(shielded)((left, ward) => ward(p, left))
          case _         => shielded
        target.hp -= dmg
        if struck then w.conditions.jolt(target)
        val src = source.flatMap(w.actor)
        src.foreach(noteAssault(target, _, math.min(dmg, target.hp + dmg)))
        markBrawl(target, src, struck)
        target match
          case m: Monster =>
            if struck then m.lastStruck = Some(w.now)
            val shape = src.collect { case p: Player => p }.flatMap(weaponShape)
            w.out.sound(m.cell, Sounds.struckBody(shape))
            if m.hp > 0 then w.out.sound(m.cell, Sounds.monster(m.defn.appr, Sounds.MonsterCry.Struck))
          case p: Player =>
            if p.hp > 0 then w.out.sound(p.cell, if p.sex == Sex.Female then Sounds.womStruck else Sounds.manStruck)
          case _ => ()
        w.out.nearby(target.cell, ServerMsg.Damage(target.id, dmg, source))
        target match
          case p: Player if p.hp <= 0 => revive(p)
          case _                      => ()
        if target.hp <= 0 then
          target.hp = 0
          kill(target, source)
        else
          target match
            case m: Monster if interrupt =>
              // 被定住的挨打就醒（AnimalObject 收到 RM_STRUCK 时 BreakHolySeizeMode）
              m.statuses.remove(StatusKind.Seized)
              val dur = w.actTable(m).fold(MonsterAi.StruckMinMs)(t => math.max(MonsterAi.StruckMinMs, t.struck.frames * t.struck.frameTime))
              if m.action.kind == ActKind.Stand || m.action.kind == ActKind.Struck then
                w.grid.setAction(m, ActKind.Struck, dur)
                if m.busyUntil < w.now + dur then m.busyUntil = w.now + dur
              if m.isGuard then { if m.target.isEmpty then m.target = source }
              else src.foreach(MonsterAi.struck(w, m, _))
            case p: Player if p.action.kind == ActKind.Stand => w.grid.setAction(p, ActKind.Struck, 210)
            case _                                           => ()
        // 本服红毒加深在盾前：过盾后的数按比例去掉红毒加深的那部分（#2104：红毒 + 魔法盾同在时 min(amount, shielded) 多算）
        if poisoned <= 0 then 0 else (shielded.toLong * amount / poisoned).toInt

  /**
   * 被动手但不当场掉血（下毒，原版 RM_POISON）：和挨打一样记仇（#1513）。
   * 怪不管手上有没有目标都改打 by（SetTargetCreat，敌人才换；守卫照 provokeGuard 记仇）；玩家记下谁打的
   * （人机据此还手，页面收到 Assailed 后自动还手），给人下毒算先动手（SetPKFlag）。
   */
  private[world] def assailed(target: Actor, by: Actor): Unit =
    if !target.dead && target.id != by.id then
      noteAssault(target, by, 0)
      target match
        case m: Monster if !m.isGuard && w.isEnemy(m, by) => m.target = Some(by.id)
        case p: Player                                    => w.out.tell(p, ServerMsg.Assailed(by.id))
        case _                                            => ()

  /**
   * 挨打（damage，hp 是掉的血）和中毒（assailed，hp 0）共用的记仇：记进挨打的账（Actor.assaults，守卫还手、按家结仇、
   * 威胁都看它，#1865）、守卫没目标就改打他、给人动手算先动手（变灰）、野怪和人机记下归属（stake）。怪换不换目标两边规则不同，各自处理。
   */
  private def noteAssault(target: Actor, by: Actor, hp: Int): Unit =
    w.houses.note(target, by, hp)
    provokeGuard(target, by.id)
    w.justice.assaulted(target, by)
    target match
      case c: Claimable => stake(c, by)
      case _            => ()

  /**
   * 记下打架（随身仓库的限制，PocketStorage，#1487）：挨打的玩家、打中别的玩家的那个玩家（宝宝打的算主人）。
   * 毒自己掉的血（struck = false）不算。
   */
  private def markBrawl(target: Actor, src: Option[Actor], struck: Boolean): Unit =
    if struck then
      target match
        case p: Player =>
          p.brawlAt = Some(w.now)
          src.flatMap(w.retinue.ownerOf).filter(_.id != p.id).foreach(_.brawlAt = Some(w.now))
        case _ => ()

  /** 守卫挨了 by 一下（账已记）：手上没目标就改打他 */
  private def provokeGuard(target: Actor, by: ActorId): Unit = target match
    case m: Monster if m.isGuard && m.id != by => if m.target.isEmpty then m.target = Some(by)
    case _                                     => ()

  /**
   * 打空、被防住（Vitals.strike）：飘「躲开」。守卫照样记仇（记进账、没目标就改打他）：守卫敏捷 200、防御 100~200，
   * 大多数攻击打不动它，只认打出血的话用户要的「打它会还手」几乎看不到（#1205；原版只在打中时记 LastHiter）。
   * 别的对象打空不记。
   */
  private def parried(target: Actor, by: Option[Actor]): Unit =
    miss(target)
    by.foreach { b =>
      target match
        case m: Monster if m.isGuard =>
          w.houses.note(m, b, 0)
          provokeGuard(m, b.id)
        case _ => ()
    }

  /**
   * 野怪、人机挨了 by 一下：照归属规则（Claim，先打者归属）记下经验和掉落归谁。宝宝动的手算主人；
   * 只有真人抢得到归属（人机和它的宝宝打的不算，#1542 把怪和人机两份合成这一份）。
   */
  private def stake(c: Claimable, by: Actor): Unit =
    w.retinue.personOf(by).foreach(o => c.claim = Some(Claim.struck(heldClaim(c).map(_._1), o.id, w.now)))

  /**
   * 玩家挨这一下过了魔法盾（wound 里先单独减，虹魔吸血要它后的数）之后依次减伤的几步（每步拿上一步剩下的伤害，返回还要掉的血；先后有意义）：现在只有护身戒指拿蓝顶。
   * 血掉到 0 之后的复活戒指（revive）是倒下前的最后一步，在 damage 里扣完血后判。加一种减伤装备就在这里插一步。
   */
  private val Wards: List[(Player, Int) => Int] = List(manaGuard)

  /** 魔法盾：身上有盾就挡一部分 */
  private def shield(p: Player, incoming: Int): Int =
    p.statuses.find { case s: Status.Shielded => s }.fold(incoming)(shieldBlock(p, _, incoming))

  /** 魔法盾挡这一下，返回实际掉的血；挡满上限盾就破（去掉状态，旁人的光效随之消失）。 */
  private def shieldBlock(p: Player, s: Status.Shielded, incoming: Int): Int =
    val hit = SpellRules.shieldHit(s.level, s.absorbed, incoming)
    if hit.broken then
      p.statuses.remove(StatusKind.Shield)
      w.out.notice(p, "魔法盾被打破", Tone.Bad)
    else p.statuses.revise(s.copy(absorbed = hit.absorbed))
    hit.taken

  /** 护身戒指（ManaGuard，#1731）：戴着的先从蓝里扣，返回还要掉的血。 */
  private def manaGuard(p: Player, incoming: Int): Int =
    if !ManaGuard.wears(p.worn.values, w.catalog.item) then incoming
    else
      val s = ManaGuard.split(incoming, p.mp)
      spendMp(p, s.mp)
      s.hp

  /**
   * 复活戒指（Revival，#1735）：血掉到 0 时戴着、冷却过了就满血站起（蓝不变），身上每件复活装备各扣持久；
   * 扣光的那件不再加属性，属性先重算再回满血。原版在 Run 里判（ObjBase.pas 2309 行）。
   */
  private def revive(p: Player): Unit =
    val rings = Revival.worn(p.worn, w.catalog.item)
    if rings.nonEmpty && Revival.ready(p.revivedAt, w.now) then
      p.revivedAt = Some(w.now)
      rings.foreach((slot, it) => p.worn(slot) = Revival.charged(it))
      p.hp = 0
      if rings.exists((slot, _) => p.worn.get(slot).forall(_.dura <= 0)) then recalc(p)
      p.hp = p.stats.maxHp
      w.out.nearby(p.cell, ServerMsg.Heal(p.id, p.hp))
      w.out.notice(p, s"${rings.head._2.name.value}生效，体力恢复", Tone.Good)

  private[world] def miss(t: Actor): Unit = w.out.nearby(t.cell, ServerMsg.Miss(t.id))

  /** 武器外观（挥刀、打中的声音） */
  private[world] def weaponShape(p: Player): Option[Int] =
    p.worn.get(EquipSlot.Weapon).flatMap(it => w.catalog.item(it.name)).map(_.shape)

  /** 绿毒每 PoisonTickMs 掉一次血（不算挨打：红毒不加深、不打断动作）。 */
  private[world] def tickPoison(a: Actor): Unit =
    a.statuses.find { case p: Status.Poisoned if p.poison == PoisonKind.Green => p }.filter(p => !a.dead && w.now >= p.nextTick).foreach { p =>
      a.statuses.revise(p.copy(nextTick = w.now + SpellRules.PoisonTickMs))
      val raw = math.max(1, p.power)
      val hp  = p.by.flatMap(w.actor).fold(raw)(versus(_, a, raw))
      if hp > 0 then damage(a, hp, p.by, interrupt = false, struck = false)
    }

  /** 伤害系数表（damage-vs.tsv，#1918）：by 打 target 扣完防的 dmg 乘「攻击方类别 × 挨打方类别」那一格 */
  private def versus(by: Actor, target: Actor, dmg: Int): Int =
    Tuning.current.damageVs(partyOf(by), partyOf(target), dmg)

  /**
   * 对象在伤害系数表里算哪一类：有主人的怪是宝宝；人机按来路分雇佣兵（含没契约跟着主人的随从 Tagalong，同雇佣兵护主，#1968）、
   * 赏金猎人，其余是人机
   */
  private[world] def partyOf(a: Actor): Party = a match
    case _: Person  => Party.Player
    case b: Bot     =>
      w.bots.squadOf(b).map(_.origin) match
        case Some(Origin.Hired(_) | Origin.Tagalong) => Party.Mercenary
        case Some(Origin.Hunter(_))                  => Party.Hunter
        case _                                       => Party.Bot
    case m: Monster => if m.master.isDefined then Party.Pet else Party.Monster
    case _: Npc     => Party.Monster

  // ---------------- 死与复活 ----------------

  /** 现在还算数的归属和归属者：没停手太久、人还活着在这张图上。 */
  private def heldClaim(c: Claimable): Option[(Claim, Player)] =
    c.claim.filter(_.freshAt(w.now)).flatMap(cl => w.player(cl.owner).filter(!_.dead).map(cl -> _))

  /** 野怪、人机现在归谁（经验掉落给谁）：没人打或归属过期了是 None。 */
  private[world] def claimant(c: Claimable): Option[Player] = heldClaim(c).map(_._2)

  /** 死了把经验、掉落给谁：归属者；有主人的（宝宝、有主人的人机，#1709）谁也不给 */
  private[world] def spoilsTo(c: Claimable & Actor): Option[Player] = claimant(c).filter(_ => c.master.isEmpty)

  /** killer 是最后一下的来源（PK 算谁杀的）；怪的经验和掉落另按归属（Claim）给。 */
  private def kill(target: Actor, killer: Option[ActorId]): Unit =
    target.dead = true
    w.grid.vacate(target) // 尸体不挡路（#1624）
    target.refill = None
    // 魔法盾没有时限（#1970），死了要清掉，不然复活回城还带着
    (StatusKind.Shield :: StatusKind.poisons).foreach(target.statuses.remove)
    w.grid.setAction(target, ActKind.Die, 1200)
    target match
      case m: Monster =>
        w.out.sound(m.cell, Sounds.monster(m.defn.appr, Sounds.MonsterCry.Die))
        m.removeAt = w.now + CorpseMs
        val owner = spoilsTo(m)
        if Watch(m.defn.name) && m.master.isEmpty then
          // 最后一下写背后的玩家，雇佣兵打的写明哪个（#1882）
          val by = killer.flatMap(w.actor).flatMap(w.retinue.lastHit)
          w.out.chronicle(Chronicle.BossSlain(m.defn.name, m.cell, owner.map(_.charName), by, m.spawn.flatMap(w.spawner.nextRefill)))
        owner.foreach { o =>
          killExp(o, m.stats.exp) // 和锁定卡显示的是同一个数（#1890）
          dropLoot(m, o)
        }
        m.claim = None
        w.retinue.release(m).foreach {
          case person: Person => w.justice.petDied(m, person, killer)
          case _: Bot         => ()
        }
        MonsterAi.onDeath(w, m)
      case p: Bot =>
        w.out.sound(p.cell, if p.sex == Sex.Female then Sounds.womDie else Sounds.manDie)
        p.engaged = None
        w.bots.slain(p, killer.flatMap(w.actor))
        w.retinue.release(p): Unit
        w.retinue.mourn(p)
      case p: Person =>
        w.out.sound(p.cell, if p.sex == Sex.Female then Sounds.womDie else Sounds.manDie)
        p.engaged = None
        w.out.tell(p, ServerMsg.Died)
        w.justice.died(p, killer) // 告诉本人死在哪、被谁杀、掉了什么（#1915）
        w.bots.felled(p, killer)
        w.retinue.mourn(p)
      case _: Npc => ()

  /** 不给经验、不掉东西的死（自爆、跟着主人死 Retinue.mourn）。 */
  private[world] def killWithoutReward(a: Actor): Unit =
    a.hp = 0
    a match
      case c: Claimable => c.claim = None
      case _            => ()
    kill(a, None)

  /** 怪物原地复活（僵尸）。 */
  private[world] def reviveMonster(m: Monster): Unit =
    m.dead = false
    m.target = None
    m.removeAt = Millis.zero
    w.grid.occupy(m)

  /** 死了的玩家回城复活：血、蓝回上限的几分之一（world.tsv 的 townReviveHpDiv、townReviveMpDiv）。 */
  private[world] def revivePlayer(p: Player): Unit =
    p.dead = false
    p.hp = math.max(1, p.stats.maxHp / Tuning.current.world(WorldParams.townReviveHpDiv))
    p.mp = p.stats.maxMp / Tuning.current.world(WorldParams.townReviveMpDiv)
    w.grid.setAction(p, ActKind.Stand, 0)
    w.roster.transfer(p, CharacterData.start)

  // ---------------- 经验与掉落 ----------------

  /**
   * 打死怪的经验（照原版 TPlayObject.GainExp，#1220）：同图、活着、离打死怪的人横竖不超过 GroupRules.ShareRange 格的队友
   * （含他自己）不止一人时，经验按人数加成后按等级分；否则他一人全拿。
   * （原版这里把横坐标判了两次、漏判纵坐标，这里横竖都判。）
   */
  private[world] def killExp(killer: Player, exp: Exp): Unit =
    val mates = w.company.mates(killer.charName).toSet
    val near  = w.players.filter(p => mates(p.charName) && !p.dead && p.cell.chebyshev(killer.cell) <= GroupRules.ShareRange).toVector
    GroupRules.share(exp, near.map(_.level)) match
      case Some(parts) => near.zip(parts).foreach(gainExp)
      case None        => gainExp(killer, exp)

  private[world] def gainExp(p: Player, exp: Exp): Unit =
    if exp.value > 0 then
      w.out.notice(p, s"获得经验 ${exp.value}", Tone.Good)
      val before = p.level
      val after  = Leveling.gain(Progress(p.level, p.exp), exp)
      p.level = after.level
      p.exp = after.exp
      if after.level > before then
        recalc(p)
        p.hp = p.stats.maxHp
        p.mp = p.stats.maxMp
        w.out.checkpoint(p)
        (before + 1 to after.level).foreach { lv =>
          w.out.tell(p, ServerMsg.LevelUp(lv))
          w.out.notice(p, s"升级了！现在 $lv 级", Tone.Good)
        }

  /**
   * 死了的玩家或人机把身上、包裹（含快捷栏）的东西每件按 d 的几率撒在脚边（#1543 两者共用）：先身上（按装备位顺序）后包裹逐件掷；
   * 掉了的从身上拿走、身上少了东西重算属性。warden 是掉落保护的归属者（人机的给归属者，玩家被杀的没有）。返回掉了的东西。
   */
  private[world] def shed(v: Player, d: DeathDrop, warden: Option[String]): Vector[ItemInstance] =
    def held(places: Seq[ItemPlace], drops: => Boolean) =
      places.flatMap(place => Inventory.at(v, place).map(place -> _)).filter(_ => drops)
    val worn = held(v.worn.keys.toList.sortBy(_.ordinal).map(ItemPlace.Worn(_)), d.wornDrops)
    val bag  = held(v.bag.indices.map(ItemPlace.Bag(_)) ++ v.belt.indices.map(ItemPlace.Belt(_)), d.bagDrops)
    val lost = worn ++ bag
    lost.foreach { (place, it) =>
      Inventory.put(v, place, None)
      w.dropAt(v.cell, Loot.Item(it), warden)
    }
    if worn.nonEmpty then recalc(v)
    lost.map(_._2).toVector

  /**
   * 按爆率表 drops.tsv 掉落（#1520：怪名 + 死在哪张图 + 物品查表，表里的掉率就是实际概率；金币数量 amount/2 + Random(amount)；装备照原版可能是极品，见 RandomUpgrade）。
   * 先把每行都掷完，物品超过 Rates.maxDropsPerKill 件时只留最稀有的（DropRules.cap，#1241）；金币不占名额。
   * 金币、药和祝福油直接进归属者身上（DropRules.toOwner，#1328、#1389），包裹放不下的和其余物品掉地上。
   */
  private def dropLoot(m: Monster, owner: Player): Unit =
    given Rng = w.rngOf
    spill(mir.tuning.Tuning.current.drops.on(m.defn.name, w.mapId), m.cell, owner, DropRules.cap): Unit

  /**
   * 按爆率表的行（drops.tsv 或人机爆率表 bot-drops.tsv，#1625）掷、给归属者：每行按次数掷，掷中的物品件交给 keep 筛（怪是 DropRules.cap，人机不限件数），
   * 金币、药和祝福油直接进归属者身上，其余（和包裹放不下的）落在 at、带归属者的掉落保护。返回掉出的物品（不含金币）。
   */
  private[world] def spill(lines: List[mir.tuning.DropLine], at: Cell, owner: Player, keep: List[DropRules.Piece] => List[DropRules.Piece])(using
      rng: Rng
  ): Vector[ItemInstance] =
    val warden = Some(owner.charName)
    val hits = DropRules.rolls(lines).filter(l => DropRules.hits(l.odds))
    val (gold, items) = hits.partition(_.isGold)
    val coins = gold.flatMap { d =>
      val g = d.amount / Tuning.current.world(WorldParams.goldDropBaseDiv) + rng.random(d.amount)
      Option.when(g > 0)(Loot.Coins(Gold(g)))
    }
    val pieces = items.flatMap(d => w.catalog.item(d.item).toList.flatMap(DropRules.pieces(d, _)))
    val things = keep(pieces).map { p =>
      val fresh = ItemInstance.fresh(w.newUid(), p.item)
      // 可叠的一叠（#1159）：护身符、药粉的数量是次数（#1213）；不可叠的装备可能是极品
      val inst =
        if ItemKind.stacks(p.item) then Charges.settle(p.item, fresh.copy(count = p.count))
        else RandomUpgrade.monsterDrop(fresh, p.item, w.mapId)
      Loot.Item(inst) -> DropRules.toOwner(p.item)
    }
    (coins.map(_ -> true) ++ things).foreach { (loot, toOwner) =>
      if !(toOwner && PlayerOps.receive(w, owner, loot).isRight) then w.dropAt(at, loot, warden)
    }
    things.toVector.collect { case (Loot.Item(it), _) => it }

  // ---------------- 回血回蓝、血上限 ----------------

  /** 回血回蓝（不超过上限，死了不回）。返回实际回了多少血。 */
  private[world] def heal(a: Actor, hp: Int, mp: Int = 0): Int =
    if a.dead then 0
    else
      val h = math.max(0, math.min(hp, a.maxHp - a.hp))
      a.hp += h
      a match
        case p: Player => p.mp += math.max(0, math.min(mp, p.stats.maxMp - p.mp))
        case _         => ()
      h

  /** 花蓝（放技能、半月）：不会扣成负数。 */
  private[world] def spendMp(p: Player, n: Int): Unit = p.mp = math.max(0, p.mp - n)

  /** 被烧掉魔法值（灭天火，原版 DamageSpell）：只有玩家有魔法值，不会扣成负数。 */
  private[world] def burnMp(a: Actor, n: Int): Unit = a match
    case p: Player if n > 0 => spendMp(p, n)
    case _                  => ()

  /** 换血上限（召唤的宝宝按等级加成、僵尸复活减半、换图带过来的宝宝）：血按 hp 给，默认满血。 */
  private[world] def setMaxHp(m: Monster, max: Int, hp: Option[Int] = None): Unit =
    m.maxHpNow = max
    m.hp = hp.fold(max)(math.min(_, max))

  /** 换一副身板（召唤加成、换图还原）；不给 hp 就是满血。 */
  private[world] def shape(m: Monster, b: PetBody, hp: Option[Int] = None): Unit =
    setMaxHp(m, b.hp, hp)
    m.dc = b.dc
    m.baseAc = b.ac
    m.baseMac = b.mac

  /** 进图时放上存档里的血蓝（重算属性后按上限截；死着下线的，回来时活着）。 */
  private[world] def restore(p: Player, hp: Hp, mp: Mp): Unit =
    p.hp = hp.value
    p.mp = mp.value
    recalc(p)
    if p.hp <= 0 then p.hp = math.max(1, p.stats.maxHp / Tuning.current.world(WorldParams.townReviveHpDiv))

  /** 喝下一瓶普通药：药量攒进血池、蓝池（Refill），按节拍慢慢回。 */
  private[world] def drink(p: Player, hp: Int, mp: Int): Unit =
    pour(p)(x => x.copy(hp = x.hp + hp, mp = x.mp + mp))

  /** 治愈术落到身上：加进待回治疗量（封顶见 SpellRules.addHealing）。 */
  private[world] def mend(a: Actor, amount: Int): Unit =
    pour(a)(x => x.copy(healing = SpellRules.addHealing(x.healing, amount)))

  /** 往待回的池子里加：本来有的接着原来的节拍；本来空的从现在起过一拍才回第一下（原版池空时节拍一直跟着当前时刻走）。 */
  private def pour(a: Actor)(f: Refill.Pools => Refill.Pools): Unit =
    if !a.dead then
      a.refill = a.refill match
        case Some(r) => Some(r.copy(pools = f(r.pools)))
        case None    => Option(f(Refill.Pools.empty)).filterNot(_.isEmpty).map(Refilling(_, w.now + Refill.tickMs(levelOf(a)).toLong))

  /** 待回的血蓝：到点的拍都补上（Refill.step）；回完一拍血满清血池和治疗量、蓝满清蓝池，都空了或死了就没了。 */
  private[world] def tickRefill(a: Actor): Unit =
    @scala.annotation.tailrec def run(r: Refilling): Option[Refilling] =
      if r.next > w.now then Some(r)
      else
        val s = Refill.step(r.pools, levelOf(a), paceOf(a))
        heal(a, s.hp, s.mp): Unit
        val mpFull = a match
          case p: Player => p.mp >= p.stats.maxMp
          case _         => true
        val rest = Refill.settle(s.rest, a.hp >= a.maxHp, mpFull)
        if rest.isEmpty then None else run(Refilling(rest, r.next + Refill.tickMs(levelOf(a)).toLong))
    a.refill = if a.dead then None else a.refill.flatMap(run)

  /** 喝药的人在不在打仗（#1760）；怪和宝宝只有治疗量、没有药池，照战斗中算 */
  private def paceOf(a: Actor): Refill.Pace = a match
    case p: Player => Refill.Pace.of(p.lastFight, w.now, p.stats.maxHp, p.stats.maxMp)
    case _         => Refill.Pace.Fighting

  private def levelOf(a: Actor): Int = a match
    case p: Player  => p.level
    case m: Monster => m.defn.level
    case _: Npc     => 0

  /** 自然回复（规则见 Recovery）：中绿毒时计时一直清零，毒消失后从头计时。 */
  private[world] def regen(a: Actor): Unit =
    recovery(a).filter(_ => !a.dead).foreach { t =>
      if a.statuses.has(StatusKind.GreenPoison) then a.lastRegen = w.now
      else if w.now - a.lastRegen >= t.intervalMs then
        a.lastRegen = w.now
        heal(a, t.hp, t.mp): Unit
    }

  private def recovery(a: Actor): Option[Recovery.Tick] = a match
    case p: Player  => Some(Recovery.player(p.stats))
    case m: Monster =>
      val sinceStruck = m.lastStruck.map(w.now - _)
      Some(m.master match
        case None    => Recovery.monster(m.maxHp, sinceStruck)
        case Some(_) => Recovery.pet(m.maxHp, math.min(sinceStruck.getOrElse(Long.MaxValue), w.now - m.lastAttack)))
    case _: Npc     => None

  /** 重算属性：等级 + 身上装备（持久用完的不算；护身符和毒药不加属性）+ 被动技能 + 自带的（人机按档，#1663）。血蓝按新上限截。 */
  private[world] def recalc(p: Player): Unit =
    val effects = p.worn.values.flatMap { it =>
      w.catalog.item(it.name).filter(d => it.dura > 0 && !d.kind.isInstanceOf[ItemKind.Amulet]).map(ItemEffects.of(_, it))
    }
    def lv(s: Skill): Option[Int] = p.skill(s.id).map(_.level)
    // 魔血套挪蓝上限到血上限、虹魔套齐套加准确：原版在等级、装备都算完后做（#2091）
    val base = BloodSuits.adjust(
      Rules.computeStats(p.job, p.level, effects, PassiveSkills(lv(Skill.OneSword), lv(Skill.SpiritSword), lv(Skill.PowerHit)), p.innate),
      p.worn, w.catalog.item)
    p.stats = base.copy(ac = p.buffedAc(base.ac), mac = p.buffedMac(base.mac), sc = p.buffedSc(base.sc))
    p.hp = math.min(p.hp, p.stats.maxHp)
    p.mp = math.min(p.mp, p.stats.maxMp)
    refreshPets(p)

  /**
   * 宝宝跟着现在的表和主人变，召唤的和诱惑来的同一套（用户 12-02 #1572、#1588 定：尽量一致、跟表走）：
   *  - 形态、行为现查怪物表（monsters.tsv）的那一行（#1586；宝宝身上存的是召出、收服或上次重算那一刻的那行），本领变了的重置本领状态；
   *  - 身板：召唤的按召唤那一刻定下的技能等级和道术上限（`Monster.summoning`）、现在的成长表（pets.tsv）算
   *    （用户 12-09 #1827 定：之后换装、无极真气、升级都不变，推翻 11-28 #1406 的跟着主人现在的道术变）；
   *    诱惑来的就是怪物表那一行的血攻防（#1588：存档里收服时的身板不再定死，旧档上线、换图时被纠正）。
   * 有变化才动：血按比例保留，走路出手节奏重定。属性重算（recalc，含换表后 World.retune）和宝宝跟主人进图时调。
   */
  private[world] def refreshPets(p: Player): Unit =
    w.retinue.petsOf(p).foreach {
      case m if !m.dead =>
        val defn = w.catalog.monster(m.defn.name).getOrElse(m.defn)
        // 召唤的：召唤那一刻定下的加成；诱惑来的：None（就是怪物表那一行）
        val body = m.summoning.fold(PetBody.of(defn))(_.body(defn))
        if body != m.body || defn != m.defn then
          val ratio = m.hp.toDouble / math.max(1, m.maxHp)
          if defn != m.defn then
            val extrasChanged = defn.behavior.extras != m.behavior.extras
            m.morph(defn)
            if extrasChanged then
              given mir.rules.Rng = w.rngOf
              m.extras = m.behavior.extras.flatMap(ExtraState.initial(_, m.defn.name, w.now)).toVector
          MonsterAi.petPace(m)
          shape(m, body, Some(math.max(1, math.round(body.hp * ratio).toInt)))
      case _ => ()
    }
