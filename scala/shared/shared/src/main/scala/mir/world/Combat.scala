package mir.world

import mir.core.*
import mir.model.*
import mir.protocol.{Anchor, RefuseKind, Tone}
import mir.rules.{BloodSuits, Durability, FastTrain, Pace, Paralysis, Rates, Rng, Rules, SwordRules}
import mir.model.Skill
import mir.world.skills.{Amulets, Effect, SkillHandlers, SpellCtx}
import mir.rules.SkillCost

/** 一个操作的结果：做了；在忙（冷却、上个动作没做完，不用提示）；不行（告诉玩家原因，kind 分缺东西和别的）。 */
enum Outcome:
  case Done
  case Busy
  case Refused(why: String, kind: RefuseKind = RefuseKind.Other)

/** 技能的目标：一格，和格上被选中的对象（可没有）。 */
final case class SpellTarget(cell: Cell, actor: Option[Actor])

/**
 * 玩家的攻击与技能结算。公式出处：ref/Mir176 PlayObject.Attack.cs（剑术）、MagicManager.cs（魔法）。
 * 各技能自己的施放效果在 mir.world.skills（按技能注册的处理器），这里只做共通的扣蓝、冷却、施法动作、熟练度。
 */
object Combat:
  import Sounds.SpellPhase

  /** 出手（攻击、放技能）就现身。 */
  private def reveal(w: World, p: Player): Unit =
    p.statuses.remove(StatusKind.Invisible): Unit

  // ---------------- 技能熟练度 ----------------

  /** 练技能：熟练度够了且人物等级够了就升级（最高 3 级）。戴技巧项链时 amount 乘倍数（FastTrain，#2090）。 */
  def train(w: World, p: Player, id: SkillId, amount: Int): Unit =
    for
      i   <- Some(p.skills.indexWhere(_.id == id)).filter(_ >= 0)
      s    = p.skills(i)
      d   <- w.catalog.skill(id)
      if s.level < Skill.MaxLevel && p.level >= d.needLevel(s.level)
    do
      val trained = s.train + FastTrain.gain(amount, p.worn.values, w.catalog.item)
      if trained >= Rates.trainNeed(d, s.level) then
        p.skills(i) = s.copy(level = s.level + 1, train = 0)
        w.vitals.recalc(p)
        w.out.notice(p, s"${d.name} 升到 ${s.level + 1} 级", Tone.Good)
      else p.skills(i) = s.copy(train = trained)

  // ---------------- 普通攻击与剑术 ----------------

  /** 朝某方向普通攻击（含战士剑术）。早到 slack 毫秒以内也算。 */
  def attack(w: World, p: Player, dir: Dir, slack: Int = 0): Outcome =
    if p.dead then Outcome.Refused("你已经死了")
    else if w.now + slack < p.busyUntil then Outcome.Busy
    else
      w.grid.face(p, dir)
      // 有人穿怪站在怪身上时一格叠着几个：先挑能打的
      val front  = w.occupants(p.cell.step(dir))
      val target = front.find(w.canAttack(p, _)).orElse(front.headOption)
      if target.isEmpty && w.quarry.facesRock(p, dir) then dig(w, p, dir)
      else swing(w, p, dir, target)
      reveal(w, p)
      Outcome.Done

  /** 拿鹤嘴锄朝矿壁挥（原版 CM_HEAVYHIT 挖矿：只出重击动作，不算剑术）。 */
  private def dig(w: World, p: Player, dir: Dir): Unit =
    w.grid.setAction(p, ActKind.Heavy, Pace.HitAnimMs)
    p.busyFor(w.now, Pace.hitBusyMs(p.stats.hitInterval))
    w.out.sound(p.cell, Sounds.weaponSwing(w.vitals.weaponShape(p)))
    w.quarry.dig(p, dir)

  /**
   * 这一刀用哪种剑术。逐日剑法蓄好了、面前一条线上（sunLine）有能打的就出逐日，比烈火先（官服资料「会优先释放逐日剑法」，#1764）。
   * 贴身（正前方有能打的）照原版 AttackTarget：烈火 > 攻杀 > 半月 > 刺杀。
   * 正前方没能打的（锁定隔一格的怪按刺杀距离出刀，#1444）照原版对空挥刀：烈火、攻杀不出（留给下一刀），
   * 半月只在它砍得到的格子里有能打的才出，否则按刺杀出（#1514）。
   */
  private def styleOf(w: World, p: Player, dir: Dir, target: Option[Actor]): HitStyle =
    val engaged  = target.exists(w.canAttack(p, _))
    val wideCan  = p.knows(Skill.WideHit) && p.mp >= SwordRules.WideHitMp
    def flanked  = wideReach(w, p, dir).exists(w.canAttack(p, _))
    if p.sunReady && sunLine(w, p, dir).nonEmpty then HitStyle.Sun
    else if engaged && p.fireReady then HitStyle.Fire
    else if engaged && p.powerHitReady && p.knows(Skill.PowerHit) then HitStyle.Power
    else if wideCan && (if engaged then p.wideHitOn || smartWide(w, p, dir) else p.wideHitOn && flanked) then HitStyle.Wide
    else if p.longHitOn && p.knows(Skill.LongHit) then HitStyle.Long
    else HitStyle.Normal

  private def swing(w: World, p: Player, dir: Dir, target: Option[Actor]): Unit =
    val style = styleOf(w, p, dir, target)
    w.grid.setAction(p, if style == HitStyle.Normal then ActKind.Attack else ActKind.Heavy, Pace.HitAnimMs, hit = Some(style))
    p.busyFor(w.now, Pace.hitBusyMs(p.stats.hitInterval))
    // 逐日只响逐日的音效、不叠挥刀声（GxxM2 客户端，#1775）
    if style != HitStyle.Sun then w.out.sound(p.cell, Sounds.weaponSwing(w.vitals.weaponShape(p)))
    val styleSound = style match
      case HitStyle.Power  => Some(if p.sex == Sex.Female then Sounds.yedoWoman else Sounds.yedoMan)
      case HitStyle.Wide   => Some(Sounds.wideHit)
      case HitStyle.Fire   => Some(Sounds.fireHit)
      case HitStyle.Sun    => Some(if p.sex == Sex.Female then Sounds.sunSwordWoman else Sounds.sunSwordMan)
      case HitStyle.Long   => Option.when(target.isDefined)(Sounds.longHit)
      case HitStyle.Normal => None
    styleSound.foreach(w.out.sound(p.cell, _))
    resolveHit(w, p, dir, style, target)

  /**
   * 智能半月（#1273，设置开关）：半月关着时，这一刀半月砍得到的格子（wideReach，内置表是身边一圈 8 格）里的野怪够 SwordRules.SmartWideHitMin 只就用半月。
   * 只数野怪（不数玩家、宝宝），免得 PK 规则下为了旁边的人自动出半月误伤；埋在地下、石像状态的不数。
   * 只在正前方有能打的目标时才看（由 styleOf 管，#1444：锁定隔一格的怪按刺杀距离出刀，被半月抢了就挥空，该出刺杀）。
   */
  private def smartWide(w: World, p: Player, dir: Dir): Boolean =
    p.settings.smartWideHit && wideReach(w, p, dir)
      .count {
        case m: Monster => m.master.isEmpty && m.cover == Cover.Open && w.isEnemy(p, m)
        case _          => false
      } >= SwordRules.SmartWideHitMin

  /**
   * 朝 dir 出一招逐日剑法打得到的：面前第 1 到 SwordRules.SunReach 格上的，和第几格。贴身那格和普通一刀一样认能打的（canAttack，
   * 亲手打守卫也算），后面几格和刺杀、半月波及的一样只打 harms 的（安全区停战的不算，线上没人就不出逐日）。不看墙（GxxM2 SkillSWordAttack 沿方向取格子、不判地形）。
   */
  private[world] def sunLine(w: World, p: Player, dir: Dir): Vector[(Actor, Int)] =
    (1 to SwordRules.SunReach).toVector.flatMap { n =>
      val ok: Actor => Boolean = if n == 1 then w.canAttack(p, _) else w.harms(p, _)
      w.occupants(p.cell.step(dir, n)).filter(ok).map(_ -> n)
    }

  /** 朝 dir 砍一刀半月砍得到的格子上站着的（人机、智能半月判断开不开都数这个，和实际砍到的格子一致，#1586） */
  private[world] def wideReach(w: World, p: Player, dir: Dir): Iterator[Actor] =
    SwordRules.wideReach(dir).iterator.flatMap(d => w.occupants(p.cell.step(d)))

  /**
   * 一刀：扣防御（刺杀隔一格的那下不扣）。aim 是判命中用的准确，None 必中
   * （本服改：烈火那一刀必中，用户 11-30 #1473；原版烈火照样判准确/敏捷）。
   */
  private def physicalHit(w: World, p: Player, t: Actor, power: Int, ignoreArmor: Boolean, aim: Option[Int]): StrikeResult =
    w.vitals.strike(Some(p), t, Blow(if ignoreArmor then Defence.Pierce else Defence.Armor, power, accuracy = aim))

  private def resolveHit(w: World, p: Player, dir: Dir, style: HitStyle, target: Option[Actor]): Unit =
    given rng: Rng = w.rngOf
    var power = Rules.meleePower(p.stats.dc, p.stats.luck)
    style match
      case HitStyle.Power =>
        power = SwordRules.powerHitPower(power, p.skillLevel(Skill.PowerHit))
        p.powerHitReady = false
      case HitStyle.Fire =>
        power = SwordRules.firePower(power, p.skillLevel(Skill.FireSword))
        p.fireReady = false
        if target.isDefined then train(w, p, Skill.FireSword.id, 1)
      case HitStyle.Wide => w.vitals.spendMp(p, SwordRules.WideHitMp)
      case HitStyle.Sun  => p.sunReady = false
      case _             => ()
    val aim = Some(p.stats.hit)
    // 逐日打一条线，下面对正前方那一下不再打（贴身那格在线上已经打了）
    val sunHits   = Option.when(style == HitStyle.Sun)(sunHit(w, p, dir, power))
    val struckSun = sunHits.map(_.nonEmpty)
    // 逐日的主目标：锁定的在线上就是它，否则是线上最近的（#1775 麻痹戒指对它判）
    sunHits.flatMap(hits => hits.find((t, _) => target.exists(_.id == t.id)).orElse(hits.headOption))
      .foreach((t, result) => strikeRings(w, p, t, result))
    target.filter(_ => struckSun.isEmpty).foreach { t =>
      strikeRings(w, p, t, physicalHit(w, p, t, power, ignoreArmor = false, aim.filter(_ => style != HitStyle.Fire)))
    }
    if style == HitStyle.Long then
      // 刺杀：隔一格的目标威力按等级打折、不扣防御（SkillAttackDamage + AttackDirect）
      val lp = SwordRules.longPower(power, p.skillLevel(Skill.LongHit))
      w.occupants(p.cell.step(dir, 2)).filter(w.harms(p, _)).foreach { t2 =>
        if lp > 0 then physicalHit(w, p, t2, lp, ignoreArmor = true, aim): Unit
        train(w, p, Skill.LongHit.id, 1)
      }
    if style == HitStyle.Wide then
      // 半月：身边一圈（除了正前方）都打到（哪几个方向、先后在 skills.tsv 的 wideHitTurns）
      val pw = SwordRules.widePower(power, p.skillLevel(Skill.WideHit))
      SwordRules.wideFlanks(dir).foreach { d =>
        w.occupants(p.cell.step(d)).filter(w.harms(p, _)).foreach(physicalHit(w, p, _, pw, ignoreArmor = false, aim): Unit)
      }
      train(w, p, Skill.WideHit.id, 1)
    // 练剑术、攻杀计数（PlayObject.Attack.cs:360、943）
    if target.exists(w.canAttack(p, _)) then
      List(Skill.OneSword, Skill.SpiritSword).filter(p.knows).foreach(s => train(w, p, s.id, Rates.trainGain))
    val hasWeapon = p.worn.contains(EquipSlot.Weapon)
    p.skill(Skill.PowerHit.id).filter(_ => hasWeapon).foreach { ph =>
      if style == HitStyle.Power then train(w, p, Skill.PowerHit.id, 1)
      if p.powerHitCount <= 0 then
        p.powerHitCount = SwordRules.powerHitEvery(ph.level)
        p.powerHitPoint = rng.random(p.powerHitCount)
      p.powerHitCount -= 1
      if p.powerHitCount == p.powerHitPoint then p.powerHitReady = true
    }
    p.worn.get(EquipSlot.Weapon).foreach { wpn =>
      val strength = wpn.bonus.fold(0)(_.strength)
      val wear     = if struckSun.getOrElse(target.isDefined) && Durability.weaponWears(strength) then Durability.WeaponWearPerHit else 0
      if wear > 0 then p.worn(EquipSlot.Weapon) = wpn.copy(dura = math.max(0, wpn.dura - wear))
    }

  /**
   * 逐日剑法出招（#1764，GxxM2 SkillSWordAttack）：面前一条线上每个能打的挨一下，威力按第几格打折（SwordRules.sunPower），扣防御。
   * 本服和烈火一样必中（用户 11-30 #1473 定烈火必中；GxxM2 这几下走 DirectAttack 也不判准确）。打到了就涨一点熟练度。返回挨了的和各自的结果（按远近）。
   */
  private def sunHit(w: World, p: Player, dir: Dir, power: Int): Vector[(Actor, StrikeResult)] =
    val lv   = p.skillLevel(Skill.SunSword)
    val line = sunLine(w, p, dir)
    val hits = line.map((t, n) => t -> physicalHit(w, p, t, SwordRules.sunPower(power, lv, n), ignoreArmor = false, aim = None))
    if line.nonEmpty then train(w, p, Skill.SunSword.id, 1)
    hits

  /**
   * 砍中主目标、砍出伤害后身上首饰的本领（原版 AttackSuccess 同一段）：麻痹戒指（#1570）判麻不麻；
   * 虹魔套（#2091）按过了魔法盾后打掉的血吸血（对方被砍死也回，原版同）。
   */
  private def strikeRings(w: World, p: Player, t: Actor, result: StrikeResult)(using Rng): Unit = result match
    case StrikeResult.Wounded(_, taken) =>
      if !t.dead && Paralysis.wears(p.worn.values, w.catalog.item) && Paralysis.strikes then MonsterAi.paralyze(w, t, Paralysis.ms)
      val suck = BloodSuits.suck(taken, BloodSuits.suckPctOf(p.worn, w.catalog.item))
      if suck > 0 then w.vitals.heal(p, suck): Unit
    case _ => ()

  // ---------------- 技能 ----------------

  /**
   * 放得出 skill：学会了、蓝够、要的护符带着（Skill.reagent）；不看冷却、施法间隔和目标。
   * 人机兜底判「攻击魔法都放不了了、走上去砍」用（#1737：原来只看蓝，道士没符时站桩）。
   */
  def affordable(w: World, p: Player, skill: Skill): Boolean =
    (for
      s <- p.skill(skill.id)
      d <- w.catalog.skill(skill.id)
    yield p.mp >= SkillCost.mana(d, s.level) && stocked(w, p, skill)).getOrElse(false)

  /** 这个技能要的护符（Skill.reagent，#1747 起只这一处）身上带着；不要护符的总是带着 */
  private def stocked(w: World, p: Player, skill: Skill): Boolean = skill.reagent.forall(Amulets.stocked(w, p, _))

  /** 放技能：查表找到技能的处理器施放；成功则按技能的用法扣蓝、冷却、进施法动作、加熟练度。早到 slack 毫秒以内也算。 */
  def cast(w: World, p: Player, skillId: SkillId, tgt: SpellTarget, slack: Int = 0): Outcome =
    given rng: Rng = w.rngOf
    (p.skill(skillId), w.catalog.skill(skillId)) match
      case (Some(s), Some(d)) =>
        Skill.of(skillId) match
          case None => Outcome.Refused("这个技能还没做")
          case Some(skill) =>
            if p.dead then Outcome.Refused("你已经死了")
            // 冷却和「忙到」一样容忍早到 slack 毫秒，下一次冷却从原来的到期时刻接着算，提前量不累积（#1321）
            else if w.now + slack < p.busyUntil || w.now + slack < p.spellUntil || p.cooldown.get(skillId).exists(_ > w.now + slack) then
              Outcome.Busy
            else
              val cost = SkillCost.mana(d, s.level)
              if p.mp < cost then Outcome.Refused("魔法值不够", RefuseKind.Shortage)
              else if !stocked(w, p, skill) then Outcome.Refused(skill.reagent.fold("")(Amulets.lacking), RefuseKind.Shortage)
              else
                val t = tgt.actor.filter(a => !a.dead && w.actor(a.id).contains(a))
                t.map(_.cell).orElse(Option.when(tgt.cell != p.cell)(tgt.cell)).foreach(c => w.grid.face(p, p.cell.dirTo(c)))
                val handler = SkillHandlers.of(skill)
                def paid(): Unit =
                  if skill.costsMana then w.vitals.spendMp(p, cost)
                  SkillCost.cooldownMs(skill, d, p.stats.skillCutPct).foreach { ms =>
                    val from = p.cooldown.get(skillId).filter(_ > w.now).getOrElse(w.now)
                    p.cooldown(skillId) = from + ms
                  }
                handler.cast(SpellCtx(w, p, skill, s, d, t, tgt.cell)) match
                  case e @ (Effect.Cast | Effect.Spent) =>
                    paid()
                    w.out.sound(p.cell, Sounds.magic(skillId, SpellPhase.Start))
                    handler.castFx.foreach(f => w.out.effect(f.lib, f.start, f.frames, f.frameTime, Anchor.OnActor(p.id)))
                    w.grid.setAction(p, ActKind.Spell, Pace.SpellAnimMs, spellEffect = Some(d.effect))
                    p.busyFor(w.now, Pace.SpellAnimMs)
                    p.spellUntil = (if p.spellUntil > w.now then p.spellUntil else w.now) + p.stats.spellInterval
                    if e == Effect.Cast then train(w, p, skillId, Rates.trainGain)
                    if !handler.keepsInvisible then reveal(w, p)
                    Outcome.Done
                  case Effect.Acted(trained) =>
                    paid()
                    if trained then train(w, p, skillId, Rates.trainGain)
                    reveal(w, p)
                    Outcome.Done
                  case Effect.Instant =>
                    paid()
                    Outcome.Done
                  case Effect.Fail(why, kind) => Outcome.Refused(why, kind)
      case _ => Outcome.Refused("还没学会")

  def setSword(w: World, p: Player, art: mir.protocol.SwordArt, on: Boolean): Unit = art match
    case mir.protocol.SwordArt.WideHit =>
      p.wideHitOn = on
      w.out.notice(p, if on then "开启半月弯刀" else "关闭半月弯刀", Tone.System)
    case mir.protocol.SwordArt.LongHit =>
      p.longHitOn = on
      w.out.notice(p, if on then "开启刺杀剑术" else "关闭刺杀剑术", Tone.System)
