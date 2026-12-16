package mir.world

import mir.core.*
import mir.model.*
import mir.protocol.Tone
import mir.rules.{HideRing, Rules, SpellRules}
import mir.data.Ward

import scala.collection.mutable

/** 身上的限时状态（中毒、麻痹、战甲、定住、发狂……）和地上持续的法术（火墙、困魔咒光圈）。 */
final class Conditions(w: World):
  private val fields    = mutable.LinkedHashMap.empty[FieldId, Field]
  private var nextField = 1

  // ---------------- 身上的限时状态 ----------------

  /** 加属性的状态到期时的提示（到期要重算属性） */
  private val buffEnds: List[(StatusKind, String)] =
    List(StatusKind.ArmorUp -> "防御力回复正常", StatusKind.MagicArmorUp -> "魔法防御力回复正常", StatusKind.ScUp -> "道术回复正常")

  /** 到期的状态去掉；战甲、幽灵盾、无极真气到期要重算属性（宝宝跟着变回）并提示。 */
  private[world] def expire(a: Actor): Unit =
    val ended = a.statuses.expire(w.now).map(_.status.kind)
    a match
      case p: Player =>
        val notes = buffEnds.collect { case (k, say) if ended.contains(k) => say }
        if notes.nonEmpty then
          w.vitals.recalc(p)
          notes.foreach(w.out.notice(p, _, Tone.System))
      case _ => ()

  /** 隐身着：身上有隐身术的隐身，或戴着隐身戒指（HideRing，#2089：戴着一直隐身、出手不现身）。 */
  private[world] def invisible(a: Actor): Boolean =
    a.statuses.has(StatusKind.Invisible) || (a match
      case p: Player => HideRing.wears(p.worn.values, w.catalog.item)
      case _         => false)

  /** 给对象上一个持续 ms 毫秒的状态（同种覆盖）。 */
  private[world] def addStatus(a: Actor, s: Status, ms: Long): Unit = a.statuses.put(s, w.now + ms)

  /** 给对象上一个没有时限的状态（同种覆盖）：只靠别的条件去掉（魔法盾挡满上限、死亡，#1970）。 */
  private[world] def addLasting(a: Actor, s: Status): Unit = a.statuses.put(s, Millis.never)

  /**
   * 中毒：绿毒 PoisonTickMs 后掉第一次血。已中同种毒再下（#1212）：强度取新旧较大的，持续时间从现在重新算，
   * 下一跳的时刻不变（再下毒不推迟掉血），经验归新下毒的人。
   */
  private[world] def poison(a: Actor, kind: PoisonKind, ms: Long, power: Int, by: ActorId): Boolean =
    val landed = !warded(a, Ward.Poison) && !evaded(a)
    if landed then
      val old = a.statuses.find { case p: Status.Poisoned if p.poison == kind => p }
      val fresh = old.fold(Status.Poisoned(kind, power, w.now + SpellRules.PoisonTickMs, Some(by)))(o =>
        o.copy(power = math.max(o.power, power), by = Some(by)))
      addStatus(a, fresh, ms)
    // 中毒那刻就算挨打：怪改打下毒的人、玩家记下谁下的毒、给人下毒算先动手（原版 RM_POISON，#1513）；
    // 被毒物躲避躲开的也算（下毒这一手已经出了）
    w.actor(by).foreach(w.vitals.assailed(a, _))
    landed

  /**
   * 麻痹（原版 STONE 状态，麻痹戒指、怪的麻痹）：这段时间不能动、挨打不醒；不会把还没到期的缩短。被毒物躲避躲开返回 false。
   * 身上是狮子吼吓住的（挨打就醒）时换成挨打不醒的、到期按这次的算（被吓的那段本来一挨打就没了）。
   */
  private[world] def paralyze(a: Actor, ms: Long): Boolean =
    val landed = !warded(a, Ward.Paralysis) && !evaded(a)
    if landed then
      scaredNow(a).foreach { resume =>
        a.statuses.remove(StatusKind.Paralyzed)
        a.busyUntil = resume
      }
      a.statuses.extend(Status.Paralyzed(), w.now + ms)
      holdUntilAwake(a)
    landed

  /**
   * 狮子吼吓住（#1764）：挨一下打就醒（见 jolt）。吓人算动手（#1775：怪改打吼的人、玩家变灰、被吓的人机/页面还手，同下毒），
   * 被毒物躲避躲开的也算。身上已经有挨打不醒的麻痹时不动它（#1775：原来会把它拉长成挨打不醒的 3–6 秒）；
   * 已经被吓住的不缩短。没吓上（被毒物躲避躲开、免疫、本来就麻痹着）返回 false。
   */
  private[world] def scare(a: Actor, ms: Long, by: Actor): Boolean =
    val took = !hardParalyzed(a) && !warded(a, Ward.Paralysis) && !evaded(a)
    if took then
      val resume = scaredNow(a).getOrElse(a.busyUntil)
      a.statuses.extend(Status.Paralyzed(Some(resume)), w.now + ms)
      holdUntilAwake(a)
    w.vitals.assailed(a, by)
    took

  /** 被狮子吼吓住的：被吓前本来忙到的时刻 */
  private def scaredNow(a: Actor): Option[Millis] = a.statuses.find { case Status.Paralyzed(Some(t)) => t }

  private def hardParalyzed(a: Actor): Boolean = a.statuses.find { case Status.Paralyzed(None) => () }.isDefined

  /** 麻痹到期前什么也做不了 */
  private def holdUntilAwake(a: Actor): Unit =
    a.statuses.until(StatusKind.Paralyzed).foreach(u => if a.busyUntil < u then a.busyUntil = u)

  /**
   * 寒冰掌减速（#1773）：持续 ms 毫秒，期间走跑一步变慢；再中一次从现在重新计时、不叠加。只上玩家（含人机），类型上就不收怪。
   * 不掷毒物躲避（不是中毒、麻痹一类，官服也没说能躲）。正在走的这一步不变，下一步起变慢（Placement.move）。
   */
  private[world] def slow(p: Player, ms: Int): Unit =
    addStatus(p, Status.Slowed, ms.toLong)
    w.out.notice(p, s"你被寒冰掌减速了（${(ms + 999) / 1000} 秒）", Tone.Bad)

  /**
   * 挨了一下打：狮子吼吓住的（挨打就醒的麻痹）当场醒来（GxxM2 收到 RM_STRUCK 时 m_boFastParalysis → 麻痹时间置 1，#1764），
   * 被吓前没做完的动作接着忙完（#1775）。
   */
  private[world] def jolt(a: Actor): Unit =
    scaredNow(a).foreach { resume =>
      a.statuses.remove(StatusKind.Paralyzed)
      a.busyUntil = if resume > w.now then resume else w.now
    }

  /** 怪物表「免疫」列写了的怪上不了这种（#1759 火龙神）；不掀毒物躲避的骰子 */
  private[world] def warded(a: Actor, ward: Ward): Boolean = a match
    case m: Monster => m.defn.wards(ward)
    case _          => false

  /** 毒物躲避（#1688）：中毒、麻痹前按目标点数判一次（Rules.evadesPoison），躲开的玩家收到提示 */
  private def evaded(a: Actor): Boolean =
    val dodged = Rules.evadesPoison(a.poisonAvoid)(using w.rngOf)
    a match
      case p: Player if dodged => w.out.notice(p, "毒物躲避：躲开了中毒/麻痹", Tone.Good)
      case _                   => ()
    dodged

  /** 给对象加上神圣战甲术或幽灵盾；再放一次不会把还没到期的时间缩短。 */
  private[world] def defenceUp(a: Actor, magic: Boolean, amount: Int, secs: Int): Unit =
    a.statuses.extend(if magic then Status.MagicArmorUp(amount) else Status.ArmorUp(amount), w.now + secs * 1000L)
    a match
      case p: Player =>
        w.vitals.recalc(p)
        w.out.notice(p, s"${if magic then "魔法防御" else "防御"}上限 +$amount，$secs 秒", Tone.Good)
      case _ => ()

  /**
   * 无极真气（#1766）：按没加真气时的道术掷加多少（GxxM2 AbilityUp 先减掉身上那份再算），道术上限 +那么多；
   * 还在生效时再放整个换成新的。重算属性，召唤的宝宝跟着变（Vitals.refreshPets）。
   */
  private[world] def ultEnhance(p: Player, level: Int)(using mir.rules.Rng): Unit =
    if p.statuses.has(StatusKind.ScUp) then
      p.statuses.remove(StatusKind.ScUp)
      w.vitals.recalc(p)
    val amount = SpellRules.ultEnhancerAmount(level, p.stats.sc, p.stats.luck)
    val ms     = SpellRules.ultEnhancerMs(level)
    addStatus(p, Status.ScUp(amount), ms.toLong)
    w.vitals.recalc(p)
    w.out.notice(p, s"道术上限 +$amount，${ms / 1000} 秒", Tone.Good)

  /** 怪物被定住 / 发狂。 */
  private[world] def seize(m: Monster, secs: Int): Unit =
    addStatus(m, Status.Seized, secs * 1000L)
    m.target = None

  private[world] def enrage(m: Monster, secs: Int): Unit =
    addStatus(m, Status.Crazy, secs * 1000L)
    m.target = None

  // ---------------- 地上持续的法术 ----------------

  def activeFields: Iterable[Field] = fields.values

  /** 放一格地上法术；这格已有的不重叠（原版 GetEvent == null 才放）。放了返回 true。 */
  private[world] def addField(cell: Cell, effect: FieldEffect, ms: Long): Boolean =
    if !w.terrain.inside(cell) || fields.valuesIterator.exists(_.cell == cell) then false
    else
      val f = Field(FieldId(nextField), cell, effect, w.now + ms, w.now)
      nextField += 1
      fields(f.id) = f
      true

  /**
   * 走/跑一步落在有火的格上，当场按那格火的威力烧一下（#1724，原版 ObjBase.pas TBaseObject.Walk 踩 OS_EVENTOBJECT
   * 且 IsProperTarget 就 RM_MAGSTRUCK_MINE）：不带冷却，在火里每走一步烧一下；跑只看落脚那格（原版 RunTo 走完两格才 Walk）；
   * 被推、瞬移不算。和每 3 秒那一跳互不影响；放火的人不在了不烧（原版 m_OwnBaseObject 为空不判）。
   */
  private[world] def trodden(a: Actor): Unit =
    fields.valuesIterator.find(f => f.cell == a.cell && w.now < f.until).map(_.effect).foreach {
      case FieldEffect.Fire(owner, damage) =>
        w.actor(owner).foreach(o => w.vitals.strike(Some(o), a, Blow(Defence.MagicArmor, damage, staggers = false)): Unit)
      case FieldEffect.HolyCurtain => ()
    }

  /** 到期的去掉；火墙每 3 秒烧一次站在上面的敌人（放下就烧第一次，按魔防减，经验归放火的人）。 */
  private[world] def tickFields(): Unit =
    fields.values.toVector.foreach { f =>
      if w.now >= f.until then fields.remove(f.id): Unit
      else
        f.effect match
          case FieldEffect.Fire(owner, damage) if w.now >= f.nextBurn =>
            fields(f.id) = f.copy(nextBurn = w.now + SpellRules.FireWallTickMs)
            for
              o <- w.actor(owner)
              t <- w.occupants(f.cell)
            do w.vitals.strike(Some(o), t, Blow(Defence.MagicArmor, damage, staggers = false)): Unit
          case _ => ()
    }
