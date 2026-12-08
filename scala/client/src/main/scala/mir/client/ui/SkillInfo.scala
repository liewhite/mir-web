package mir.client.ui

import mir.core.{MonsterName, SkillId}
import mir.data.{Catalog, SkillDef}
import mir.model.{LearnedSkill, PetBreed, PoisonKind}
import mir.protocol.SelfStats
import mir.rules.{Odds, Pace, Rates, Refill, Rng, SpellRules, SwordRules}
import mir.model.{Skill, SkillUse}
import mir.tuning.{StatGrowth, SummonGrowth, Tuning, Versus}

import scala.collection.mutable
import mir.rules.SkillCost

/**
 * 技能说明（#1165）：每级的具体数值。所有数都由 shared 的规则函数现算（SpellRules、SwordRules、Skill），
 * 不另抄公式：
 *   - 区间：同一个公式分别喂「每次取最小」「每次取最大」的随机数（Rng.lowest / Rng.highest）得出上下限；
 *   - 概率：Odds 把每种随机取值都走一遍，得出精确概率。
 * 用到人物当前的魔法、道术、攻击、等级，所以说明随装备和等级变。
 *
 * 排版（#1295）：一件事一行，每行尽量不超过说明框宽（约 26 个汉字），不靠自动折行；
 * 顺序是 标题 / 耗魔法与冷却 / 当前等级的效果（算法、附注用灰字）/ 各级对照（每级一行，当前级绿字）/ 熟练度 / 操作提示。
 */
object SkillInfo:
  /** 诱惑之光说明里「血越多越难收」举例的血量（只是拿来算给人看的样本，不是规则；低于 TameFlatBelowHp 或超过诱惑血量上限的不列） */
  val TameSampleHp: List[Int] = List(500, 1000)
  /** 说明里一行最多几个字（说明框约 26 个汉字宽，留一点余量） */
  private val LineChars = 24

  /** 一串名字接在 head 后面、用「、」隔开，超过 LineChars 就换行（新行前面空一格）；名单空时没有行。 */
  def wrapNames(head: String, names: List[String]): List[String] =
    names.foldLeft(List.empty[String]) {
      case (Nil, n)                                                  => List(head + n)
      case (cur :: done, n) if cur.length + n.length + 1 <= LineChars => (cur + "、" + n) :: done
      case (cur :: done, n)                                          => ("　" + n) :: (cur + "、") :: done
    }.reverse

  private def lo(f: Rng => Int): Int = f(Rng.lowest)
  private def hi(f: Rng => Int): Int = f(Rng.highest)
  private def span(f: Rng => Int): String =
    val (a, b) = (lo(f), hi(f))
    if a == b then s"$a" else s"$a-$b"
  /** 百分比，最多一位小数（整数不带 .0）。 */
  private def pct(p: Double): String =
    val v = math.round(p * 1000) / 10.0
    if v == math.rint(v) then s"${v.toLong}%" else s"$v%"
  private def chance(f: Rng => Boolean): String = Odds.chance()(f).fold("未算出")(pct)
  private def sec(ms: Int): String = if ms % 1000 == 0 then s"${ms / 1000} 秒" else s"${BigDecimal(ms) / 1000} 秒"
  private def range(a: Int, b: Int): String = if a == b then s"$a" else s"$a-$b"

  /** 技能伤害比例表的类别在说明里怎么写 */
  private[ui] def versusName(v: Versus): String = v match
    case Versus.Common => "普通怪"
    case Versus.Undead => "不死系（骷髅、僵尸等）"
    case Versus.Animal => "鸡鹿羊狼"
    case Versus.Human  => "人物"

  /** 正文（白字）与附注（灰字：算法、限制、补充说明） */
  private def say(s: String): Line  = Line(s)
  private def note(s: String): Line = Line(s, Tint.Dim)

  private val Levels = 0 to 3

  /** 一个技能的说明：标题、耗蓝冷却、当前等级的效果、各级对照、熟练度。算一次要走很多随机分支，按输入缓存。 */
  def lines(catalog: Catalog, d: SkillDef, ls: LearnedSkill, me: SelfStats): List[Line] =
    // 换了数值表（#1452）就作废全部缓存
    if cachedFor ne Tuning.current then
      cache.clear()
      cachedFor = Tuning.current
    cache.getOrElseUpdate((d.id, ls, me.level, me.stats), {
      if cache.size > 64 then cache.clear()
      build(catalog, d, ls, me)
    })

  private val cache = mutable.HashMap.empty[(SkillId, LearnedSkill, Int, mir.rules.Stats), List[Line]]
  private var cachedFor: mir.tuning.Tables = Tuning.current

  private def build(catalog: Catalog, d: SkillDef, ls: LearnedSkill, me: SelfStats): List[Line] =
    val skill = Skill.of(d.id)
    val k     = Kit(catalog, d, me)
    val lv    = ls.level
    val title = Line(s"${d.name}　${lv} 级　${d.job.label}", Tint.Title)
    // 主动技能各级耗魔法不同时放进各级对照，这里只写当前级
    val perLevelMana = skill.map(_.use) match
      case Some(SkillUse.Passive) | Some(SkillUse.Toggle) => None
      case _ => Some(Levels.map(l => SkillCost.mana(d, l))).filter(_.distinct.size > 1)
    val cost = skill.map(_.use) match
      case Some(SkillUse.Passive) => note("被动技能：学会就一直生效，不用放")
      case Some(SkillUse.Toggle)  => note("开关技能：按一下开、再按一下关，开关不耗魔法")
      case _ =>
        val cd = skill.flatMap(SkillCost.cooldownMs(_, d, me.stats.skillCutPct)).fold("")(ms => s"，放完 ${sec(ms)}后才能再放")
        say(s"耗魔法 ${SkillCost.mana(d, lv)}$cd")
    val now = skill.fold(List(note("这个技能还没做，放不出来")))(k.effect(_, lv))
    val headline = skill.flatMap(k.headline)
    val table =
      if headline.isEmpty && perLevelMana.isEmpty then Nil
      else
        Levels.toList.map { l =>
          val parts = perLevelMana.map(mp => s"耗魔法 ${mp(l)}").toList ++ headline.map(_(l))
          Line(s"$l 级：${parts.mkString("，")}", if l == lv then Tint.Good else Tint.Dim)
        }
    val train =
      if lv < 3 then
        List(
          say(s"熟练度 ${ls.train}/${Rates.trainNeed(d, lv)}，升 ${lv + 1} 级要人物 ${d.needLevel(lv)} 级"),
          note(s"各级要熟练度 ${(0 to 2).map(Rates.trainNeed(d, _)).mkString("/")}（已按原版的 1/${Rates.skillTrain}）")
        )
      else List(note("已练满 3 级"))
    val key = Option.unless(Skill.isPassive(d.id))(note("点图标设置 F1-F8 快捷键；技能环上长按看说明"))
    title :: cost :: now ++ table ++ train ++ key

  /** 一个技能在某个等级的效果（effect），和放进各级对照的那个关键数（headline，没有就不列）。 */
  private final case class Kit(catalog: Catalog, d: SkillDef, me: SelfStats):
    private val s  = me.stats
    private val mc = s.mc
    private val sc = s.sc
    private val L  = me.level
    private val R  = SpellRules.CastRange
    /** 说明只列威力区间：幸运只让打出上限的机会变大、不改区间，按 0 算（否则取下限时会被幸运改成上限） */
    private val rangeLuck = 0

    private def mcDmg(l: Int)          = span(r => SpellRules.mcDamage(d, l, mc, rangeLuck)(using r))
    /** 打某类对象的威力（乘技能伤害比例表，#1452） */
    private def mcVs(l: Int)(vs: Versus) = span(r => SpellRules.versus(d, vs, SpellRules.mcDamage(d, l, mc, rangeLuck)(using r)))
    private def scVs(l: Int)(vs: Versus) = span(r => SpellRules.versus(d, vs, SpellRules.scDamage(d, l, sc, rangeLuck)(using r)))
    /** 这个技能不是 100% 的类别，同一比例的合成一组（按表的横轴顺序） */
    private val vsGroups: List[(Int, List[Versus])] =
      val sp = Tuning.current.spellVs.specials(d.name)
      sp.map(_._2).distinct.map(p => p -> sp.collect { case (v, `p`) => v })
    /** 各级对照里的简写：「（不死 30-45）」，全是 100% 时为空 */
    private def vsBrief(dmg: Versus => String): String =
      if vsGroups.isEmpty then "" else vsGroups.map((_, vs) => s"${vs.map(_.label).mkString("、")} ${dmg(vs.head)}").mkString("（", "，", "）")
    /** 当前级效果里一组一行：「打不死系（骷髅、僵尸等）×1.5：30-45」 */
    private def vsSay(dmg: Versus => String): List[Line] =
      vsGroups.map((p, vs) => say(s"打${vs.map(SkillInfo.versusName).mkString("、")} ×${StatGrowth.ratio(p * 10)}：${dmg(vs.head)}"))
    private def scDmg(l: Int)          = span(r => SpellRules.scDamage(d, l, sc, rangeLuck)(using r))
    private def biteDmg(l: Int)        = span(r => SpellRules.bloodBiteDamage(d, l, sc, rangeLuck)(using r))
    private def biteVs(l: Int)(vs: Versus) = span(r => SpellRules.versus(d, vs, SpellRules.bloodBiteDamage(d, l, sc, rangeLuck)(using r)))
    private def biteHeal(l: Int)       = span(r => SpellRules.bloodBiteHeal(SpellRules.bloodBiteDamage(d, l, sc, rangeLuck)(using r)))
    /** 无极真气加多少道术（按界面上现在的道术算；真气正开着时它是加过的，会偏大） */
    private def ultUp(l: Int)          = span(r => SpellRules.ultEnhancerAmount(l, sc, rangeLuck)(using r))
    private def heal(l: Int)           = span(r => SpellRules.heal(d, l, sc, rangeLuck)(using r))
    private def poisonSecs(l: Int, k: PoisonKind)  = span(r => SpellRules.poisonDose(d, l, sc, k)(using r).secs)
    private def poisonPower(l: Int, k: PoisonKind) = span(r => SpellRules.poisonDose(d, l, sc, k)(using r).power)
    private val armor                  = "，再减目标魔防"
    /** 「选中的自己人周围 w×w 格」这类范围 */
    private def around(radius: Int)    = s"选中的自己人（没选就是自己）周围 ${radius * 2 + 1}×${radius * 2 + 1} 格"
    /** 治愈术、群体治疗术怎么回（SpellRules 的回血池规则） */
    private val healingNotes = Refill.fastestLevel.fold(
      List(note(s"不是一下回满：每 ${Refill.tickMs(1) / 1000.0} 秒回 ${Refill.healingPerTick} 点"))
    )(fast =>
      note(s"不是一下回满：$fast 级以上每 ${Refill.tickMs(fast) / 1000.0} 秒回 ${Refill.healingPerTick} 点") ::
        Option.when(fast > 1)(note(s"等级越低回得越慢（1 级 ${Refill.tickMs(1) / 1000.0} 秒回一次）")).toList
    ) ++ List(
      note(s"连放几次会累加，最多攒 ${SpellRules.HealingPoolCap} 点；血满了就作废"),
      note("满血的目标放了不涨熟练度")
    )
    private def melee(f: Int => Int)   = range(f(s.dc.lo), f(s.dc.hi))
    private def widePct(l: Int)        = pct(SwordRules.wideShare(l))

    /** 诱惑一次各结果的概率：先按 tameChance 收服，没收服再走原版流程（流程里的收服算没反应）。 */
    private def tameOdds(l: Int): Option[Map[String, Double]] =
      val t    = SpellRules.TameTarget(SpellRules.TameFlatBelowHp - 1, SpellRules.TameKind.Ordinary)
      val p    = SpellRules.tameChance(l, t)
      val rest = Odds.of()(r => SpellRules.tameOriginal(l, t)(using r) match
        case SpellRules.TameOutcome.Tamed => SpellRules.TameOutcome.NoEffect
        case o                            => o
      )
      rest.map(m => (m.view.mapValues(_ * (1 - p)).toMap + (SpellRules.TameOutcome.Tamed -> p)).toList.groupMapReduce {
        case (SpellRules.TameOutcome.Tamed, _)        => "收服"
        case (SpellRules.TameOutcome.Seized(secs), _) => s"定住 $secs 秒"
        case (SpellRules.TameOutcome.Crazy(_), _)     => "发狂"
        case (SpellRules.TameOutcome.Killed, _)       => "打死"
        case (SpellRules.TameOutcome.NoEffect, _)     => "没反应"
      }(_._2)(_ + _))

    private def tamePct(l: Int, what: String) = tameOdds(l).fold("未算出")(m => pct(m.getOrElse(what, 0.0)))

    private def repelOdds(l: Int, below: Int) = chance(r => SpellRules.repelPush(L, L - below, l)(using r).isDefined)
    private def turnUndead(l: Int, below: Int) = chance(r => SpellRules.turnUndeadKills(L, L - below, l)(using r))

    private def summonHead: List[Line] = List(
      say("用 1 张护身符召唤一只"),
      note(s"同时最多 ${SpellRules.SummonsEach} 只，不占诱惑之光的名额")
    )

    /** 召唤出来的身板：一行现值、一行基础值（灰字）。 */
    private def petBody(name: String, l: Int): List[Line] =
      catalog.monster(MonsterName(name)).fold(List(say(name))) { md =>
        val b = SpellRules.summonedBody(md, l, sc.hi)
        List(
          say(s"$name：血 ${b.hp}，攻击 ${range(b.dc.lo, b.dc.hi)}，防御 ${range(b.ac.lo, b.ac.hi)}，魔防 ${range(b.mac.lo, b.mac.hi)}"),
          note(s"　基础：血 ${md.hp}，攻击 ${range(md.dc.lo, md.dc.hi)}，防御 ${range(md.ac.lo, md.ac.hi)}，魔防 ${range(md.mac.lo, md.mac.hi)}")
        )
      }

    /** 身板怎么从基础值算出来；技能等级的血、攻击加成在各级对照里（手机上说明框放不了太多行，不重复写）。 */
    private def petRule(g: SummonGrowth): List[Line] =
      note(s"道术加成（跟着你的道术变，不封顶；你道术上限 ${sc.hi}）：") ::
        List("血" -> g.hp, "攻击" -> g.attack, "防御、魔防" -> g.guard).map((name, s) => petStat(name, s))

    /** 一项属性一行：「攻击：本服 ×0.65，每点道术 +1.2%，你现在 ×1.6」 */
    private def petStat(name: String, s: StatGrowth): Line =
      val cut = s.baseText.fold("")(k => s"本服 ×$k，")
      note(s"　$name：${cut}每点道术 +${s.scPctText}%，你现在 ×${s.scBoost(sc.hi)}")

    def headline(skill: Skill): Option[Int => String] = skill match
      case Skill.FireBall | Skill.GreatFireBall | Skill.HellFire | Skill.FireBang | Skill.IceStorm | Skill.Lightning | Skill.Thunder |
          Skill.ThunderStorm | Skill.FrostPalm | Skill.HeavenFire | Skill.MeteorRain => Some(l => s"威力 ${mcDmg(l)}${vsBrief(mcVs(l))}")
      case Skill.FireWall => Some(l => s"每跳 ${mcDmg(l)}，烧 ${span(r => SpellRules.fireWallSecs(d, l, mc)(using r))} 秒")
      case Skill.Repel | Skill.EnergyWave => Some(l => s"推开低 1 级的 ${repelOdds(l, 1)}")
      case Skill.UltEnhancer => Some(l => s"道术上限 +${ultUp(l)}，${sec(SpellRules.ultEnhancerMs(l))}")
      case Skill.BloodBite => Some(l => s"威力 ${biteDmg(l)}${vsBrief(biteVs(l))}，吸血 ${biteHeal(l)}")
      case Skill.SpaceMove => Some(l => s"成功 ${chance(r => SpellRules.spaceMoveWorks(l)(using r))}")
      case Skill.MagicShield => Some(l => s"挡 ${SpellRules.shield(l).absorbPct}%，共 ${SpellRules.shield(l).cap} 点，${span(r => SpellRules.shieldSecs(d, l, mc)(using r))} 秒")
      case Skill.Tame => Some(l => s"收服 ${tamePct(l, "收服")}")
      case Skill.Healing | Skill.GroupHealing => Some(l => s"回血共 ${heal(l)}")
      case Skill.SoulFireBall => Some(l => s"威力 ${scDmg(l)}${vsBrief(scVs(l))}")
      case Skill.Poisoning  => Some(l => s"绿毒 ${poisonSecs(l, PoisonKind.Green)} 秒，红毒 ${poisonSecs(l, PoisonKind.Red)} 秒")
      case Skill.SoulShield | Skill.HolyArmor => Some(l => s"${span(r => SpellRules.defenceUpSecs(d, l, sc, rangeLuck)(using r))} 秒")
      case Skill.HolyCurtain => Some(l => s"定住 ${span(r => SpellRules.holyCurtainSecs(d, l, sc)(using r))} 秒")
      case Skill.SummonSkeleton => Some(l => s"血、攻击 ×${SpellRules.growthOf(SpellRules.summonPet(Skill.SummonSkeleton, L)).levelBoost(l)}")
      case Skill.SummonShinsu   => Some(l => s"血、攻击 ×${SpellRules.growthOf(SpellRules.ShinsuPet).levelBoost(l)}")
      case Skill.Invisible | Skill.GroupInvisible => Some(l => s"隐身 ${span(r => SpellRules.invisibleSecs(d, l, sc)(using r))} 秒")
      case Skill.ShowHp => Some(l => s"成功 ${chance(r => SpellRules.showHpWorks(l)(using r))}")
      case Skill.TurnUndead => Some(l => s"低 2 级的成功 ${turnUndead(l, 2)}")
      case Skill.OneSword  => Some(l => s"准确 +${SwordRules.oneSwordHit(l)}")
      case Skill.SpiritSword  => Some(l => s"准确 +${SwordRules.spiritSwordHit(l)}")
      case Skill.PowerHit  => Some(l => s"每 ${SwordRules.powerHitEvery(l)} 刀一次，威力 +${SwordRules.powerHitPower(0, l)}")
      case Skill.Rush => Some(l => s"冲 ${SpellRules.rushSteps(l)} 格，撞 ${span(r => SpellRules.rushImpact(l, 0)(using r))}")
      case Skill.WideHit => Some(l => s"旁边每个 ${widePct(l)}（${melee(SwordRules.widePower(_, l))}）")
      case Skill.FireSword => Some(l => s"威力 ×${SwordRules.firePower(100, l) / 100.0}，你是 ${melee(SwordRules.firePower(_, l))}")
      case Skill.SunSword  => Some(l => s"贴身 ×${SwordRules.sunPower(100, l, 1) / 100.0}，第 ${SwordRules.SunReach} 格 ×${SwordRules.sunPower(100, l, SwordRules.SunReach) / 100.0}")
      case Skill.LionRoar  => Some(l => s"周围 ${SpellRules.lionRoarRadius(l)} 格，吓住 ${sec(SpellRules.lionRoarMs(l))}")
      case Skill.LongHit => Some(l => s"隔一格 ${pct(SwordRules.longPower(100, l) / 100.0)}")

    def effect(skill: Skill, l: Int): List[Line] = skill match
      case Skill.FireBall | Skill.GreatFireBall =>
        List(say(s"打一个目标，最远 $R 格"), say(s"威力 ${mcDmg(l)}$armor")) ++ vsSay(mcVs(l)) :+
          note(s"威力 = 技能基础 + 你的魔法 ${range(mc.lo, mc.hi)}")
      case Skill.Thunder =>
        List(say(s"打一个目标，最远 $R 格"), say(s"威力 ${mcDmg(l)}$armor")) ++ vsSay(mcVs(l))
      case Skill.HellFire =>
        List(say(s"朝目标方向直线 ${SpellRules.HellFireLength} 格"), say(s"每个敌人威力 ${mcDmg(l)}$armor")) ++ vsSay(mcVs(l))
      case Skill.Lightning =>
        List(say(s"朝目标方向直线 ${SpellRules.LightningLength} 格"), say(s"每个敌人威力 ${mcDmg(l)}$armor")) ++ vsSay(mcVs(l))
      case Skill.FireBang | Skill.IceStorm =>
        val w = SpellRules.BlastRadius * 2 + 1
        List(say(s"目标周围 ${w}×$w 格，最远 $R 格"), say(s"每个敌人威力 ${mcDmg(l)}$armor")) ++ vsSay(mcVs(l))
      case Skill.FrostPalm =>
        // 推几格是 随机(技能等级) − 1（代码里的式子），所以要练到 3 级才推得动
        val push = Odds.chance()(r => SpellRules.frostPalmPush(L, L - 1, l)(using r).isDefined).filter(_ > 0)
        // 减速（#1773）：只对玩家，几率按技能等级（skills.tsv frostPalmSlowPct）
        val slow = SpellRules.frostPalmSlowPct(l)
        val slower = SpellRules.slowedStepMs(Pace.WalkMs)
        val slowLines =
          if slow > 0 then
            List(say(s"打中玩家 $slow% 机会减速他 ${sec(SpellRules.FrostPalmSlowMs)}"), note(s"减速时走一步 ${sec(Pace.WalkMs)} 变 ${sec(slower)}，跑也一样"))
          else Option.when((l to Skill.MaxLevel).exists(SpellRules.frostPalmSlowPct(_) > 0))(note("练到更高等级打中玩家有机会减速他")).toList
        (List(say(s"打一个目标，最远 $R 格"), say(s"威力 ${mcDmg(l)}$armor")) ++ vsSay(mcVs(l)) :+
          push.fold(note("练到 3 级才有机会把比你等级低的推开"))(p => say(s"有机会把比你等级低的推开：低 1 级 ${pct(p)}，等级差越大越容易"))) ++ slowLines
      case Skill.HeavenFire =>
        List(say(s"打一个目标，最远 $R 格"), say(s"威力 ${mcDmg(l)}$armor")) ++ vsSay(mcVs(l)) ++
          Option.when(SpellRules.HeavenFireDrainPct > 0)(
            say(s"打中玩家还烧掉他的魔法值：威力的 ${SpellRules.HeavenFireDrainPct}%（按扣魔防前的威力）")
          ).toList
      case Skill.MeteorRain =>
        val w = SpellRules.MeteorRadius * 2 + 1
        List(
          say(s"目标周围 ${w}×$w 格，最远 $R 格"),
          say(s"砸 ${SpellRules.meteorHitsMs.size} 下，每下每个敌人威力 ${mcDmg(l)}$armor")
        ) ++ vsSay(mcVs(l)) :+ note("放的那一下在范围里的才挨砸")
      case Skill.ThunderStorm =>
        val w = SpellRules.ThunderStormRadius * 2 + 1
        List(say(s"打自己周围 ${w}×$w 格内的敌人"), say(s"威力 ${mcDmg(l)}")) ++ vsSay(mcVs(l)) :+
          note("都再减目标魔防")
      case Skill.FireWall =>
        List(
          say(s"目标格和上下左右共 5 格起火"),
          say(s"持续 ${span(r => SpellRules.fireWallSecs(d, l, mc)(using r))} 秒，每 ${sec(SpellRules.FireWallTickMs)}烧一次火里的敌人"),
          say(s"威力 ${mcDmg(l)}$armor"),
          note("威力在放的那一下定好")
        )
      case Skill.UltEnhancer =>
        List(
          say("只给自己加道术上限，不耗护身符"),
          say(s"加多少：道术 ${range(sc.lo, sc.hi)} 里随机一个数的 ${SpellRules.ultEnhancerPct(l)}%，你是 +${ultUp(l)}"),
          say("吃幸运：幸运高常取上限，有诅咒常取下限"),
          say(s"持续 ${sec(SpellRules.ultEnhancerMs(l))}"),
          say("召唤的骷髅、神兽跟着你的道术上限变强，到期变回"),
          note("正开着时这里的道术是加过的；再放一次按没加时的道术重算"),
          note("诱惑来的宝宝不受道术影响")
        )
      case Skill.BloodBite =>
        List(say(s"用 1 张护身符，打一个目标，最远 $R 格"), say(s"威力 ${biteDmg(l)}$armor")) ++ vsSay(biteVs(l)) ++ List(
          say(s"打中了给自己回血：威力的 ${SpellRules.BloodBiteHealPct}%（按扣魔防前的威力），你是 ${biteHeal(l)}"),
          note(s"威力 = 技能基础 + 道术 ${range(sc.lo, sc.hi)} ×${SpellRules.BloodBiteScMul}"),
          note("被魔法躲避躲开就不回血；一下回上，不算治疗量")
        )
      case Skill.Repel | Skill.EnergyWave =>
        val cells = Odds.of()(r => SpellRules.repelPush(L, L - 1, l)(using r)).toList.flatMap(_.keys.flatten)
        List(
          Some(say("把身边一圈比你等级低的敌人往外推")),
          Some(note("同级或更高的推不动")),
          Option.when(cells.nonEmpty)(say(s"推 ${range(cells.min, cells.max)} 格，被挡住就停")),
          Some(say(s"成功率：低 1 级 ${repelOdds(l, 1)}，低 5 级 ${repelOdds(l, 5)}，低 10 级 ${repelOdds(l, 10)}"))
        ).flatten
      case Skill.SpaceMove =>
        List(
          say(s"成功率 ${chance(r => SpellRules.spaceMoveWorks(l)(using r))}"),
          say("成功后传到当前地图的随机位置"),
          note("部分地图不能用")
        )
      case Skill.MagicShield =>
        List(
          say(s"持续 ${span(r => SpellRules.shieldSecs(d, l, mc)(using r))} 秒"),
          say(s"期间挨打的伤害少 ${SpellRules.shield(l).absorbPct}%"),
          say(s"一共能挡掉 ${SpellRules.shield(l).cap} 点伤害，挡满盾就破"),
          note("每下至少掉 1 点")
        )
      case Skill.Tame =>
        def tame(hp: Int) = pct(SpellRules.tameChance(l, SpellRules.TameTarget(hp, SpellRules.TameKind.Ordinary)))
        val odds = tameOdds(l).fold(List(note("概率未算出"))) { m =>
          val main   = List("收服", "发狂", "打死").map(k => s"$k ${pct(m.getOrElse(k, 0))}")
          val seized = m.toList.collect { case (k, p) if k.startsWith("定住") => s"$k ${pct(p)}" }.sorted
          List(say(s"　${main.mkString("，")}")) ++ Option.when(seized.nonEmpty)(say(s"　${seized.mkString("，")}"))
        }
        List(
          say(s"诱惑一只怪当宝宝，最远 $R 格"),
          note(s"诱惑来的宝宝最多 ${SpellRules.TamedMax} 只（召唤的不算），下线后跟着存档"),
          note(s"最大血量 ${SpellRules.TameMaxHp} 及以下的怪都能诱惑（不死系也行），不看怪物等级")
        ) ++ SkillInfo.wrapNames("诱惑不了：", SpellRules.tameBarredShown.map(_.value)).map(note) ++ List(
          say(s"对血 ${SpellRules.TameFlatBelowHp} 以下的怪，每放一次：")
        ) ++ odds ++ List(
          say("血越多越难收："),
          say("　" + (SkillInfo.TameSampleHp.filter(h => h >= SpellRules.TameFlatBelowHp && h < SpellRules.TameMaxHp) :+ SpellRules.TameMaxHp)
            .map(h => s"血 $h 收服 ${tame(h)}").mkString("，"))
        )
      case Skill.Healing =>
        List(
          say("给选中的自己人回血（没选就是自己）"),
          say(s"慢慢回，共 ${heal(l)}"),
          note(s"= 技能基础 + 道术 ${range(sc.lo, sc.hi)} ×2")
        ) ++ healingNotes
      case Skill.GroupHealing =>
        List(say(around(SpellRules.GroupRadius)), say(s"每个自己人慢慢回血，共 ${heal(l)}")) ++ healingNotes
      case Skill.Poisoning =>
        List(
          say("要灰色药粉（绿毒）或黄色药粉（红毒）"),
          note("放包裹里就行，每次用掉 1 次；两种都带着时红绿交替下"),
          say(s"绿毒：持续 ${poisonSecs(l, PoisonKind.Green)} 秒，每 ${SpellRules.PoisonTickMs / 1000} 秒掉 ${poisonPower(l, PoisonKind.Green)} 血"),
          say(s"红毒：持续 ${poisonSecs(l, PoisonKind.Red)} 秒，挨打伤害加深 ${poisonPower(l, PoisonKind.Red)}%"),
          note(s"道术 ${range(sc.lo, sc.hi)} 里随机取值，和技能等级一起定下时长与强度"),
          note("已中同种毒再下：强度取较大的，时长重新算")
        )
      case Skill.SoulFireBall =>
        List(say(s"用 1 张护身符，打一个目标，最远 $R 格"), say(s"威力 ${scDmg(l)}$armor")) ++ vsSay(scVs(l)) :+
          note(s"威力 = 技能基础 + 道术 ${range(sc.lo, sc.hi)}")
      case Skill.SoulShield | Skill.HolyArmor =>
        val what = if skill == Skill.SoulShield then "魔防" else "防御"
        List(
          say("用 1 张护身符"),
          say(around(SpellRules.DefenceRadius)),
          say(s"每个自己人${what}上限 +（等级÷7+1），你是 +${SpellRules.defenceUpAmount(L)}"),
          say(s"持续 ${span(r => SpellRules.defenceUpSecs(d, l, sc, rangeLuck)(using r))} 秒")
        )
      case Skill.HolyCurtain =>
        val w = SpellRules.GroupRadius * 2 + 1
        def at(k: Int) = chance(r => SpellRules.holyCurtainCatches(L, L - 2 + k)(using r))
        List(
          say(s"用 1 张护身符，定住目标周围 ${w}×$w 格的怪"),
          say(s"定住 ${span(r => SpellRules.holyCurtainSecs(d, l, sc)(using r))} 秒，挨打会醒"),
          say(s"按怪的等级：≤${L - 2} 级 ${at(0)}，${L - 1} 级 ${at(1)}，$L 级 ${at(2)}"),
          say(s"　${L + 1} 级 ${at(3)}，${L + 2} 级 ${at(4)}")
        )
      case Skill.SummonSkeleton =>
        val pet       = SpellRules.summonPet(Skill.SummonSkeleton, L)
        val tiger     = SpellRules.WhiteTigerPet.value
        val tigerFrom = Tuning.current.pets.row(PetBreed.WhiteTiger).fromLevel
        val about =
          if pet == SpellRules.WhiteTigerPet then
            List(
              say(s"你 $tigerFrom 级以上，召出的是$tiger"),
              say(s"　贴身咬，物理伤害按防御减，每 ${SpellRules.shinsuHitMs(l) / 1000.0} 秒一口"),
              note(s"　基础数值同大神兽；和以前召的骷髅共用 ${SpellRules.SummonsEach} 只的名额")
            )
          else List(note(s"$tigerFrom 级起召出的是$tiger（数值同大神兽）"))
        summonHead ++ about ++ petBody(pet.value, l) ++ petRule(SpellRules.growthOf(pet))
      case Skill.SummonShinsu =>
        val big  = SpellRules.otherForm(SpellRules.ShinsuPet).fold("大神兽")(_.value)
        val calm = SpellRules.ShinsuCalmMs / 1000
        summonHead ++ List(
          say("平时是小神兽，跟着你，不打架"),
          say("它或你有仗打（你在打怪、刚被人打）时"),
          say(s"　原地变成$big，朝前方 ${Tuning.current.monsterAi(mir.tuning.MonsterAiParams.spitReach)} 格喷火"),
          say(s"　魔法伤害按魔防减，每 ${SpellRules.shinsuHitMs(l) / 1000.0} 秒喷一次"),
          say(s"$calm 秒没仗打变回小神兽")
        ) ++ (SpellRules.ShinsuPet :: SpellRules.otherForm(SpellRules.ShinsuPet).toList).flatMap(f => petBody(f.value, l)) ++ petRule(SpellRules.growthOf(SpellRules.ShinsuPet))
      case Skill.Invisible =>
        List(
          say(s"用 1 张护身符隐身 ${span(r => SpellRules.invisibleSecs(d, l, sc)(using r))} 秒，怪物看不见你"),
          note("打怪或放别的技能就现身")
        )
      case Skill.GroupInvisible =>
        List(
          say("用 1 张护身符"),
          say(around(SpellRules.GroupRadius)),
          say(s"每个自己人隐身 ${span(r => SpellRules.invisibleSecs(d, l, sc)(using r))} 秒")
        )
      case Skill.ShowHp =>
        List(
          say(s"成功率 ${chance(r => SpellRules.showHpWorks(l)(using r))}"),
          say(s"看穿目标血量 ${span(r => SpellRules.showHpSecs(d, l, sc)(using r))} 秒")
        )
      case Skill.TurnUndead =>
        List(
          say(s"只对不死系、${SpellRules.TurnUndeadLevelLimit} 级以下的怪，最远 $R 格"),
          say("成功就一下打死"),
          say(s"成功率：比你低 1 级 ${turnUndead(l, 1)}，低 2 级 ${turnUndead(l, 2)}"),
          say(s"　低 5 级 ${turnUndead(l, 5)}，低 10 级 ${turnUndead(l, 10)}")
        )
      case Skill.OneSword    => List(say(s"准确 +${SwordRules.oneSwordHit(l)}"))
      case Skill.SpiritSword => List(say(s"准确 +${SwordRules.spiritSwordHit(l)}"))
      case Skill.PowerHit =>
        List(
          say(s"准确 +${SwordRules.powerHitHit(l)}"),
          say(s"拿武器每砍 ${SwordRules.powerHitEvery(l)} 刀，随机一刀是攻杀"),
          say(s"攻杀威力 +${SwordRules.powerHitPower(0, l)}，你是 ${melee(SwordRules.powerHitPower(_, l))}，再减防御")
        )
      case Skill.LongHit =>
        List(
          say("开着时，普攻同时打到正前方隔一格的敌人"),
          say(s"那一下威力是这一刀的 ${pct(SwordRules.longPower(100, l) / 100.0)}，你是 ${melee(SwordRules.longPower(_, l))}"),
          note("不扣对方防御，但可能被躲开")
        )
      case Skill.WideHit =>
        List(
          say(s"开着时每刀耗魔法 ${SwordRules.WideHitMp}，魔法不够就是普通一刀"),
          say("正前方（锁定的目标）照常一刀"),
          say("身边另外 7 格的敌人每个挨一下"),
          say(s"威力是这一刀的 ${widePct(l)} 再 +1（每升一级多 ${pct(SwordRules.wideShare(1) - SwordRules.wideShare(0))}）"),
          say(s"你现在旁边每个挨 ${melee(SwordRules.widePower(_, l))}，再减防御"),
          note("一刀只掷一次攻击力，旁边的照这个数打折"),
          note("每个敌人各扣各的防御，也可能各自躲开")
        )
      case Skill.FireSword =>
        List(
          say(s"放后下一刀砍敌人时威力 ×${SwordRules.firePower(100, l) / 100.0}"),
          say(s"你是 ${melee(SwordRules.firePower(_, l))}，再减防御"),
          say("这一刀必中，不看准确和对方敏捷")
        )
      case Skill.SunSword =>
        val far = SwordRules.SunReach
        List(
          say(s"放后下一刀朝面向打一条直线，贴身到第 $far 格的敌人每个挨一下"),
          say(s"攻击的目标在面前 $far 格直线内就能出招，不用走到身边"),
          say(s"贴身那格威力 ×${SwordRules.sunPower(100, l, 1) / 100.0}（和同级烈火一样），你是 ${melee(SwordRules.sunPower(_, l, 1))}"),
          say(s"越远越弱：第 $far 格 ×${SwordRules.sunPower(100, l, far) / 100.0}，你是 ${melee(SwordRules.sunPower(_, l, far))}，都再减防御"),
          say("必中，不看准确和对方敏捷"),
          note("和烈火都蓄着时先出逐日")
        )
      case Skill.LionRoar =>
        val gap = SpellRules.LionRoarLevelGap
        val who = List("怪") ++ Option.when(SpellRules.LionRoarPlayers)("别的玩家（照 PK 规则）") ++ Option.when(SpellRules.LionRoarPets)("宝宝")
        List(
          say(s"吓住自己周围 ${SpellRules.lionRoarRadius(l)} 格内的${who.mkString("、")}，${sec(SpellRules.lionRoarMs(l))}不能动"),
          say(if gap == 0 then "只吓得住等级不比你高的" else s"只吓得住等级比你低 $gap 级以上的"),
          say("被吓住的挨一下打就醒"),
          note("毒物躲避能躲开；有些怪不怕麻痹")
        )
      case Skill.Rush =>
        def push(below: Int) = chance(r => SpellRules.rushPushes(L, L - below, l)(using r))
        List(
          say(s"朝目标（没有就朝面向）最多冲 ${SpellRules.rushSteps(l)} 格"),
          say("把挡路的、比你等级低的推着走"),
          note("同级或更高的推不动"),
          say(s"每格推得动：低 1 级 ${push(1)}，低 5 级 ${push(5)}，低 10 级 ${push(10)}"),
          say(s"撞到的挨 ${span(r => SpellRules.rushImpact(l, 0)(using r))}，再减防御"),
          note(s"　一格没推动时最重；推着走了 1 格是 ${span(r => SpellRules.rushImpact(l, 1)(using r))}"),
          say(s"冲劲没用完就撞墙：自己挨 ${span(r => SpellRules.rushCrash(l)(using r))}，再减防御")
        )
