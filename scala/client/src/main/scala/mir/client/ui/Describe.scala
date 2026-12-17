package mir.client.ui

import mir.data.{Catalog, ItemDef, ItemEffects, ItemKind, ScrollEffect, SkillDef, Span}
import mir.model.{EquipSlot, ItemBonus, ItemInstance, Job, KillerKind, LearnedSkill, PoisonKind, RepairKind}
import mir.protocol.SelfStats
import mir.rules.{Mining, RandomUpgrade, Pk, PkStanding, SafeZone, Upgrade, Charges, Durability, Rates, Refill, Pricing, Recovery, Repair, Rules, BlessOil, SpellRules, Wear}
import mir.data.dressSex
import mir.model.DeathDrop

/**
 * 把物品、属性、技能讲成可量化的说明（用户 #1165：所有效果给精确数值）。纯函数，只出文字。
 * 数值和规则一律从 shared 的规则代码取（Rules、Recovery、Refill、Durability、Pricing、ItemEffects），
 * 不在这里另抄一份：规则改了说明跟着变。
 */
object Describe:
  private def r(v: Span): String  = if v.lo == v.hi then s"${v.lo}" else s"${v.lo}-${v.hi}"
  private def has(v: Span): Boolean = v.lo > 0 || v.hi > 0
  /**
   * 一件装备加的一项：原版「攻击 1-0」这种下限比上限大的（1.80 雷霆腰带、靴子，#1312）只抬高全身合计的下限，
   * 写成「攻击下限 +1」；其余写「攻击 +3-7」。
   */
  private def plus(label: String, v: Span): String =
    if v.hi < v.lo then s"${label}下限 +${v.lo}" + (if v.hi > 0 then s"、上限 +${v.hi}" else "")
    else s"$label +${r(v)}"
  private def pct(x: Double): String = s"${math.round(x * 100)}%"
  /** 整数不带小数点，否则保留 1 位（2.5、17.5） */
  private def decimal(x: Double): String = if x == x.round.toDouble then x.round.toString else f"$x%.1f"
  private def sec(ms: Int): String =
    if ms % 1000 == 0 then s"${ms / 1000} 秒" else s"${BigDecimal(ms) / 1000} 秒"
  private def signed(n: Int): String = if n >= 0 then s"+$n" else s"$n"

  private val notYet = "（本服暂未生效）"
  /** 魔法躲避的规则（#1608）：按 combat.tsv 的 magicAvoidKeepPct 现算 */
  private def magicAvoidRule: String =
    s"被魔法伤害（技能、怪的魔法、火墙）打中的概率 = ${Rules.MagicAvoidKeepPct}% 的「全身魔法躲避」次方，没打中就整下躲开"

  /** 毒物躲避的规则（#1688）：按 combat.tsv 的 poisonAvoidKeepPct 现算 */
  private def poisonAvoidRule: String =
    s"被上毒（施毒术、怪吐毒）或麻痹的概率 = ${Rules.PoisonAvoidKeepPct}% 的「全身毒物躲避」次方，躲开就不中毒/不麻痹（伤害照吃）"

  /** 攻速让技能冷却变快（skills.tsv skillCutStepPct、skillCutMaxPct，#1668、#1809），如「，技能冷却和施法间隔 −5%（合计最多 −40%）」 */
  private def castSpeedNote: String =
    if SpellRules.SkillCutStepPct > 0 then
      s"，技能冷却和施法间隔 −${SpellRules.SkillCutStepPct}%（合计最多 −${SpellRules.SkillCutMaxPct}%）"
    else ""

  /** 一件装备的效果，逐项写成说明：加多少，以及这一项在规则里怎么起作用。 */
  def effectLines(e: ItemEffects): List[Line] =
    val step = Rules.HitIntervalStepMs
    List(
      Option.when(has(e.dc))(Line(s"${plus("攻击", e.dc)}　普攻每刀 = 攻击区间内随机 − 目标防御")),
      Option.when(has(e.mc))(Line(s"${plus("魔法", e.mc)}　法师攻击技能的伤害加成（见技能说明）")),
      Option.when(has(e.sc))(Line(s"${plus("道术", e.sc)}　道士技能的威力、治疗量、持续时间加成（见技能说明）")),
      Option.when(has(e.ac))(Line(s"${plus("防御", e.ac)}　挨物理攻击时伤害减去防御区间内随机值")),
      Option.when(has(e.mac))(Line(s"${plus("魔防", e.mac)}　挨魔法攻击时伤害减去魔防区间内随机值")),
      Option.when(e.hit != 0)(Line(s"准确 ${signed(e.hit)}　命中率 =（准确+1）÷ 目标敏捷")),
      Option.when(e.agility != 0)(Line(s"敏捷 ${signed(e.agility)}　被打中率 =（对方准确+1）÷ 你的敏捷")),
      Option.when(e.attackSpeed != 0)(Line(
        if e.attackSpeed > 0 then s"攻击速度 ${signed(e.attackSpeed)}　全身攻速合计每 ${Rules.HitSpeedDiv} 点，两刀间隔 −$step 毫秒$castSpeedNote"
        else s"攻击速度 ${signed(e.attackSpeed)}　全身攻速合计为负时，从 −1 起每 ${Rules.HitSpeedDiv} 点两刀间隔 +$step 毫秒",
        if e.attackSpeed > 0 then Tint.Good else Tint.Bad
      )),
      Option.when(e.luck != 0)(Line(s"幸运 +${e.luck}　全身幸运 L>0 时每次普攻、攻击魔法、道术有 1/(${Rules.LuckOddsBase}−L) 机会打出上限", Tint.Good)),
      Option.when(e.curse != 0)(Line(s"诅咒 +${e.curse}　抵消幸运；幸运为负时每次普攻、攻击魔法、道术有 1/(${Rules.LuckOddsBase}−|L|) 机会只打出下限", Tint.Bad)),
      Option.when(e.magicAvoid != 0)(Line(s"魔法躲避 +${e.magicAvoid}　$magicAvoidRule", Tint.Good)),
      Option.when(e.poisonAvoid != 0)(Line(s"毒物躲避 +${e.poisonAvoid}　$poisonAvoidRule", Tint.Good)),
      Option.when(e.hpRegen != 0)(Line(s"体力恢复 +${e.hpRegen}　每 ${sec(Recovery.IntervalMs)}自然回血多 ${e.hpRegen} 点")),
      Option.when(e.mpRegen != 0)(Line(s"魔法恢复 +${e.mpRegen}　每 ${sec(Recovery.IntervalMs)}自然回蓝多 ${e.mpRegen} 点")),
      Option.when(e.poisonRegen != 0)(Line(s"中毒恢复 +${e.poisonRegen}$notYet", Tint.Dim))
    ).flatten

  private def scrollText(e: ScrollEffect): List[String] = e match
    case ScrollEffect.Town   => List("使用后立即回到回城点（角色出生的城）")
    case ScrollEffect.Escape => List("使用后立即回到回城点（角色出生的城）")
    case ScrollEffect.Random => List("传送到当前地图上随机一个能站的格子")
    case ScrollEffect.Other  => List("暂时不能使用")
    case ScrollEffect.WeaponRepair(RepairKind.Normal) =>
      List(
        s"修手上拿着的武器：每瓶最多补 ${Durability.shown(Repair.OilMaxRestore)} 点持久",
        s"持久上限会减少 缺的持久 ÷ ${Repair.MaxLossDivisor}（和铁匠普通修理一样）",
        "手上没武器、或武器持久是满的时用不了，不消耗"
      )
    case ScrollEffect.WeaponRepair(RepairKind.Special) =>
      List(
        "修手上拿着的武器：持久直接补满，持久上限不减",
        "手上没武器、或武器持久是满的时用不了，不消耗"
      )
    case ScrollEffect.SuperBless =>
      List(
        s"给手上拿着的武器加 1 点幸运，每瓶必成、不会被诅咒，最多加到 +${BlessOil.maxLuck}（到了用不了、不消耗）",
        "武器有诅咒时先去掉 1 点诅咒（同样算 +1）；手上没武器用不了",
        "幸运让普攻、攻击魔法、灵魂火符、治愈术、无极真气更常打出上限（见属性面板）",
        "试炼房终极档打赢的奖励"
      )
    case ScrollEffect.Bless  =>
      List(
        s"给手上拿着的武器加 1 点幸运，最多加到 +${BlessOil.maxLuck}；手上没武器用不了",
        s"武器现在 ${blessLadder}（k = 武器攻击上下限之差 ÷ ${BlessOil.stepWidth}，最少按 1 算）",
        s"每瓶有 1/${BlessOil.curseOdds} 机会反被诅咒：武器幸运 −1，没有幸运就加 1 点诅咒；有诅咒时下一瓶先去掉诅咒",
        "幸运让普攻、攻击魔法、灵魂火符、治愈术、无极真气更常打出上限（见属性面板）"
      )

  /**
   * 祝福油各幸运点加 1 点的机会（现读 bless-oil.tsv）：连着几点机会写法相同的并成一段，
   * 如「0 点：必成；1、2 点：2 瓶里约中 1 次；3–8 点：依次 5、7.5、…、17.5×k 瓶里约中 1 次」。
   */
  private def blessLadder: String =
    val steps = mir.tuning.Tuning.current.blessOil.steps.toList.zipWithIndex
    def sure(s: mir.tuning.BlessStep) = s.tenths == 10 && !s.scaled
    val runs = steps.foldRight(List.empty[List[(mir.tuning.BlessStep, Int)]]) {
      case (x, (run @ (y :: _)) :: rest) if sure(x._1) == sure(y._1) && x._1.scaled == y._1.scaled => (x :: run) :: rest
      case (x, acc)                                                                                => List(x) :: acc
    }
    runs.map { run =>
      val (first, last) = (run.head._2, run.last._2)
      val points = if first == last then s"$first 点" else if last == first + 1 then s"$first、$last 点" else s"$first–$last 点"
      val k      = if run.head._1.scaled then "×k" else ""
      val values = run.map(r => decimal(r._1.tenths / 10.0))
      val odds =
        if sure(run.head._1) then "必成"
        else if values.distinct.size == 1 then s"${values.head}$k 瓶里约中 1 次"
        else if k.isEmpty then s"依次 ${values.mkString("、")} 瓶里约中 1 次"
        else s"依次（${values.mkString("、")}）$k 瓶里约中 1 次" // 括起来：×k 乘每一个数，不只最后一个（#1452 审查）
      s"$points：$odds"
    }.mkString("；")

  /** 普通药按喝的人的等级说每拍回多少（Refill，#1728） */
  private def potionLines(hp: Int, mp: Int, instant: Boolean, level: Int): List[Line] =
    def what(f: Int => Int) =
      List(Option.when(hp > 0)(s"体力 ${f(hp)}"), Option.when(mp > 0)(s"魔法 ${f(mp)}")).flatten.mkString("、")
    if instant then List(Line(s"立即回复 ${what(identity)}"))
    else
      val per = Refill.drugPerTick(level)
      val calm = Option.when(Refill.calmPct > 0)(
        Line(s"脱离战斗（${sec(Refill.calmMs)}没挨打、没出手）回得更快：每拍至少回体力、魔法上限的 ${Refill.calmPct}%")
      )
      List(
        Some(Line(s"慢慢回复 ${what(identity)}")),
        Some(Line(s"你 $level 级：战斗中每 ${sec(Refill.tickMs(level))}回 ${what(math.min(_, per))}（等级越高回得越快）")),
        calm,
        Some(Line("连喝几瓶只是攒着接着回，不会回得更快；回满了没回完的作废", Tint.Dim))
      ).flatten

  private def amuletLines(poison: Option[PoisonKind], inst: Option[ItemInstance]): List[Line] =
    List(
      Some(Line(poison match
        case None                   => "道士灵魂火符、召唤骷髅、召唤神兽、隐身术每次用 1 张"
        case Some(PoisonKind.Green) => "施毒术用：绿毒，中毒期间持续掉血（数值见施毒术说明）"
        case Some(PoisonKind.Red)   => "施毒术用：红毒，中毒期间挨打伤害加深（数值见施毒术说明）"
      )),
      Some(Line("放包裹里就能用（左手镯位戴着的先用）", Tint.Dim)),
      inst.map(i => Line(s"共可用 ${i.count} 次（同种叠成一格，数字就是剩余次数）", Tint.Dim))
    ).flatten

  /** 穿上它要的东西：等级/属性要求、性别（不限重量）。 */
  private def wearLines(d: ItemDef, slots: List[EquipSlot], me: SelfStats): List[Line] =
    val s   = me.stats
    val req = d.requirement
    val need = Option.when(req.value > 0) {
      val have = Wear.current(req, me.level, s)
      Line(s"需要${req.label} ${req.value}（你现在 $have）", if have >= req.value then Tint.Dim else Tint.Bad)
    }
    val sex = dressSex(d).map(x => Line(s"${x.label}穿", Tint.Dim))
    need.toList ++ sex

  private def strengthOf(inst: Option[ItemInstance]): Int =
    inst.flatMap(_.bonus).fold(0)(_.strength)

  private def durabilityLines(slots: List[EquipSlot], inst: Option[ItemInstance]): List[Line] =
    inst.toList.flatMap { i =>
      val wear =
        if slots.contains(EquipSlot.Weapon) then
          val per = BigDecimal(Durability.WeaponWearPerHit) / Durability.PerPoint
          strengthOf(inst) match
            case 0 => s"每次砍中目标有 1/${Durability.WeaponWearOdds} 机会磨损 $per"
            case s => s"每次砍中目标有 ${pct(Durability.weaponWearChance(s))} 机会磨损 $per（强度 $s，普通武器 ${pct(Durability.weaponWearChance(0))}）"
        else "不会磨损"
      List(
        Line(s"持久 ${Durability.shown(i.dura)}/${Durability.shown(i.duraMax)}", if i.dura > 0 then Tint.Plain else Tint.Bad),
        Line(s"$wear；持久为 0 时不加任何属性", Tint.Dim)
      )
    }

  /**
   * 极品附加了哪几项（#1191）。原版客户端只显示加好后的总值（上面的效果行已含），
   * 这里再单列一行比同名普通件多了什么，不用自己对表。
   */
  private def bonusLines(d: ItemDef, inst: Option[ItemInstance]): List[Line] =
    inst.filter(_.special).toList.flatMap { i =>
      val parts = diffs(ItemEffects.of(d, i), ItemEffects.of(d)).map(_._1) ++
        Option.when(strengthOf(inst) > 0)(s"强度 +${strengthOf(inst)}")
      List(Line(s"极品：${parts.mkString("、")}（比普通的${d.name.value}）", Tint.Special))
    }

  /**
   * 物品说明（含与身上同部位装备的对比）。inst 为空是商店里的商品；compareWith 是身上同部位那件（表里的物品和它的极品附加）。
   */
  def itemLines(
      catalog: Catalog,
      d: ItemDef,
      inst: Option[ItemInstance],
      job: Job,
      me: SelfStats,
      compareWith: Option[(ItemDef, Option[ItemBonus])],
      upgrade: Option[Upgrade.Gain] = None
  ): List[Line] =
    val k = d.kind
    val body: List[Line] = k match
      case ItemKind.Potion(hp, mp, instant) => potionLines(hp, mp, instant, me.level)
      case ItemKind.Book(bookJob, level) =>
        val ok = bookJob.contains(job) && me.level >= level
        List(Line(s"技能书：${bookJob.fold("")(_.label)}人物 $level 级可学「${d.name.value}」", if ok then Tint.Plain else Tint.Bad))
      case ItemKind.Scroll(e) => scrollText(e).map(Line(_))
      case ItemKind.Bundle(_, n) =>
        val one = catalog.bundleContent(d).fold("药")(x => s"「${x.name.value}」")
        List(Line(s"双击拆成 $n 个$one"), Line("并进包裹里同名的那叠，没有就占 1 格", Tint.Dim))
      case ItemKind.Amulet(poison) => amuletLines(poison, inst)
      case ItemKind.Equip(slots, powers) =>
        val e = ItemEffects.of(d, inst.flatMap(_.bonus))
        Line(s"装备位置：${slots.map(_.label).mkString("或")}", Tint.Dim) :: effectLines(e) ++ powerLines(powers) ++ bonusLines(d, inst) ++
          wearLines(d, slots, me) ++ durabilityLines(slots, inst) ++ pickaxeLines(d) ++
          compareWith.fold(Nil)((c, cb) => compareLines(e, ItemEffects.of(c, cb), c.name.value))
      case ItemKind.ExpOrb(exp)               => List(Line(s"双击获得 $exp 经验"), Line("用掉一颗；经验够了会连升几级", Tint.Dim))
      case ItemKind.Material(_)               => oreLines(d, inst)
      case ItemKind.Other(_)                  => Nil
    val titleText = RandomUpgrade.shownName(d.name, inst.flatMap(_.bonus))
    val title = Line(titleText, if upgrade.isDefined then Tint.Upgrade else if inst.exists(_.special) then Tint.Special else Tint.Title)
    title :: upgradeLines(upgrade) ++ body ++ List(
      Line(s"商店收购价 ${if Charges.perPiece(d) > 1 then Pricing.sellUnit(d) else Pricing.sell(d).toString} 金币", Tint.Gold)
    )

  /** 装备戴着就有的本领（#1570）：数从规则现算 */
  private def powerLines(powers: Set[mir.data.EquipPower]): List[Line] =
    powers.toList.sortBy(_.ordinal).map {
      case mir.data.EquipPower.Paralyze =>
        Line(s"麻痹：近身砍中对方时 1/${mir.rules.Paralysis.odds} 机会让对方麻痹 ${mir.rules.Paralysis.ms / 1000} 秒（不能动）", Tint.Good)
      case mir.data.EquipPower.ManaGuard =>
        Line(s"护身：掉血前先扣蓝，每 1 点血改扣 ${mir.rules.ManaGuard.mpPct.toDouble / mir.tuning.Percent.Whole} 点蓝，蓝不够的部分才扣血", Tint.Good)
      case mir.data.EquipPower.Revive =>
        Line(s"复活：血掉到 0 时满血站起，${mir.rules.Revival.cooldownMs / 1000} 秒内只生效一次，每次扣 ${mir.rules.Durability.shown(mir.rules.Revival.duraMilli)} 点持久，持久用完不再生效（可修）", Tint.Good)
      case mir.data.EquipPower.Teleport =>
        Line(s"传送：打开大地图，点「传送」后点图上哪里就传到哪里（本图、能走到的地方），${mir.rules.PositionMove.cooldownMs / 1000} 秒一次；试炼房、卧龙山庄这类地方和祖玛阁等不能用", Tint.Good)
      case mir.data.EquipPower.Probe =>
        Line(s"探测：打开好友窗口点「查位置」，输入角色名，查他现在在哪张图哪个坐标（只查在线的玩家），${mir.rules.Probe.cooldownMs / 1000} 秒一次", Tint.Good)
      case mir.data.EquipPower.Hide =>
        Line("隐身：戴着就一直隐身，怪物不会主动找你；但会看穿隐身的怪一律看得见（沃玛、祖玛往上很多怪都会），在那些地方作用有限；打怪、走路都不现身，但挨了打的怪会还手；摘下就没了；人机看得见", Tint.Good)
      case mir.data.EquipPower.FastTrain =>
        Line(s"技巧：戴着时技能每次涨的熟练度变成 ${mir.rules.FastTrain.mul} 倍", Tint.Good)
      case mir.data.EquipPower.ManaToHealth =>
        val s = mir.rules.BloodSuits
        Line(s"魔血：戴着把 ${s.manaPiece} 点魔法上限挪到血上限；项链、戒指、手镯三件齐再挪 ${s.manaSet} 点（魔法上限至少留 1 点）", Tint.Good)
      case mir.data.EquipPower.SuckHealth =>
        val s = mir.rules.BloodSuits
        Line(s"虹魔：近身砍中对方时回打掉的血的 ${s.suckPct}%（几件相加，不足 ${s.suckMin} 点不回）；项链、戒指、手镯三件齐准确 +${s.suckSetHit}", Tint.Good)
    }

  /** 鹤嘴锄（#1286） */
  private def pickaxeLines(d: ItemDef): List[Line] =
    if !Mining.isPickaxe(d) then Nil
    else
      List(
        Line("拿在手上、在矿区朝矿壁攻击就是挖矿（攻击键自动对着身边的矿壁一直挖）"),
        Line(s"每挖一下 1/${Mining.chipOdds} 机会出一块矿石；一处矿壁挖空了要换地方，过 ${Mining.RefillMs / 60_000} 分钟才再长出来", Tint.Dim),
        Line(s"只有${Mining.kept.map(_.item.value).mkString("、")}进包裹；别的矿石当场按商店收购价换成金币", Tint.Dim)
      )

  /** 矿石（#1286）：纯度存在持久里。 */
  private def oreLines(d: ItemDef, inst: Option[ItemInstance]): List[Line] =
    val ore = mir.tuning.Tuning.current.mineOres.of(d.name)
    inst.filter(_ => ore.isDefined).map(i => Line(s"纯度 ${Mining.shownPurity(i.dura)}")).toList

  /** 高级物品提醒（#1200）：换上它主属性净提升多少。 */
  private def upgradeLines(g: Option[Upgrade.Gain]): List[Line] =
    g.toList.map { u =>
      val vs = u.over.fold("该部位空着，穿上")(n => s"比身上的${n.value}")
      Line(s"$vs${u.stat}高 ${u.amount}　下限+上限合计", Tint.Upgrade)
    }

  /** a 比 b 多了什么：每项（文字，是不是往好的方向）。区间只有上限变的写成「攻击上限 +2」。 */
  private def diffs(a: ItemEffects, b: ItemEffects): List[(String, Boolean)] =
    def sign(n: Int) = if n > 0 then s"+$n" else s"$n"
    def range(name: String, x: Span, y: Span): Option[(String, Boolean)] =
      val (d0, d1) = (x.lo - y.lo, x.hi - y.hi)
      Option.when(d0 != 0 || d1 != 0)(
        (if d0 == 0 then s"${name}上限 ${sign(d1)}" else s"$name ${sign(d0)}/${sign(d1)}", d0 + d1 >= 0)
      )
    def num(name: String, x: Int, y: Int): Option[(String, Boolean)] =
      val d = x - y
      Option.when(d != 0)((s"$name ${sign(d)}", d > 0))
    List(
      range("攻击", a.dc, b.dc), range("魔法", a.mc, b.mc), range("道术", a.sc, b.sc), range("防御", a.ac, b.ac),
      range("魔防", a.mac, b.mac), num("准确", a.hit, b.hit), num("敏捷", a.agility, b.agility),
      num("攻速", a.attackSpeed, b.attackSpeed), num("幸运", a.luck - a.curse, b.luck - b.curse),
      num("魔法躲避", a.magicAvoid, b.magicAvoid), num("毒物躲避", a.poisonAvoid, b.poisonAvoid),
      num("体力恢复", a.hpRegen, b.hpRegen), num("魔法恢复", a.mpRegen, b.mpRegen),
      num("中毒恢复", a.poisonRegen, b.poisonRegen)
    ).flatten

  private def compareLines(a: ItemEffects, b: ItemEffects, oldName: String): List[Line] =
    val ds = diffs(a, b).map((t, good) => Line(t, if good then Tint.Good else Tint.Bad))
    if ds.isEmpty then Nil else Line(s"换下 $oldName 后：", Tint.Dim) :: ds

  /**
   * 属性面板：每项属性的当前值和它在规则里的具体作用。
   * 命中、闪避用附近怪物的平均敏捷 monsterAgility、平均准确 monsterHit 算出实际概率。
   */
  def statLines(name: String, job: Job, me: SelfStats, monsterAgility: Int, monsterHit: Int): List[Line] =
    val s     = me.stats
    val bonus = Rates.jobBonus(job)
    /** 百分比写成倍数：180 → 1.8 */
    def ratio(pct: Int): String = (BigDecimal(pct) / 100).bigDecimal.stripTrailingZeros.toPlainString
    val luck  = Rules.luckOdds(s.luck).map { n =>
      if s.luck > 0 then s"幸运 ${s.luck}：每刀有 1/$n（${pct(1.0 / n)}）机会直接打出攻击上限 ${s.dc.hi}；攻击魔法、灵魂火符、治愈术同样有这个机会打出上限"
      else s"幸运 ${s.luck}（诅咒）：每刀有 1/$n（${pct(1.0 / n)}）机会只打出攻击下限 ${s.dc.lo}；攻击魔法、灵魂火符、治愈术同样会打出下限"
    }
    List(
      Some(Line(s"$name　${job.label}　${me.level} 级", Tint.Title)),
      Some(Line(s"体力 ${me.hp.value}/${s.maxHp}：每 ${sec(Recovery.IntervalMs)}自然回 ${Recovery.hpPerTick(s)}")),
      Some(Line(s"魔法 ${me.mp.value}/${s.maxMp}：每 ${sec(Recovery.IntervalMs)}自然回 ${Recovery.mpPerTick(s)}")),
      Some(Line(s"攻击 ${r(s.dc)}：普攻每刀在 ${s.dc.lo}-${s.dc.hi} 间随机，再减目标防御，≤0 算打空")),
      luck.map(Line(_, if s.luck > 0 then Tint.Good else Tint.Bad)),
      Option.when(has(s.mc))(Line(s"魔法 ${r(s.mc)}：法师攻击技能的伤害加成（见技能说明）")),
      Option.when(bonus.spellPct != 100)(Line(s"本服${job.label}加成：攻击技能的伤害 ×${ratio(bonus.spellPct)}，技能说明里的威力已算进去", Tint.Good)),
      Option.when(has(s.sc))(Line(s"道术 ${r(s.sc)}：道士技能的威力、治疗量、持续时间加成（见技能说明）")),
      Some(Line(s"防御 ${r(s.ac)}：挨物理攻击时伤害减去 ${s.ac.lo}-${s.ac.hi} 间随机值")),
      Some(Line(s"魔防 ${r(s.mac)}：挨魔法攻击时伤害减去 ${s.mac.lo}-${s.mac.hi} 间随机值")),
      Option.when(bonus.bodyPct != 100)(Line(s"本服${job.label}加成：攻击、防御、魔防（含装备）都 ×${ratio(bonus.bodyPct)}，上面已算进去", Tint.Good)),
      Some(Line(
        s"准确 ${s.hit}：命中率 =（${s.hit}+1）÷ 目标敏捷，打附近怪（敏捷约 $monsterAgility）${pct(Rules.hitChance(s.hit, monsterAgility))}"
      )),
      Some(Line(
        s"敏捷 ${s.agility}：被打中率 =（对方准确+1）÷ ${s.agility}，附近怪（准确约 $monsterHit）打中你 ${pct(Rules.hitChance(monsterHit, s.agility))}"
      )),
      Some(Line(
        s"攻击间隔 ${s.hitInterval} 毫秒：基础 ${Rules.baseHitInterval(job)}，全身攻速每 ${Rules.HitSpeedDiv} 点 −${Rules.HitIntervalStepMs}，最快 ${Rules.HitIntervalMinMs}"
      )),
      Option.when(Rules.baseHitInterval(job) < Rules.HitIntervalBaseMs)(Line(
        s"本服${job.label}加成：不穿攻速装 ${Rules.baseHitInterval(job)} 毫秒一刀（原版 ${Rules.HitIntervalBaseMs}），上面已算进去",
        Tint.Good
      )),
      Option.when(SpellRules.SkillCutStepPct > 0)(Line(
        s"技能冷却 −${s.skillCutPct}%：装备攻速每档（全身攻速每 ${Rules.HitSpeedDiv} 点）−${SpellRules.SkillCutStepPct}%，合计最多 −${SpellRules.SkillCutMaxPct}%；各技能的冷却和施法间隔（现在 ${s.spellInterval} 毫秒，基础 ${SpellRules.SpellIntervalMs}）都缩这么多，最快 ${SpellRules.SpellIntervalMinMs} 毫秒"
      )),
      Option.when(s.magicAvoid != 0)(Line(
        s"魔法躲避 ${s.magicAvoid}：被魔法打中的概率 ${pct(Rules.magicHitChance(s.magicAvoid))}（${Rules.MagicAvoidKeepPct}% 的 ${s.magicAvoid} 次方），其余整下躲开",
        Tint.Good
      )),
      Option.when(s.poisonAvoid != 0)(Line(
        s"毒物躲避 ${s.poisonAvoid}：中毒、麻痹的概率 ${pct(Rules.poisonHitChance(s.poisonAvoid))}（${Rules.PoisonAvoidKeepPct}% 的 ${s.poisonAvoid} 次方），其余躲开（伤害照吃）",
        Tint.Good
      )),
      Some(Line("包裹、穿戴、武器都不限重量，包裹只看格子", Tint.Dim))
    ).flatten ++ pkLines(me.pkPoints)

  /**
   * PK 值和它的后果（#1225，数值都取自 mir.rules.Pk）。
   */
  def pkLines(points: Int): List[Line] =
    val decayMin = Pk.DecayMs / 60_000
    val now = Pk.standing(points, brawler = false) match
      case PkStanding.Red    => Line(s"PK 值 $points：红名", Tint.Bad)
      case PkStanding.Yellow => Line(s"PK 值 $points：黄名", Tint.Bad)
      case _                 => Line(s"PK 值 $points")
    List(
      now,
      Line(s"安全区外玩家之间能互相攻击；安全区：各城出生点横竖 ${SafeZone.Radius} 格内，$Indoors（竞技场除外）", Tint.Dim),
      Line("攻击模式（Ctrl+H 或左上角模式键切换，范围技能和宝宝也照它）：全体＝谁都打，含队友和自己的宝宝；和平＝只打怪；编组＝不打队友；善恶＝自己白名只打红名、自己红名只打非红名", Tint.Dim),
      Line(s"杀不是红名、不是灰名的玩家 PK 值 +${Pk.KillPoints}；在线每 $decayMin 分钟降 1", Tint.Dim),
      Line(s"先动手打清白的人名字变灰 ${Pk.FlagMs / 1000} 秒：别人还手、杀你都不算犯罪", Tint.Dim),
      Line(s"PK 值 ${Pk.pointsFor(1)}+ 黄名，${Pk.pointsFor(Pk.RedLevel)}+ 红名：守卫见了就砍", Tint.Dim),
      Line(deathDropText, Tint.Dim)
    )

  /**
   * 死了掉什么（死亡掉落表，#1573、#1578）：先说没单写的图（凶手各类掉法一样就一句话，不一样按掉法分组），
   * 再按掉法相同的单写地图分组列（如「试炼房、竞技场里：不掉东西」）。
   * 地图表里整张安全区的图（城里店铺等室内图，#1587 起几十张逐张单写）合称 Indoors，不逐个列名字。
   */
  def deathDropText: String =
    val t = mir.tuning.Tuning.current.deathDrops
    def byKiller(drop: KillerKind => DeathDrop, all: String): String =
      KillerKind.values.toList.groupBy(drop).toList.sortBy((_, ks) => ks.map(_.ordinal).min) match
        case List((d, _)) => s"$all${DeathDrop.summary(d)}"
        case many         => many.map((d, ks) => s"被${ks.map(_.label).mkString("、")}杀死：${DeathDrop.summary(d)}").mkString("，")
    val base    = byKiller(t.elsewhere, "死了（不管被谁杀）：")
    val special = t.special.toList.groupBy(_._2).values.toList.map { maps =>
      val names = maps.map(m => indoorsOr(m._1, t.title(m._1))).distinct.sorted.mkString("、")
      s"${names}里${byKiller(k => t(maps.head._1, k), "：")}"
    }.sorted
    (base :: "红名白名一样，金币不掉" :: special).mkString("；")

  /** 城里整张算安全区的室内图（地图表安全区写「整张」的）合在一起的叫法 */
  private val Indoors = "城里的店铺、客栈、仓库、房屋"

  private def indoorsOr(m: mir.core.MapId, title: String): String =
    if mir.tuning.Tuning.current.maps.safeArea(m).contains(mir.tuning.SafeArea.Whole) then Indoors else title

  /** 锁定别的玩家时信息卡上的灰/黄/红名说明（清白的不写） */
  def pkStandingLine(s: PkStanding): Option[String] = s match
    case PkStanding.Clean   => None
    case PkStanding.Brawler => Some("灰名：刚动手打了人，杀他不算犯罪")
    case PkStanding.Yellow  => Some("黄名：杀过人")
    case PkStanding.Red     => Some("红名：杀他不算犯罪，守卫见了就砍")

  /** 技能说明（每级精确数值，见 SkillInfo）。 */
  def skillLines(catalog: Catalog, d: SkillDef, ls: LearnedSkill, me: SelfStats): List[Line] = SkillInfo.lines(catalog, d, ls, me)
