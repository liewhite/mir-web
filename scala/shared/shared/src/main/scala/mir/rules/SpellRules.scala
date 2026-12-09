package mir.rules

import mir.core.MonsterName
import mir.data.{MonsterDef, SkillDef, Span}
import mir.model.{MonsterKind, PetBreed, PoisonKind}
import mir.tuning.{Percent, ShieldLevel, SummonGrowth, Tuning, Versus}
import mir.tuning.SkillParams as K
import mir.model.Skill

/** 一次下的毒：持续秒数和强度（绿毒是每跳掉的血，红毒是挨打加深的百分比）。 */
final case class PoisonDose(secs: Int, power: Int)

/** 宝宝的身板：血上限、攻击、防御、魔防（召唤加成或收服时定下，跟着主人换图带走）。 */
final case class PetBody(hp: Int, dc: Span, ac: Span, mac: Span)

object PetBody:
  /** 怪物表原样的身板（野怪；收服的宝宝也跟着现查的那行，#1588） */
  def of(d: MonsterDef): PetBody = PetBody(d.hp, d.dc, d.ac, d.mac)

/**
 * 召唤宝宝的加成：主人这个召唤技能的等级、道术上限。宝宝换形态（神兽变身）时按新形态的数据表底数重算身板，
 * 跟着主人换图带走。
 * 用户 12-09 在 #1827 定：定死在召唤那一刻（同 #1209），之后换装、无极真气开或到期、升级、技能升级都不变，
 * 换了好装备要重新召唤；推翻 11-28 #1406 的「跟着主人现在的技能等级和道术上限变」。换表、变身时按它和现在的成长表、
 * 怪物表重算身板，见 Vitals.refreshPets。
 */
final case class Summoning(level: Int, scMax: Int):
  def body(d: MonsterDef): PetBody = SpellRules.summonedBody(d, level, scMax)

/**
 * 技能的数值公式：威力、持续秒数、成功率、范围。出处 ref/Mir176 MagicManager.cs（配置取 GameSvrConf 默认值），
 * 野蛮冲撞出自 PlayObject.Base.cs DoMotaebo。
 * 只算数、不改状态；随机数经 Rng 传入（技能说明用「全取最小 / 全取最大」的 Rng 求精确上下限，#1165）。
 * 技能等级 level 为 0–3。
 */
object SpellRules:
  private def round(x: Double): Int = math.floor(x + 0.5).toInt
  /** 技能参数表 skills.tsv（#1574）：每次现查，换表马上生效 */
  private def k = Tuning.current.skills

  // ---------------- 范围与时间（数在 skills.tsv，原版值和出处写在表的备注列） ----------------

  /** 魔法锁定范围：目标格离自己超过这么多格放不出（MagicAttackRage） */
  def CastRange: Int = k(K.castRange)
  /** 放完一个魔法到能放下一个（毫秒），也是带冷却的魔法的最短冷却 */
  def SpellIntervalMs: Int = k(K.spellIntervalMs)
  /** 攻速把施法间隔、魔法冷却缩到最短多少（#1668） */
  def SpellIntervalMinMs: Int = k(K.spellIntervalMinMs)
  /** 攻速每档把技能冷却、施法间隔缩短百分之几，三职业一样（#1809） */
  def SkillCutStepPct: Int = k(K.skillCutStepPct)
  /** 攻速最多把技能冷却、施法间隔缩短百分之几（#1809） */
  def SkillCutMaxPct: Int = k(K.skillCutMaxPct)
  /** speed 档攻速把技能冷却缩短百分之几：负档不变慢，封顶 SkillCutMaxPct */
  def skillCutPct(speed: Int): Int = math.min(SkillCutMaxPct, math.max(0, speed) * SkillCutStepPct)
  /** 一段时长 ms 被攻速缩短 cutPct% 后（四舍五入，不设下限） */
  def skillCut(ms: Int, cutPct: Int): Int = Percent.of(ms, Percent.Whole - cutPct)
  /** 一段施法间隔或魔法冷却 ms 被攻速缩短 cutPct% 后：不低于 SpellIntervalMinMs（#1668，#1809 改按百分比） */
  def spellCut(ms: Int, cutPct: Int): Int = math.max(SpellIntervalMinMs, skillCut(ms, cutPct))
  /** 攻速缩短 cutPct% 后的施法间隔 */
  def spellInterval(cutPct: Int): Int = spellCut(SpellIntervalMs, cutPct)
  /** 爆裂火焰、冰咆哮：目标周围几格（FireBoomRage / SnowWindRange） */
  def BlastRadius: Int = k(K.blastRadius)
  /** 地狱雷光：自己周围几格（ElecBlizzardRange） */
  def ThunderStormRadius: Int = k(K.thunderStormRadius)
  /** 地狱火、疾光电影打多远 */
  def HellFireLength: Int  = k(K.hellFireLength)
  def LightningLength: Int = k(K.lightningLength)

  /** 飞过去的法术离目标每格飞多少毫秒：伤害在飞到时落地，飞行特效也飞这么久（#1582） */
  def FlyMsPerCell: Int = k(K.flyMsPerCell)

  /** 从离目标 cells 格飞到要多少毫秒 */
  def flyMs(cells: Int): Int = FlyMsPerCell * cells

  /** 不用飞的单体、直线法术放出后多少毫秒落到身上 */
  def StrikeDelayMs: Int = k(K.strikeDelayMs)

  /** 范围法术放出后多少毫秒落到身上（等爆开特效） */
  def BurstDelayMs: Int = k(K.burstDelayMs)

  /** 火墙每隔多久烧一次（FireBurnEvent.Run） */
  def FireWallTickMs: Int = k(K.fireWallTickMs)
  /** 幽灵盾、神圣战甲术：目标周围几格的自己人（MagMakeDefenceArea 的 3） */
  def DefenceRadius: Int = k(K.defenceRadius)
  /** 群体治疗术、集体隐身术、困魔咒：目标周围几格 */
  def GroupRadius: Int = k(K.groupRadius)
  /**
   * 诱惑之光收服的宝宝最多几只（数值表 rates.tsv 的 tamedMax，谁哪天定的写在表里）。
   * 只算诱惑来的，召唤的（isSummoned）不占名额；上线时多出来的去掉（Character），不满上限前不能再诱惑。
   * 能收哪些怪见 TameMaxHp。
   */
  def TamedMax: Int = Tuning.current.rates(mir.tuning.GlobalRates.tamedMax)
  /**
   * 诱惑来的宝宝不许带的场合（#1515 试炼房、#1570 卧龙山庄）：在这里不能放诱惑之光，带着的诱惑宝宝寄存在身上（召唤的照带）。
   * 许不许在 trial-room.tsv 的 tamedPets（#1580）、manor.tsv 的 manorTamedPets；None = 这里许带。
   */
  def tamedBan(m: mir.data.MapDef): Option[TamedBan] =
    if m.has(mir.data.MapFlag.Trial) && !Tuning.current.trialRoom(mir.tuning.TrialRoomParams.tamedPets) then Some(TamedBan.Trial)
    else ManorRules.barsTamed(m).map(v => TamedBan.Venue(v.name))

  /** 已有 tamed 只诱惑来的宝宝时，诱惑之光为什么一定放不了（放之前提示，不扣蓝）；None 表示还有名额。 */
  def tameCapBlocker(tamed: Int): Option[String] =
    Option.when(tamed >= TamedMax)(s"诱惑来的宝宝最多 $TamedMax 只")
  /**
   * 召唤宝宝每个名额最多几只（数值表 rates.tsv 的 summonsEach；谁占谁的名额见 pets.tsv）。
   * 已经召出更多的不收走，只是不满上限前不能再召。
   */
  def SummonsEach: Int = Tuning.current.rates(mir.tuning.GlobalRates.summonsEach)

  // 召唤品种（12-01 #1539 起按宝宝表 pets.tsv 查）：召出哪种怪、另一种形态、召唤技能、名额、几级起召出。
  // 白虎（用户 11-26 #1336）：原版没有召唤白虎，外观是 1.80 客户端 Mon23 的白虎（Appr 222），贴身物理攻击；
  // 怪物表 monsters.tsv 的属性 #1540 搬表时照大神兽抄（之前是 tools/data/baihu.json 的 StatsFrom），走路出手间隔同神兽。

  /** 这个品种召出来的怪（会变身的是平时那种形态） */
  def petOf(b: PetBreed): MonsterName = Tuning.current.pets.row(b).monster
  def SkeletonPet: MonsterName   = petOf(PetBreed.Skeleton)
  def ShinsuPet: MonsterName     = petOf(PetBreed.Shinsu)
  def WhiteTigerPet: MonsterName = petOf(PetBreed.WhiteTiger)
  /** 大神兽连续多久没仗打变回小神兽（TElfWarriorMonster.Run 6 * 10 * 1000） */
  def ShinsuCalmMs: Int = k(K.shinsuCalmMs)
  /** 召唤怪变身成的另一种形态（小神兽 ↔ 大神兽，原版 g_Config.sDragon1）；不变身的为 None */
  def otherForm(pet: MonsterName): Option[MonsterName] = Tuning.current.pets.otherForm(pet)
  /** 这个召唤技能这次召出哪个品种：按道士等级（如 48 级起召唤骷髅召出白虎） */
  def summonBreed(skill: Skill, casterLevel: Int): PetBreed = Tuning.current.pets.summonFor(skill, casterLevel)
  /** 这个召唤技能这次召出哪种怪 */
  def summonPet(skill: Skill, casterLevel: Int): MonsterName = petOf(summonBreed(skill, casterLevel))
  /** 召唤出来的宝宝是哪个品种（两种形态都认），不是召唤的为 None */
  def breedOf(pet: MonsterName): Option[PetBreed] = Tuning.current.pets.breedOf(pet)
  /** 这个品种占哪个品种的名额（白虎占骷髅的），记成那个品种召出来的怪名 */
  def slotOf(b: PetBreed): MonsterName = petOf(Tuning.current.pets.row(b).slot)
  /** 召出这个品种的技能（宝宝加成按召唤时这个技能的等级算） */
  def skillOf(b: PetBreed): Skill = Tuning.current.pets.row(b).skill
  /** 召唤出来的宝宝占哪个名额（同种计数用；大神兽算神兽，白虎算骷髅），不是召唤的为 None */
  def summonedAs(pet: MonsterName): Option[MonsterName] = breedOf(pet).map(slotOf)
  /** 是不是召唤出来的宝宝（不占诱惑之光的名额） */
  def isSummoned(pet: MonsterName): Boolean = summonedAs(pet).isDefined
  /** 圣言术：怪物等级上限（MagTurnUndeadLevel） */
  def TurnUndeadLevelLimit: Int = k(K.turnUndeadLevelLimit)

  // ---------------- 威力 ----------------

  /**
   * 法师攻击魔法的威力：GetAttackPower(GetPower(MPow) + 魔法下限, 魔法上限 - 下限 + 1)（火球、雷电、地狱火、疾光电影、爆裂火焰、地狱雷光、冰咆哮、火墙每跳），
   * 再乘技能所属职业的「攻击技能」百分比（职业加成表 jobs.tsv，本服法师加强），四舍五入。
   * 这几个威力都吃人物幸运（luck，见 Rules.luckyPower；用户 11-26 #1320 定魔法道术也做）。
   */
  def mcDamage(d: SkillDef, level: Int, mc: Span, luck: Int)(using Rng): Int =
    Rates.jobBonus(d.job).spell(Rules.luckyPower(Rules.skillPower(Rules.magicBase(d.power), level, d.defPower) + mc.lo, mc.hi - mc.lo + 1, luck))

  /** 灵魂火符的威力（道术），再乘道士的「攻击技能」百分比（职业加成表，现在是 100%）。 */
  def scDamage(d: SkillDef, level: Int, sc: Span, luck: Int)(using Rng): Int =
    Rates.jobBonus(d.job).spell(Rules.luckyPower(Rules.skillPower(Rules.magicBase(d.power), level, d.defPower) + sc.lo, sc.hi - sc.lo + 1, luck))

  /** 治愈术、群体治疗术回多少血：GetAttackPower(GetPower(MPow) + 道术下限×2, (上限 - 下限)×2 + 1)。 */
  def heal(d: SkillDef, level: Int, sc: Span, luck: Int)(using Rng): Int =
    val m = k(K.healScMul)
    Rules.luckyPower(Rules.skillPower(Rules.magicBase(d.power), level, d.defPower) + sc.lo * m, (sc.hi - sc.lo) * m + 1, luck)

  /**
   * 治愈术、群体治疗术不是一下回满，而是进目标的「待回治疗量」慢慢回（ObjBase.pas RM_MAGHEALING 与回复节拍）：
   * 放出后 HealingDelayMs 落到目标身上，累计不超过 HealingPoolCap；怎么一拍拍回（和普通药共用一个节拍）见 Refill，
   * 目标血满或死了，没回完的作废。
   */
  def HealingDelayMs: Int = k(K.healDelayMs)
  def HealingPoolCap: Int = k(K.healPoolCap)

  /** 待回治疗量再加一份：加完不到上限就累加，到了就是上限。 */
  def addHealing(pool: Int, amount: Int): Int = if pool + amount < HealingPoolCap then pool + amount else HealingPoolCap

  /** 怪的类别（数值表 monsters.tsv 「类别」列，#1539）：技能伤害比例、圣言术、不死系标记都看它。 */
  def kindOf(d: MonsterDef): MonsterKind = d.kind

  /** 怪在技能伤害比例表里算哪一类（玩家是 Versus.Human，见 SpellCtx.versusOf）。 */
  def versusOf(d: MonsterDef): Versus = Versus.of(kindOf(d))

  /**
   * 魔法打到某类对象的威力：乘技能伤害比例表 tables/spell-vs.tsv 的百分比（#1452）。
   * 原版的雷电术、疾光电影打不死系 ×1.5、地狱雷光只对不死系全额（MagElecBlizzard）都写在表里。
   */
  def versus(d: SkillDef, vs: Versus, power: Int): Int = Tuning.current.spellVs(d.name, vs, power)

  // ---------------- 持续时间（秒） ----------------

  /** 火墙烧多久：GetPower(10) + 魔法随机值/2（10、2 是 skills.tsv 的 fireWallBase、fireWallMcDiv）。 */
  def fireWallSecs(d: SkillDef, level: Int, mc: Span)(using Rng): Int =
    Rules.skillPower(k(K.fireWallBase), level, d.defPower) + Rules.rpow(mc) / k(K.fireWallMcDiv)

  /** 魔法盾持续：GetPower(魔法随机值 + 15)。 */
  def shieldSecs(d: SkillDef, level: Int, mc: Span)(using Rng): Int =
    Rules.skillPower(k(K.shieldBase) + Rules.rpow(mc), level, d.defPower)

  /** 幽灵盾、神圣战甲术持续：GetAttackPower(GetPower13(60) + 道术下限×10, 道术上限 - 下限 + 1)。 */
  def defenceUpSecs(d: SkillDef, level: Int, sc: Span, luck: Int)(using Rng): Int =
    Rules.luckyPower(Rules.skillPower13(k(K.defenceUpBase), level, d.defPower) + sc.lo * k(K.defenceUpScLoMul), sc.hi - sc.lo + 1, luck)

  /** 幽灵盾、神圣战甲术加多少（加在魔防/防御上限）：被加者等级/7 + 1（RecalcAbilitys）。 */
  def defenceUpAmount(targetLevel: Int): Int = targetLevel / k(K.defenceUpLevelDiv) + 1

  /** 隐身术、集体隐身术持续：GetPower13(30) + 道术随机值×3。 */
  def invisibleSecs(d: SkillDef, level: Int, sc: Span)(using Rng): Int =
    Rules.skillPower13(k(K.invisibleBase), level, d.defPower) + Rules.rpow(sc) * k(K.invisibleScMul)

  /** 困魔咒困住多久：GetPower13(40) + 道术随机值×3。 */
  def holyCurtainSecs(d: SkillDef, level: Int, sc: Span)(using Rng): Int =
    Rules.skillPower13(k(K.holyCurtainBase), level, d.defPower) + Rules.rpow(sc) * k(K.holyCurtainScMul)

  /** 绿毒每隔多久掉一次血（毫秒） */
  def PoisonTickMs: Int = k(K.poisonTickMs)

  /**
   * 施毒术下一次毒（用户 11-24 在 #1212 定）：只掷一次道术随机值，持续时间和强度都由它和技能等级确定地算出，技能本身不随机。
   * - 持续秒数：绿毒 GetPower13(40)、红毒 GetPower13(30)（施毒术没有默认威力，按等级是定数），+ 道术随机值×2
   * - 绿毒每跳掉血：道术随机值÷2 + 技能等级 + 1
   * - 红毒挨打加深百分比：10 + 技能等级×5 + 道术随机值÷2
   */
  def poisonDose(d: SkillDef, level: Int, sc: Span, kind: PoisonKind)(using Rng): PoisonDose =
    val roll = Rules.rpow(sc)
    val secs = roll * k(K.poisonSecsScMul)
    val half = roll / k(K.poisonRollDiv)
    kind match
      case PoisonKind.Green => PoisonDose(Rules.skillPower13(k(K.greenPoisonSecsBase), level, d.defPower) + secs, half + level + 1)
      case PoisonKind.Red   => PoisonDose(Rules.skillPower13(k(K.redPoisonSecsBase), level, d.defPower) + secs, k(K.redPoisonBasePct) + level * k(K.redPoisonPerLevelPct) + half)

  /** 中红毒挨打的伤害：加深 pct%（四舍五入）。 */
  def redPoisonDamage(damage: Int, pct: Int): Int = Percent.of(damage, Percent.Whole + pct)

  /** 心灵启示看穿多久：GetPower13(道术随机值×2 + 30)。 */
  def showHpSecs(d: SkillDef, level: Int, sc: Span)(using Rng): Int =
    Rules.skillPower13(Rules.rpow(sc) * k(K.showHpSecsScMul) + k(K.showHpSecsBase), level, d.defPower)

  // ---------------- 成功率 ----------------

  /** 困魔咒能不能困住这只怪：Random(4) + (施法者等级 - 1) > 怪物等级。 */
  def holyCurtainCatches(casterLevel: Int, monsterLevel: Int)(using rng: Rng): Boolean =
    rng.random(k(K.holyCurtainRoll)) + (casterLevel - 1) > monsterLevel

  /** 瞬息移动成功：Random(11) < 等级×2 + 4。 */
  def spaceMoveWorks(level: Int)(using rng: Rng): Boolean = rng.random(k(K.spaceMoveRoll)) < level * k(K.spaceMovePerLevel) + k(K.spaceMoveBase)

  /** 心灵启示成功：Random(6) <= 等级 + 3。 */
  def showHpWorks(level: Int)(using rng: Rng): Boolean = rng.random(k(K.showHpRoll)) <= level + k(K.showHpOddsBase)

  /** 圣言术把不死系直接打死：Random(2) + (施法者等级 - 1) > 怪物等级，怪物等级 < 50，再 Random(100) < 等级×7 + 15 + 等级差。 */
  def turnUndeadKills(casterLevel: Int, monsterLevel: Int, level: Int)(using rng: Rng): Boolean =
    rng.random(k(K.turnUndeadLevelRoll)) + (casterLevel - 1) > monsterLevel &&
      monsterLevel < TurnUndeadLevelLimit &&
      rng.random(Percent.Whole) < level * k(K.turnUndeadPerLevelPct) + k(K.turnUndeadBasePct) + (casterLevel - monsterLevel)

  /** 抗拒火环推开一个比自己等级低的对象：成功时推几格，失败为 None（MagPushArround）。 */
  def repelPush(casterLevel: Int, targetLevel: Int, level: Int)(using rng: Rng): Option[Int] =
    Option.when(casterLevel > targetLevel && rng.random(k(K.repelRoll)) < k(K.repelBase) + level * k(K.repelPerLevel) + (casterLevel - targetLevel)) {
      1 + math.max(0, level - 1) + rng.random(k(K.repelExtraRoll))
    }

  // ---------------- 狮子吼（#1764，GxxM2 服务端 MagGroupMb，数在 skills.tsv lionRoar*） ----------------

  /** 狮子吼吓住自己周围几格内的（方框） */
  def lionRoarRadius(level: Int): Int = k(K.lionRoarRadius)(level)

  /** 狮子吼吓住多少毫秒 */
  def lionRoarMs(level: Int): Int = k(K.lionRoarMs)(level)

  /** 狮子吼吓得住这个等级的对象：不高于 自己等级 − lionRoarLevelGap（不看几率，毒物躲避、怪物免疫另判） */
  def lionRoarCows(casterLevel: Int, targetLevel: Int): Boolean = targetLevel <= casterLevel - LionRoarLevelGap

  /** 狮子吼要对方至少低几级（0 = 同级也吓住） */
  def LionRoarLevelGap: Int = k(K.lionRoarLevelGap)

  /** 狮子吼吓不吓别的玩家、吓不吓宝宝（开关） */
  def LionRoarPlayers: Boolean = k(K.lionRoarPlayers)
  def LionRoarPets: Boolean    = k(K.lionRoarPets)

  // ---------------- 寒冰掌、灭天火、流星火雨（#1765，GxxM2 服务端 MagHbFireBall / MagMakeFireDay / MagMeteoriteRain，数在 skills.tsv） ----------------

  /** 寒冰掌放出后多久打到身上（不按距离） */
  def FrostPalmDelayMs: Int = k(K.frostPalmDelayMs)

  /** 寒冰掌把比自己等级低的推开几格：推不动为 None（Random(20) < 6 + 等级×3 + 等级差 时推 Random(等级) − 1 格，算出不到 1 格不推） */
  def frostPalmPush(casterLevel: Int, targetLevel: Int, level: Int)(using rng: Rng): Option[Int] =
    val gap = casterLevel - targetLevel
    val roll = gap > 0 && rng.random(k(K.frostPalmPushRoll)) < k(K.frostPalmPushBase) + level * k(K.frostPalmPushPerLevel) + gap
    Option.when(roll)(rng.random(math.max(1, level)) - 1).filter(_ > 0)

  /** 寒冰掌打中玩家时掷一次：减不减速（按技能等级的机会 %，#1773） */
  def frostPalmSlows(level: Int)(using rng: Rng): Boolean = rng.random(Percent.Whole) < frostPalmSlowPct(level)

  /** 寒冰掌按技能等级减速的机会（%） */
  def frostPalmSlowPct(level: Int): Int = k(K.frostPalmSlowPct)(level)

  /** 寒冰掌减速持续多少毫秒 */
  def FrostPalmSlowMs: Int = k(K.frostPalmSlowMs)

  /** 减速时走跑一步的时长：平时的 frostPalmSlowStepPct%（用 Pace.stepMs，服务端和客户端共用） */
  def slowedStepMs(ms: Int): Int = Percent.of(ms, k(K.frostPalmSlowStepPct))

  /** 灭天火放出后多久打到身上 */
  def HeavenFireDelayMs: Int = k(K.heavenFireDelayMs)

  /** 灭天火打中时烧掉对方多少魔法值（power 是乘过技能伤害比例、扣魔防之前的威力） */
  def heavenFireDrain(power: Int): Int = Percent.of(power, HeavenFireDrainPct)

  /** 灭天火烧蓝是威力的百分之几（0 = 不烧） */
  def HeavenFireDrainPct: Int = k(K.heavenFireDrainPct)

  /** 流星火雨砸目标周围几格（方框） */
  def MeteorRadius: Int = k(K.meteorRadius)

  /** 流星火雨放出后各砸一下的时刻（毫秒） */
  def meteorHitsMs: Vector[Int] = k(K.meteorHitsMs)

  // ---------------- 气功波、无极真气、噬血术（#1766，GxxM2 服务端 MagPushArround / AbilityUp / MagAbsorbBlood，数在 skills.tsv） ----------------
  // 气功波推人和抗拒火环是同一个 MagPushArround（GxxM2 两者都不推同级），用 repelPush。

  /**
   * 无极真气加多少道术上限：道术下限～上限里取一个数 × ultEnhancerPct（按技能等级）%，取整。
   * 照 GxxM2 AbilityUp(…, 2)：Min(道术上限, GetAttackPower(下限, Max(上限 − 下限, 1) + 1))——吃幸运/诅咒（#1797），
   * 区间比上限多一格再封顶，所以取到上限的机会比别的数略大。
   */
  def ultEnhancerAmount(level: Int, sc: Span, luck: Int)(using Rng): Int =
    val hi = math.max(sc.lo, sc.hi)
    math.min(hi, Rules.luckyPower(sc.lo, math.max(hi - sc.lo, 1) + 1, luck)) * ultEnhancerPct(level) / Percent.Whole

  /** 无极真气按技能等级取道术随机值的百分之几 */
  def ultEnhancerPct(level: Int): Int = k(K.ultEnhancerPct)(level)

  /** 无极真气加道术持续多少毫秒 */
  def ultEnhancerMs(level: Int): Int = k(K.ultEnhancerMs)(level)

  /** 噬血术的威力：GetAttackPower(GetPower(MPow) + 道术下限×2, (上限 − 下限)×2 + 1)，吃幸运，再乘道士的「攻击技能」百分比（职业加成表）。 */
  def bloodBiteDamage(d: SkillDef, level: Int, sc: Span, luck: Int)(using Rng): Int =
    val m = BloodBiteScMul
    Rates.jobBonus(d.job).spell(Rules.luckyPower(Rules.skillPower(Rules.magicBase(d.power), level, d.defPower) + sc.lo * m, (sc.hi - sc.lo) * m + 1, luck))

  /** 噬血术威力里道术乘几 */
  def BloodBiteScMul: Int = k(K.bloodBiteScMul)

  /** 噬血术放出后多久打中、多久在自己身上放吸血光、多久回血（毫秒，都从放出那一刻算） */
  def BloodBiteDelayMs: Int = k(K.bloodBiteDelayMs)
  def BloodBiteSuckMs: Int  = k(K.bloodBiteSuckMs)
  def BloodBiteHealMs: Int  = k(K.bloodBiteHealMs)

  /** 噬血术打中后给自己回多少血（power 是扣魔防之前的威力） */
  def bloodBiteHeal(power: Int): Int = Percent.of(power, BloodBiteHealPct)
  def BloodBiteHealPct: Int          = k(K.bloodBiteHealPct)

  // ---------------- 野蛮冲撞 ----------------

  /** 野蛮冲撞多久能放一次（DoMotaeboTick 的 3 秒） */
  def RushCooldownMs: Int = k(K.rushCooldownMs)

  /** 一次最多冲几格：max(2, 技能等级 + 1)。 */
  def rushSteps(level: Int): Int = math.max(k(K.rushMinSteps), level + 1)

  /** 技能到这一级起，推面前那个时连它身后紧挨的一个也推开一格（DoMotaebo 3 级） */
  def rushPushTwoLevel: Int = k(K.rushPushTwoLevel)

  /** 能不能把挡路的推开一格：比自己等级低，且 Random(20) < 技能等级×4 + 6 + 等级差（DoMotaeboCanMotaebo）。 */
  def rushPushes(casterLevel: Int, targetLevel: Int, level: Int)(using rng: Rng): Boolean =
    casterLevel > targetLevel && rng.random(k(K.rushRoll)) < level * k(K.rushPerLevel) + k(K.rushBase) + (casterLevel - targetLevel)

  /**
   * 撞到的对象挨多少（扣防御前）：Random((n+1)×10) + (n+1)×10。
   * n = 技能等级 + 1 - 推着它走的格数（不小于 0），推得越少撞得越狠。
   */
  def rushImpact(level: Int, pushedSteps: Int)(using rng: Rng): Int =
    val n = math.max(0, level + 1 - pushedSteps)
    val u = k(K.rushImpactUnit)
    rng.random((n + 1) * u) + (n + 1) * u

  /** 空冲撞墙、自己挨多少（扣防御前）：Random(n×10) + (n+1)×3，n = 技能等级 + 1。 */
  def rushCrash(level: Int)(using rng: Rng): Int =
    val n = level + 1
    rng.random(n * k(K.rushCrashRollUnit)) + (n + 1) * k(K.rushCrashPerStep)

  // ---------------- 诱惑之光 ----------------

  /**
   * 诱惑之光能收的怪最大血量上限（含；数值表 rates.tsv 的 tameMaxHp）。
   * 原版按等级挡（MagTammingLevel 50 级、不超过施法者 2 级、不死系不行），用户 11-28 在 #1414 改定：只看血量（不死系也行），
   * 不看怪物和施法者等级；数值表 monsters.tsv「不能诱惑」的怪仍不行（12-01 #1536 起 boss 不另挡）。
   */
  def TameMaxHp: Int = Tuning.current.rates(mir.tuning.GlobalRates.tameMaxHp)

  /**
   * 诱惑之光不收的怪：数值表 monsters.tsv 「不能诱惑」写了「是」的（#1535；按名字精确认，变体单写，#1539）。
   * 练功师、宝箱、稻草人类（摆设性质的怪）和猪洞 boss 触龙神是用户 11-28 在 #1414 定的；暗之牛魔王、沃玛教主1 是 12-01 #1536 去掉「boss 不收」时
   * 为了行为不变补上的（boss 里只有它俩血量在 tameMaxHp 以内）；鸡、鹿、羊、狼、护卫（原版 Animal，原来代码按 Race 认）和
   * 稻草人1（原来按本名连带）是 12-01 #1539 写进名单的。
   */
  def isTameBarred(name: MonsterName): Boolean =
    Tuning.current.monsters.flagged(mir.tuning.MonsterFlag.NoTame)(name)

  /** 「不能诱惑」名单里的怪（技能说明用）：按显示名去重，等级低的在前。 */
  def tameBarredShown: List[MonsterName] =
    val t = Tuning.current.monsters
    t.flagged(mir.tuning.MonsterFlag.NoTame).toList.flatMap(t.monster).sortBy(d => (d.level, d.display.value)).map(_.display).distinct

  /** 最大血量低于这个数的怪，收服那一关都按 tameRollMin 算、收服概率一样（说明用）：(tameRollMin + 1) × tameHpUnit。 */
  def TameFlatBelowHp: Int = (k(K.tameRollMin) + 1) * k(K.tameHpUnit)

  /** 诱惑之光眼里这只怪属于哪一类。 */
  enum TameKind:
    /** 能不能收只看血量 */
    case Ordinary
    /** 数值表里写了不能诱惑的（isTameBarred） */
    case Barred(name: MonsterName)

  /** 诱惑之光的对象：最大血量和类别（不看等级、不分不死系，#1414）。 */
  final case class TameTarget(maxHp: Int, kind: TameKind)

  object TameTarget:
    def of(d: MonsterDef, maxHp: Int): TameTarget =
      TameTarget(maxHp, if isTameBarred(d.name) then TameKind.Barred(d.name) else TameKind.Ordinary)

  /** 诱惑一次的结果。 */
  enum TameOutcome:
    /** 收为宝宝 */
    case Tamed
    /** 被定住若干秒（原版 HolySeize：不动不打，挨打解除） */
    case Seized(secs: Int)
    /** 发狂若干秒（原版 CrazyMode：见谁打谁） */
    case Crazy(secs: Int)
    /** 被诱惑之光打死（原版小概率） */
    case Killed
    /** 什么也没发生 */
    case NoEffect

  /**
   * 诱惑之光为什么一定不会成功（放之前就告诉玩家，不扣蓝）；None 表示有机会。
   * 原版这些情况也会走一遍流程、可能定住或惹怒怪物，这里改成直接提示，免得白放。
   */
  def tameBlocker(t: TameTarget): Option[String] = t.kind match
    case TameKind.Barred(n) => Some(s"${n.value}不能诱惑")
    case TameKind.Ordinary =>
      Option.when(t.maxHp > TameMaxHp)(s"$TameMaxHp 血以上的怪不能诱惑")

  /** 原版收服那一关的 n：Random(n) == 0 才收服，n = 最大血量/100（≤2 取 2，否则翻倍）。 */
  private def tameRollSize(maxHp: Int): Int =
    val n0  = maxHp / k(K.tameHpUnit)
    val min = k(K.tameRollMin)
    if n0 <= min then min else n0 * k(K.tameRollMul)

  /**
   * 诱惑一只怪（MagTamming，不可诱惑的情况已由 tameBlocker 挡掉）：
   * 1. Random(4 - 技能等级) == 0 才起作用（3 级必起作用）；
   * 2. 一半机会只是定住 (技能等级×5 + 10) 秒；
   * 3. 另一半：Random(3) != 0 时惹怒（发狂 10–29 秒）；
   * 4. 收服：Random(n) == 0，n 见 tameRollSize；失败时 1/14 被打死。
   * 原版第 3、4 步之间还有一关「Random(施法者等级 + 20 + 技能等级×5) > 怪物等级 + 10」，用户 11-28 在 #1414 定去掉：成功率只看血量和技能等级。
   */
  def tame(level: Int, t: TameTarget)(using rng: Rng): TameOutcome =
    // 倍率：先按「原版收服概率 × Rates.tame」判一次；没收服再走原版流程决定定住/发狂/打死（流程里的收服改为没效果）
    if rng.random(1_000_000) < math.round(tameChance(level, t) * 1_000_000).toInt then TameOutcome.Tamed
    else
      tameOriginal(level, t) match
        case TameOutcome.Tamed => TameOutcome.NoEffect
        case other             => other

  /** 一次诱惑收服的概率（含倍率，最高 1）：各关相乘 × Rates.tame。一定不行的由 tameBlocker 挡。 */
  def tameChance(level: Int, t: TameTarget): Double =
    math.min(1.0, 1.0 / (k(K.tameHitRollBase) - level) * (1.0 / k(K.tameSeizeOdds)) * (1.0 / k(K.tameCrazyOdds)) / tameRollSize(t.maxHp) * Rates.tame)

  /** 原版 MagTamming 的流程（去掉等级那一关，#1414；技能说明用它算定住、发狂、打死的概率）。 */
  def tameOriginal(level: Int, t: TameTarget)(using rng: Rng): TameOutcome =
    if rng.random(k(K.tameHitRollBase) - level) != 0 then TameOutcome.NoEffect
    else if rng.random(k(K.tameSeizeOdds)) != 0 then TameOutcome.Seized(level * k(K.tameSeizePerLevel) + k(K.tameSeizeBase))
    else if rng.random(k(K.tameCrazyOdds)) != 0 then TameOutcome.Crazy(rng.random(k(K.tameCrazyRoll)) + k(K.tameCrazyBase))
    else if rng.random(tameRollSize(t.maxHp)) == 0 then TameOutcome.Tamed
    else if rng.random(k(K.tameKillOdds)) == 0 then TameOutcome.Killed
    else TameOutcome.NoEffect

  /**
   * 魔法盾某技能等级的数值：挡掉的伤害百分比（挨打至少还掉 1 点）、一个盾最多挡多少点（挡满就破，原版没有上限）。
   * 数值表 tables/magic-shield.tsv，谁哪天定的写在表里。
   */
  def shield(level: Int): ShieldLevel = Tuning.current.shield(level)

  /** 开着魔法盾挨一下：taken 实际掉的血，absorbed 这个盾累计挡掉的，broken 这下之后盾破了。 */
  final case class ShieldHit(taken: Int, absorbed: Int, broken: Boolean)

  /** 挡掉表里的比例（还掉的部分四舍五入、至少 1 点），但不超过盾剩下的量；挡满上限就破。 */
  def shieldHit(level: Int, absorbedSoFar: Int, incoming: Int): ShieldHit =
    val s     = shield(level)
    val cap   = s.cap
    val would = incoming - math.max(1, Percent.of(incoming, Percent.Whole - s.absorbPct))
    val block = math.max(0, math.min(would, cap - absorbedSoFar))
    val total = absorbedSoFar + block
    ShieldHit(incoming - block, total, total >= cap)

  /** 这个品种的成长（宝宝成长表 tables/pets.tsv，数值和谁哪天定的写在表里） */
  def growthOf(b: PetBreed): SummonGrowth = Tuning.current.pets(b)

  /** 召唤出来的这种宝宝按哪份成长算（神兽两种形态同一份；不是召唤的按骷髅）。 */
  def growthOf(pet: MonsterName): SummonGrowth =
    growthOf(breedOf(pet).getOrElse(PetBreed.Skeleton))

  /**
   * 召唤出来的宝宝：血、攻击、防御魔防各按自己那份成长 × 底数折扣 × 道术加成；技能等级加成只乘血量和攻击。
   * 几个倍数先乘在一起再四舍五入一次。
   */
  def summonedBody(base: MonsterDef, level: Int, scMax: Int): PetBody =
    val g     = growthOf(base.name)
    val lv    = g.levelBoost(level)
    val guard = g.guard.base * g.guard.scBoost(scMax)
    PetBody(
      scaled(base.hp, g.hp.base * (lv * g.hp.scBoost(scMax))),
      scaled(base.dc, g.attack.base * (lv * g.attack.scBoost(scMax))),
      scaled(base.ac, guard),
      scaled(base.mac, guard)
    )

  private def scaled(v: Int, k: Double): Int    = math.floor(v * k + 0.5).toInt
  private def scaled(s: Span, k: Double): Span = Span(scaled(s.lo, k), scaled(s.hi, k))

  /** 召唤骷髅的走路、出手间隔（毫秒）：1200 - 技能等级×250（0 级 1200、3 级 450）、3000 - 技能等级×600（0 级 3000、3 级 1200）（WhiteSkeleton.cs RecalcAbilitys；出手 #1276）。 */
  def skeletonWalkMs(level: Int): Int = k(K.skeletonWalkBaseMs) - level * k(K.skeletonWalkPerLevelMs)
  def skeletonHitMs(level: Int): Int  = k(K.skeletonHitBaseMs) - level * k(K.skeletonHitPerLevelMs)

  /** 宝宝往主人身边赶时每格最多多少毫秒：只有召唤骷髅加快（Rates.petCatchUpMs，#1275），别的宝宝照自己的走路间隔。 */
  def catchUpMs(pet: MonsterName): Option[Int] =
    breedOf(pet).filter(_ == PetBreed.Skeleton).map(_ => Rates.petCatchUpMs)

  /** 收服后宝宝走路、出手间隔的上限（毫秒）：1500 - 等级×200、2000 - 等级×200。 */
  def petWalkCap(level: Int): Int   = k(K.petWalkCapBaseMs) - level * k(K.petWalkCapPerLevelMs)
  def petAttackCap(level: Int): Int = k(K.petHitCapBaseMs) - level * k(K.petHitCapPerLevelMs)

  /** 神兽两种形态的走路、出手间隔（毫秒），level 是宝宝等级（召唤技能等级）：500 - 等级×50、1500 - 等级×100（ObjMon.pas ResetElfMon）。 */
  def shinsuWalkMs(level: Int): Int = k(K.shinsuWalkBaseMs) - level * k(K.shinsuWalkPerLevelMs)
  def shinsuHitMs(level: Int): Int  = k(K.shinsuHitBaseMs) - level * k(K.shinsuHitPerLevelMs)

/** 诱惑来的宝宝不许带的场合（SpellRules.tamedBan） */
enum TamedBan(val castRefusal: String, val parkedNote: Int => String):
  case Trial extends TamedBan("试炼房里不能诱惑宝宝", n => s"诱惑来的宝宝不进试炼房，$n 只先寄存着，出了试炼房就回到你身边")
  /** 花钱进的场所（卧龙山庄、火龙神殿，manor.tsv 一列一个，#1759） */
  case Venue(place: String) extends TamedBan(s"${place}里不能诱惑宝宝", n => s"诱惑来的宝宝不进$place，$n 只先寄存着，出了${place}就回到你身边")
