package mir.rules

import mir.core.Cell
import mir.data.Span
import mir.model.Skill
import mir.tuning.{AttackSpell, BotMark, BotParams, BotPlay, Builtin, PoolMove, SupportSpell, Tables, Tuning, Versus}
import zio.test.*

/**
 * 出招打分（#1851，人机和玩家智能挂机共用的 CastScore）：用一个假局面直接算，不跑世界。
 * 每招打一个对象的伤害由假局面直接给（换掉 AttackBoard.estimate，dmg 表，不死系另乘 undeadPct），只看打分和挑法对不对；
 * 伤害公式本身（期望威力、扣魔防）和局面原始数据到预计数（Estimate）在最后两条对着 SpellRules 核。
 */
object CastScoreSpec extends ZIOSpecDefault:
  final case class Thing(cell: Cell, hp: Int = 1000, person: Boolean = false, undead: Boolean = false,
                                 slowed: Boolean = false, poisonable: Boolean = true, worth: Int = 100,
                                 level: Int = 49, mending: Int = 0, armor: Set[Skill] = Set.empty, maxHp: Int = 1000)

  /** 各招打一下的伤害（不死系雷电另 ×1.5，同 spell-vs.tsv） */
  private val dmg: Map[Skill, Int] = Map(
    Skill.HeavenFire -> 100, Skill.MeteorRain -> 40, Skill.IceStorm -> 50, Skill.Thunder -> 60, Skill.FireWall -> 20,
    Skill.FrostPalm -> 30, Skill.ThunderStorm -> 40, Skill.SoulFireBall -> 50, Skill.BloodBite -> 50, Skill.FireBall -> 10
  )

  private final case class Fake(
      me: Cell,
      foes: Vector[Thing],
      notReady: Set[Skill] = Set.empty,
      fire: Set[Cell] = Set.empty,
      manaCost: Int = 0,
      roll: Rng = Rng.lowest,
      aimable: Thing => Boolean = _ => true,
      allies: Vector[Thing] = Vector.empty,
      masters: Vector[Thing] = Vector.empty,
      mates: Vector[Thing] = Vector.empty,
      healAmount: Int = 0,
      enhancePct: Int = 0,
      pets: Set[Skill] = Set.empty,
      spared: Vector[Thing] = Vector.empty,
      costs: Map[Skill, Int] = Map.empty,
      cooldowns: Map[Skill, Int] = Map.empty
  ) extends SupportBoard[Thing]:
    self =>
    def kin: Iterable[(Thing, Kin)]            = allies.map(_ -> Kin.Ally) ++ masters.map(_ -> Kin.Master) ++ mates.map(_ -> Kin.Mate)
    def canSummon(s: Skill): Boolean           = pets(s)
    def level(a: Thing): Int                   = a.level
    def mending(a: Thing): Int                 = a.mending
    def armored(s: Skill, a: Thing): Boolean   = a.armor(s)
    def enhanced: Boolean                      = enhancePct == 0
    def cellOf(a: Thing): Cell          = a.cell
    def isPerson(a: Thing): Boolean     = a.person
    def isSlowed(a: Thing): Boolean     = a.slowed
    def canPoison(a: Thing): Boolean    = a.poisonable
    def aims: Iterable[Thing]           = foes.filter(aimable)
    def burning(c: Cell): Boolean       = fire(c)
    def worth(a: Thing): Worth          = Worth(a.worth)
    def hp(a: Thing): Int               = a.hp
    def maxHp(a: Thing): Int            = a.maxHp
    def guard(a: Thing): Guard          = Guard(Versus.Common, Span.zero)
    def learned(s: Skill): Option[(mir.data.SkillDef, Int)] = None
    def caster: Option[Caster]          = None
    def ready(s: Skill): Boolean        = !notReady(s)
    def rng: Rng                        = roll
    // 伤害、蓝耗这些直接给，只测打分
    override private[rules] lazy val estimate: Effects[Thing] = new Effects[Thing]:
      def damage(s: Skill, a: Thing): Hp =
        val d = dmg.getOrElse(s, 0)
        Hp(
          if a.undead && (s == Skill.Thunder || s == Skill.ThunderStorm) then d * 3 / 2
          else if !a.undead && s == Skill.ThunderStorm then d / 10
          else d
        )
      def poison: Hp                         = Hp(300)
      def bloodHeal: Hp                      = Hp.zero
      def heal: Hp                           = Hp(self.healAmount.toLong)
      def myMaxHp: Int                       = 1000
      def mana(s: Skill): Int                = costs.getOrElse(s, manaCost)
      def cooldown(s: Skill): Int            = cooldowns.getOrElse(s, 0)
      def enhancePct(enhanced: Boolean): Int = if enhanced then 0 else self.enhancePct

  private val me = Cell(50, 50)
  private def at(dx: Int, dy: Int): Thing = Thing(Cell(50 + dx, 50 + dy))
  private def any(ms: PoolMove*): Vector[BotPlay[PoolMove]] = ms.toVector.map(BotPlay.any)
  private val wizard = any(AttackSpell.HeavenFire, AttackSpell.MeteorRain, AttackSpell.IceStorm, AttackSpell.Thunder, AttackSpell.FireWall, AttackSpell.ThunderStorm, AttackSpell.FireBall)

  /** 标准列改几个键后的打法（固定选最高分，免得抽签干扰） */
  private def tuned(kv: (String, String)*): Tables =
    val all = (("castSharpness" -> "最高") +: kv).toMap
    val file = Builtin.files(BotParams.File).split("\n", -1).map { line =>
      val c = line.split("\t", -1)
      all.get(c.head).fold(line)(v => c.updated(1, v).mkString("\t"))
    }.mkString("\n")
    Tables.decode(Builtin.files.updated(BotParams.File, file)).fold(e => throw new AssertionError(e.mkString("；")), identity)

  private def best(plays: Vector[BotPlay[PoolMove]], b: Fake, kv: (String, String)*): Option[Pick[Thing]] =
    Tuning.withTables(tuned(kv*)) {
      given BotTactics = BotTactics.standard
      CastScore.decide(plays, b).picked
    }

  private def skillOf(p: Option[Pick[Thing]]): Option[Skill] = p.map(_.skill)


  def spec = suite("攻击招打分 CastScore（#1851）")(
    test("走位用的「站到别处、过一会儿能放的最好一招」（#1853）：火墙施法距离内都有分（#1860 去掉 fireWallNear），站出施法距离就没有；到那时还在冷却的招不算；不耗随机数") {
      val foe   = at(4, 0)
      val b     = Fake(me, Vector(foe))
      val plays = any(AttackSpell.FireWall, AttackSpell.HeavenFire)
      def top(stand: Cell, ready: Skill => Boolean) = Tuning.withTables(tuned()) {
        given BotTactics = BotTactics.standard
        CastScore.top(plays, b, CastScore.Stance(stand, ready)).value
      }
      val wallOnly: Skill => Boolean = _ == Skill.FireWall
      assertTrue(
        top(me, wallOnly) > 0L,
        top(Cell(foe.cell.x - SpellRules.CastRange - 1, 50), wallOnly) == 0L,
        top(me, _ => true) > 0L, top(me, _ => false) == 0L
      )
    },
    test("单个怪挑单体伤害最高的（灭天火）；一群挤在一起挑流星火雨，落在打到最多的那只身上；不死系挑雷电") {
      val one   = Fake(me, Vector(at(4, 0)))
      val pack  = Vector(at(5, 0), at(5, 1), at(6, 0), at(6, 1), at(4, 4))
      val group = Fake(me, pack)
      val dead  = Fake(me, Vector(at(4, 0).copy(undead = true)), notReady = Set(Skill.HeavenFire))
      val g     = best(wizard, group)
      assertTrue(
        skillOf(best(wizard, one)).contains(Skill.HeavenFire),
        skillOf(g).contains(Skill.MeteorRain), g.flatMap(_.target).exists(t => Set(Cell(5 + 50, 50), Cell(55, 51), Cell(56, 50), Cell(56, 51))(t.cell)),
        skillOf(best(wizard, dead)).contains(Skill.Thunder)
      )
    },
    test("放不出来的（冷却、没蓝）和超出施法距离的不参与；都放不了为空") {
      val far = Fake(me, Vector(at(SpellRules.CastRange + 1, 0)))
      val cd  = Fake(me, Vector(at(3, 0)), notReady = Set(Skill.HeavenFire, Skill.MeteorRain))
      assertTrue(
        best(wizard.filter(_.move != AttackSpell.ThunderStorm), far).isEmpty,
        skillOf(best(wizard, cd)).contains(Skill.Thunder),
        best(wizard, Fake(me, Vector(at(3, 0)), notReady = Skill.values.toSet)).isEmpty
      )
    },
    test("地狱雷光只算自己身边一圈：身边一群不死系时挑它，不死系少（打非不死系一成伤害）就不挑") {
      val r      = SpellRules.ThunderStormRadius
      val undead = Fake(me, Vector(at(1, 0), at(0, 1), at(-1, 0), at(r, r), at(-r, 0)).map(_.copy(undead = true)), notReady = Set(Skill.HeavenFire, Skill.MeteorRain))
      val living = undead.copy(foes = undead.foes.map(_.copy(undead = false)))
      assertTrue(skillOf(best(wizard, undead)).contains(Skill.ThunderStorm), !skillOf(best(wizard, living)).contains(Skill.ThunderStorm))
    },
    test("伤害不超过剩下的血，打得死再加 killBonusPct%：残血的小怪先收掉") {
      val weak  = at(3, 0).copy(hp = 50)
      val tough = at(-3, 0).copy(hp = 5000)
      val b     = Fake(me, Vector(weak, tough))
      val single = any(AttackSpell.Thunder)
      // 雷电打 60：残血那只只算 50 血，加 killBonusPct（打得死）；默认 50% → 75 > 60
      assertTrue(
        best(single, b).flatMap(_.target).contains(weak),
        best(single, b, "killBonusPct" -> "0").flatMap(_.target).contains(tough)
      )
    },
    test("「@人/@怪」只瞄、只算那一类；寒冰掌只打人，没在减速的另算减速分") {
      val man   = at(3, 0).copy(person = true)
      val beast = at(-3, 0)
      val b     = Fake(me, Vector(man, beast))
      val merc  = Vector(BotPlay(AttackSpell.Thunder, Some(BotMark.Beast)), BotPlay(AttackSpell.IceStorm, Some(BotMark.Person)))
      val frost = any(AttackSpell.FrostPalm, AttackSpell.IceStorm)
      assertTrue(
        best(merc, b.copy(foes = Vector(man))).map(p => (p.skill, p.target)) == Some((Skill.IceStorm, Some(man))),
        best(merc, b.copy(foes = Vector(beast))).map(p => (p.skill, p.target)) == Some((Skill.Thunder, Some(beast))),
        skillOf(best(any(AttackSpell.FrostPalm), b.copy(foes = Vector(beast)))).isEmpty,
        // 寒冰掌 30 + 减速（这一下 × slowWorthPct 200%）= 90 > 冰咆哮 50；已在减速就只有 30
        skillOf(best(frost, b.copy(foes = Vector(man)))).contains(Skill.FrostPalm),
        skillOf(best(frost, b.copy(foes = Vector(man.copy(slowed = true))))).contains(Skill.IceStorm)
      )
    },
    test("火墙铺在施法距离内、脚下没火的敌人脚下（#1860 不再限 2 格内），十字五格里的都算，按 fireWallTicks 跳") {
      val near  = at(1, 0)
      val side  = at(1, 1)
      val far   = at(4, 0)
      val wall  = any(AttackSpell.FireWall)
      val b     = Fake(me, Vector(near, side, far))
      val p     = best(wall, b)
      assertTrue(
        p.flatMap(_.target).exists(t => t == near || t == side),
        p.map(_.score.value).contains(2L * 20 * 2 * 1000), // 两个在十字里 × 20 伤害 × 2 跳，各占血上限 1000 的 4% → 40000 分
        best(wall, b.copy(fire = Set(near.cell, side.cell))).flatMap(_.target).contains(far),
        best(wall, Fake(me, Vector(far))).flatMap(_.target).contains(far),
        best(wall, Fake(me, Vector(at(SpellRules.CastRange + 1, 0)))).isEmpty
      )
    },
    test("范围招落点范围里有打得到却不该打的（路人、自己的宝宝，#1860）：这个落点不算") {
      val pack  = Vector(at(5, 0), at(5, 1), at(6, 0))
      val lone  = at(-4, 0)
      val by    = at(6, 1)
      val b     = Fake(me, pack :+ lone, spared = Vector(by))
      val ice   = best(any(AttackSpell.IceStorm), b)
      val storm = best(any(AttackSpell.ThunderStorm), Fake(me, Vector(at(1, 0).copy(undead = true)), spared = Vector(at(0, 1))))
      assertTrue(
        // 怪堆旁边站着路人：冰咆哮只能落在炸不到他的地方（这里只剩单独那只）
        ice.flatMap(_.target).contains(lone),
        best(any(AttackSpell.IceStorm), b.copy(spared = Vector.empty)).flatMap(_.target).exists(pack.contains),
        storm.isEmpty,
        best(any(AttackSpell.FireWall), Fake(me, Vector(at(2, 0)), spared = Vector(at(3, 0)))).isEmpty
      )
    },
    test("分一样（一下都打得死）先挑省蓝的、再挑冷却短的（#1860：秒杀小怪时别拿流星火雨、灭天火去打）") {
      val b    = Fake(me, Vector(at(3, 0).copy(hp = 50)))
      val cost = b.copy(costs = Map(Skill.HeavenFire -> 30, Skill.MeteorRain -> 40, Skill.IceStorm -> 20, Skill.Thunder -> 10))
      val cd   = b.copy(cooldowns = Map(Skill.HeavenFire -> 3000, Skill.MeteorRain -> 10000))
      assertTrue(
        skillOf(best(wizard, cost)).contains(Skill.Thunder),
        skillOf(best(wizard, cd)).exists(k => k == Skill.IceStorm || k == Skill.Thunder)
      )
    },
    test("下毒按毒的总伤害（不超过剩血）× poisonWorthPct；中不了毒的不瞄") {
      val taoist = any(AttackSpell.Poisoning, AttackSpell.SoulFireBall)
      val b      = Fake(me, Vector(at(3, 0)))
      assertTrue(
        skillOf(best(taoist, b)).contains(Skill.Poisoning),
        skillOf(best(taoist, b.copy(foes = Vector(at(3, 0).copy(poisonable = false))))).contains(Skill.SoulFireBall),
        skillOf(best(taoist, b, "poisonWorthPct" -> "10")).contains(Skill.SoulFireBall)
      )
    },
    test("对象价值乘进分：价值 0 的（别人的怪、路人）范围招顺带打到不加分；省蓝扣分") {
      val mine   = at(4, 0)
      val other  = at(4, 1).copy(worth = 0)
      val b      = Fake(me, Vector(mine, other))
      val ice    = best(any(AttackSpell.IceStorm), b)
      val costly = best(any(AttackSpell.IceStorm), b.copy(manaCost = 100), "manaWorth" -> "1000")
      assertTrue(ice.map(_.score.value).contains(50_000L), costly.isEmpty) // 50 伤害占血上限 1000 的 5% × 价值 100（1% 算 10000 分）
    },
    test("锐度（用户 12-09 16:14）：「最高」固定选最高分；写数字时只在入围门槛内按分的 k 次方抽，门槛外的一次都抽不到") {
      // 单体：灭天火 100、雷电 60、火球 10
      val b     = Fake(me, Vector(at(3, 0)), notReady = Set(Skill.MeteorRain, Skill.IceStorm, Skill.FireWall, Skill.ThunderStorm))
      val rng   = Rng.seeded(42)
      val draws = (1 to 500).toVector.flatMap(_ => skillOf(best(wizard, b.copy(roll = rng), "castSharpness" -> "1", "castShortlistPct" -> "50")))
      val top   = (1 to 50).toVector.flatMap(_ => skillOf(best(wizard, b.copy(roll = Rng.seeded(7)))))
      assertTrue(
        draws.toSet == Set(Skill.HeavenFire, Skill.Thunder),
        draws.count(_ == Skill.HeavenFire) > draws.count(_ == Skill.Thunder),
        top.toSet == Set(Skill.HeavenFire)
      )
    },
    test("治愈（#1852）：按回得上的血（扣掉待回的）× 自己人价值，和攻击同一把尺子比；残血的另加（加防不加）；队友和自己人一起按分比（#1965 起不分档）") {
      val taoist = any(SupportSpell.Healing, AttackSpell.SoulFireBall)
      val foe    = at(5, 0)
      val hurt   = at(1, 0).copy(hp = 700)                  // 少 300
      val scrape = at(1, 0).copy(hp = 990)                  // 少 10
      val low    = at(-1, 0).copy(hp = 200)                 // 残血（低于 30%）
      val b      = Fake(me, Vector(foe), healAmount = 100)
      val ward   = at(2, 2).copy(hp = 500)
      assertTrue(
        // 治愈 100 × healWorthPct 300% > 火符 50
        best(taoist, b.copy(allies = Vector(hurt))).map(p => (p.skill, p.target)) == Some((Skill.Healing, Some(hurt))),
        // 只少 10 血：治愈只算 10 × 300% = 30，火符 50 高
        skillOf(best(taoist, b.copy(allies = Vector(scrape)))).contains(Skill.SoulFireBall),
        // 待回的血已经够补上少掉的：不加
        skillOf(best(taoist, b.copy(allies = Vector(hurt.copy(mending = 300))))).contains(Skill.SoulFireBall),
        // 两个都少血且都回得满 100：残血的价值另加 worthLowHp，先加它
        best(any(SupportSpell.Healing), b.copy(allies = Vector(hurt, low))).flatMap(_.target).contains(low),
        // 自己人只少 10、队友少 500：一起按分比（#1965 前队友要等自己人都不用加才轮到），先加队友
        best(any(SupportSpell.Healing), b.copy(allies = Vector(scrape), mates = Vector(ward))).flatMap(_.target).contains(ward),
        best(any(SupportSpell.Healing), b.copy(allies = Vector(at(1, 0)), mates = Vector(ward))).flatMap(_.target).contains(ward),
        // 超出施法距离的不加
        best(any(SupportSpell.Healing), b.copy(allies = Vector(at(SpellRules.CastRange + 1, 0).copy(hp = 100)))).isEmpty
      )
    },
    test("主人、自己、队友（#1965，用户 12-14 16:26）：价值依次降低，和别的出招一起按分比；主人只少一点血时先救残血的队友，同样掉一半先主人、再自己、再队友") {
      val t      = BotTactics.standard
      val heal   = any(SupportSpell.Healing)
      val b      = Fake(me, Vector.empty, healAmount = 300)
      val master = at(1, 0).copy(hp = 990)                       // 99% 血
      val dying  = at(-1, 0).copy(hp = 80, maxHp = 800)          // 10% 血、残血
      val half   = (dx: Int) => at(dx, 1).copy(hp = 500)         // 掉一半，不算残血
      def target(x: Fake) = best(heal, x).flatMap(_.target)
      // 主人 99%：120 × 10 × 300% ÷ 1000；队友 10%：(60 + 100) × 300 × 300% ÷ 800
      val masterScore = t(BotParams.worthAllyMaster).toLong * 30 * 100 * 100 / 1000
      val dyingScore  = (t(BotParams.worthAllyMate) + t(BotParams.worthLowHp)).toLong * 900 * 100 * 100 / 800
      assertTrue(
        t(BotParams.worthAllyMaster) > t(BotParams.worthAlly), t(BotParams.worthAlly) > t(BotParams.worthAllyMate),
        best(heal, b.copy(masters = Vector(master), mates = Vector(dying))).map(p => (p.target, p.score.value)) == Some((Some(dying), dyingScore)),
        best(heal, b.copy(masters = Vector(master))).map(_.score.value).contains(masterScore),
        // 同样掉一半：主人 > 自己 > 队友
        target(b.copy(masters = Vector(half(1)), mates = Vector(half(-1)))).contains(half(1)),
        target(b.copy(allies = Vector(half(2)), mates = Vector(half(-1)))).contains(half(2)),
        target(b.copy(masters = Vector(half(1)), allies = Vector(half(2)))).contains(half(1))
      )
    },
    test("加防覆盖到队友也算分（#1965）：一个人的主人离得远，落在自己和队友中间盖住两个比只盖主人分高") {
      val armor  = any(SupportSpell.HolyArmor)
      val r      = SpellRules.DefenceRadius
      val master = at(-r - 2, 0)
      val self   = at(0, 1)
      val mate   = at(1, 1)
      val b      = Fake(me, Vector.empty, allies = Vector(self), masters = Vector(master), mates = Vector(mate))
      assertTrue(best(armor, b).flatMap(_.target).exists(t => t == self || t == mate))
    },
    test("神圣战甲、幽灵盾（#1852）：落在哪个自己人身上，周围几格内还没有的都算；加的防 × armorHits；都有了就不放") {
      val r     = SpellRules.DefenceRadius
      val a1    = at(1, 0)
      val a2    = at(1 + r, 0)
      val lone  = at(-1 - r - 1, 0)
      val armor = any(SupportSpell.HolyArmor)
      val b     = Fake(me, Vector.empty, allies = Vector(lone, a1, a2))
      val per   = SpellRules.defenceUpAmount(49).toLong * BotTactics.standard(BotParams.armorHits) * 1000 // 49 级加 8 点 × armorHits 挡掉的血，占血上限 1000 的百分数 × 100
      val p     = best(armor, b)
      assertTrue(
        p.flatMap(_.target).exists(t => t == a1 || t == a2), p.map(_.score.value).contains(2 * per),
        best(armor, b.copy(allies = b.allies.map(_.copy(armor = Set(Skill.HolyArmor))))).isEmpty,
        // 幽灵盾只看有没有幽灵盾
        best(any(SupportSpell.SoulShield), b.copy(allies = b.allies.map(_.copy(armor = Set(Skill.HolyArmor))))).map(_.score.value).contains(2 * per),
        best(armor, b, "armorHits" -> "0").isEmpty
      )
    },
    test("补召、无极真气（#1852）：补召按多一个满血自己人 × summonWorthPct%，名额满了不放；无极真气按这一下最好的攻击招 × 多打几成 × enhanceHits 下，身上有了、没攻击招可放时不放") {
      val all = any(SupportSpell.SummonSkeleton, SupportSpell.SummonShinsu, SupportSpell.UltEnhancer, AttackSpell.SoulFireBall)
      val b   = Fake(me, Vector(at(5, 0)))
      val t   = BotTactics.standard
      assertTrue(
        best(all, b.copy(pets = Set(Skill.SummonShinsu))).map(p => (p.skill, p.score.value)) == Some((Skill.SummonShinsu, t(BotParams.worthAlly).toLong * t(BotParams.summonWorthPct) * 100)),
        skillOf(best(all, b)).contains(Skill.SoulFireBall),
        // 火符 50 血占 5% = 50000 分；加 30% × enhanceHits 下
        best(all, b.copy(enhancePct = 30)).map(p => (p.skill, p.score.value)) == Some((Skill.UltEnhancer, 50_000L * 30 * t(BotParams.enhanceHits) / 100)),
        best(any(SupportSpell.UltEnhancer), b.copy(enhancePct = 30, foes = Vector.empty)).isEmpty,
        skillOf(best(all, b.copy(pets = Set(Skill.SummonSkeleton)), "summonWorthPct" -> "4")).contains(Skill.SoulFireBall)
      )
    },
    test("按占血上限算（#1852，用户 12-09 17:51）：打血厚的人几百血不如给血少的同伴回几十血") {
      val tank   = at(4, 0).copy(person = true, hp = 100_000, maxHp = 100_000, worth = 1000)
      val buddy  = at(1, 0).copy(hp = 700)
      val taoist = any(SupportSpell.Healing, AttackSpell.Poisoning, AttackSpell.SoulFireBall)
      val b      = Fake(me, Vector(tank), allies = Vector(buddy), healAmount = 90)
      assertTrue(skillOf(best(taoist, b)).contains(Skill.Healing))
    },
    test("伤害估算：期望威力取随机数两头的平均，扣平均魔防，再乘技能伤害比例") {
      val d    = Tuning.current.skillDefs.named("雷电术").get
      val mc   = Span(20, 40)
      val pw   = CastScore.power(Skill.Thunder, d, 3, mc, Span.zero, 0)
      val lo   = SpellRules.mcDamage(d, 3, mc, 0)(using Rng.lowest)
      val hi   = SpellRules.mcDamage(d, 3, mc, 0)(using Rng.highest)
      val hit  = CastScore.hit(d, pw, Versus.Common, Span(10, 10))
      val dead = CastScore.hit(d, pw, Versus.Undead, Span.zero)
      assertTrue(pw == (lo + hi) / 2, hit == SpellRules.versus(d, Versus.Common, pw) - 10, dead > pw)
    },
    test("局面只给原始数据（#1861）：伤害、蓝耗、冷却由 CastScore 照技能表和属性现算；不知道自己属性时威力按 0") {
      val d   = Tuning.current.skillDefs.named("雷电术").get
      val mc  = Span(20, 40)
      val mac = Span(10, 10)
      final class Raw(known: Option[Caster]) extends AttackBoard[Thing]:
        def me: Cell                        = Cell(0, 0)
        def cellOf(a: Thing): Cell          = a.cell
        def isPerson(a: Thing): Boolean     = false
        def isSlowed(a: Thing): Boolean     = false
        def canPoison(a: Thing): Boolean    = false
        def foes: Iterable[Thing]           = Nil
        def spared: Iterable[Thing]         = Nil
        def aims: Iterable[Thing]           = Nil
        def burning(c: Cell): Boolean       = false
        def worth(a: Thing): Worth          = Worth(100)
        def hp(a: Thing): Int               = a.hp
        def maxHp(a: Thing): Int            = a.maxHp
        def guard(a: Thing): Guard          = Guard(if a.undead then Versus.Undead else Versus.Common, mac)
        def learned(s: Skill): Option[(mir.data.SkillDef, Int)] = Option.when(s == Skill.Thunder)((d, 3))
        def caster: Option[Caster]          = known
        def ready(s: Skill): Boolean        = true
        def rng: Rng                        = Rng.lowest
      val raw  = Raw(Some(Caster(mc, Span.zero, 0, 100, 100, 0)))
      val est  = raw.estimate
      val pw   = CastScore.power(Skill.Thunder, d, 3, mc, Span.zero, 0)
      val foe  = at(1, 0)
      assertTrue(
        est.damage(Skill.Thunder, foe).value == CastScore.hit(d, pw, Versus.Common, mac).toLong,
        est.damage(Skill.Thunder, foe.copy(undead = true)).value == CastScore.hit(d, pw, Versus.Undead, mac).toLong,
        est.damage(Skill.FireBall, foe) == Hp.zero,
        est.mana(Skill.Thunder) == SkillCost.mana(d, 3),
        est.cooldown(Skill.Thunder) == SkillCost.cooldownMs(Skill.Thunder, d, 0).getOrElse(0),
        Raw(None).estimate.damage(Skill.Thunder, foe).value == CastScore.hit(d, 0, Versus.Common, mac).toLong,
        Raw(None).estimate.myMaxHp == 1
      )
    },
    test("有没有远程魔法可放（#1861 Arsenal，人机兜底、挂机共用）：只看对得上目标的远程攻击魔法；都缺东西 = spent，有在等冷却的 = waiting") {
      val plays: Vector[BotPlay[mir.tuning.BotMove]] = Vector(
        BotPlay.any(AttackSpell.FireWall), BotPlay(AttackSpell.Thunder, Some(BotMark.Beast)), BotPlay.any(AttackSpell.IceStorm), BotPlay.any(SupportSpell.Healing)
      )
      def of(person: Boolean, m: Map[Skill, Charge]) = Arsenal.of(plays, person, k => m.getOrElse(k, Charge.Ready))
      val iceOut = Map(Skill.IceStorm -> Charge.Lacking)
      assertTrue(
        // 打人：雷电@怪 不算、火墙不是远程，只看冰咆哮
        of(person = true, iceOut).spent,
        !of(person = false, iceOut).spent,
        of(person = false, iceOut ++ Map(Skill.Thunder -> Charge.Waiting)).waiting,
        !of(person = false, iceOut).waiting,
        Arsenal.of(Vector.empty, isPerson = false, _ => Charge.Ready).spent
      )
    }
  )
