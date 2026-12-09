package mir.rules

import mir.core.Cell
import mir.data.Span
import mir.model.Skill
import mir.tuning.{BotMark, BotMove, BotParams, BotPlay, Builtin, Tables, Tuning, Versus}
import zio.test.*

/**
 * 攻击招打分（#1851，人机和玩家智能挂机共用的 CastScore）：用一个假局面直接算，不跑世界。
 * 每招打一个对象的伤害由假局面给（dmg 表，不死系另乘 undeadPct），只看打分和挑法对不对；
 * 伤害公式本身（期望威力、扣魔防）在最后一条对着 SpellRules 核。
 */
object CastScoreSpec extends ZIOSpecDefault:
  private final case class Thing(cell: Cell, hp: Int = 1000, person: Boolean = false, undead: Boolean = false,
                                 slowed: Boolean = false, poisonable: Boolean = true, worth: Int = 100)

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
      aimable: Thing => Boolean = _ => true
  ) extends Board[Thing]:
    def cellOf(a: Thing): Cell          = a.cell
    def isPerson(a: Thing): Boolean     = a.person
    def isSlowed(a: Thing): Boolean     = a.slowed
    def canPoison(a: Thing): Boolean    = a.poisonable
    def aims: Iterable[Thing]           = foes.filter(aimable)
    def burning(c: Cell): Boolean       = fire(c)
    def worth(a: Thing): Int            = a.worth
    def hp(a: Thing): Int               = a.hp
    def maxHp(a: Thing): Int            = 1000
    def damage(s: Skill, a: Thing): Int =
      val d = dmg.getOrElse(s, 0)
      if a.undead && (s == Skill.Thunder || s == Skill.ThunderStorm) then d * 3 / 2
      else if !a.undead && s == Skill.ThunderStorm then d / 10
      else d
    def poisonDamage: Int               = 300
    def bloodHeal: Int                  = 0
    def ready(s: Skill): Boolean        = !notReady(s)
    def mana(s: Skill): Int             = manaCost
    def rng: Rng                        = roll

  private val me = Cell(50, 50)
  private def at(dx: Int, dy: Int): Thing = Thing(Cell(50 + dx, 50 + dy))
  private def any(ms: BotMove*): Vector[BotPlay] = ms.toVector.map(BotPlay.any)
  private val wizard = any(BotMove.HeavenFire, BotMove.MeteorRain, BotMove.IceStorm, BotMove.Thunder, BotMove.FireWall, BotMove.ThunderStorm, BotMove.FireBall)

  /** 标准列改几个键后的打法（固定选最高分，免得抽签干扰） */
  private def tuned(kv: (String, String)*): Tables =
    val all = (("castSharpness" -> "最高") +: kv).toMap
    val file = Builtin.files(BotParams.File).split("\n", -1).map { line =>
      val c = line.split("\t", -1)
      all.get(c.head).fold(line)(v => c.updated(1, v).mkString("\t"))
    }.mkString("\n")
    Tables.decode(Builtin.files.updated(BotParams.File, file)).fold(e => throw new AssertionError(e.mkString("；")), identity)

  private def best(plays: Vector[BotPlay], b: Fake, kv: (String, String)*): Option[Pick[Thing]] =
    Tuning.withTables(tuned(kv*)) {
      given BotTactics = BotTactics.standard
      CastScore.best(plays, b)
    }

  private def skillOf(p: Option[Pick[Thing]]): Option[Skill] = p.map(_.skill)

  def spec = suite("攻击招打分 CastScore（#1851）")(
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
        best(wizard.filter(_.move != BotMove.ThunderStorm), far).isEmpty,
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
      val single = any(BotMove.Thunder)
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
      val merc  = Vector(BotPlay(BotMove.Thunder, Some(BotMark.Beast)), BotPlay(BotMove.IceStorm, Some(BotMark.Person)))
      val frost = any(BotMove.FrostPalm, BotMove.IceStorm)
      assertTrue(
        best(merc, b.copy(foes = Vector(man))).map(p => (p.skill, p.target)) == Some((Skill.IceStorm, Some(man))),
        best(merc, b.copy(foes = Vector(beast))).map(p => (p.skill, p.target)) == Some((Skill.Thunder, Some(beast))),
        skillOf(best(any(BotMove.FrostPalm), b.copy(foes = Vector(beast)))).isEmpty,
        // 寒冰掌 30 + 减速（这一下 × slowWorthPct 200%）= 90 > 冰咆哮 50；已在减速就只有 30
        skillOf(best(frost, b.copy(foes = Vector(man)))).contains(Skill.FrostPalm),
        skillOf(best(frost, b.copy(foes = Vector(man.copy(slowed = true))))).contains(Skill.IceStorm)
      )
    },
    test("火墙只铺在 fireWallNear 格内、脚下没火的敌人脚下，十字五格里的都算，按 fireWallTicks 跳") {
      val near  = at(1, 0)
      val side  = at(1, 1)
      val far   = at(4, 0)
      val wall  = any(BotMove.FireWall)
      val b     = Fake(me, Vector(near, side, far))
      val p     = best(wall, b)
      assertTrue(
        p.flatMap(_.target).exists(t => t == near || t == side),
        p.map(_.score).contains(2L * 20 * 2), // 两个在十字里 × 20 伤害 × 2 跳
        best(wall, b.copy(fire = Set(near.cell, side.cell))).isEmpty,
        best(wall, Fake(me, Vector(far))).isEmpty
      )
    },
    test("下毒按毒的总伤害（不超过剩血）× poisonWorthPct；中不了毒的不瞄") {
      val taoist = any(BotMove.Poisoning, BotMove.SoulFireBall)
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
      val ice    = best(any(BotMove.IceStorm), b)
      val costly = best(any(BotMove.IceStorm), b.copy(manaCost = 100), "manaWorthPct" -> "100")
      assertTrue(ice.map(_.score).contains(50L), costly.isEmpty)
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
    test("伤害估算：期望威力取随机数两头的平均，扣平均魔防，再乘技能伤害比例") {
      val d    = Tuning.current.skillDefs.named("雷电术").get
      val mc   = Span(20, 40)
      val pw   = CastScore.power(Skill.Thunder, d, 3, mc, Span.zero, 0)
      val lo   = SpellRules.mcDamage(d, 3, mc, 0)(using Rng.lowest)
      val hi   = SpellRules.mcDamage(d, 3, mc, 0)(using Rng.highest)
      val hit  = CastScore.hit(d, pw, Versus.Common, Span(10, 10))
      val dead = CastScore.hit(d, pw, Versus.Undead, Span.zero)
      assertTrue(pw == (lo + hi) / 2, hit == SpellRules.versus(d, Versus.Common, pw) - 10, dead > pw)
    }
  )
