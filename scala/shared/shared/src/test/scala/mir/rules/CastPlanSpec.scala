package mir.rules

import mir.core.Cell
import mir.model.Skill
import mir.tuning.{BotMark, BotMove, BotParams, BotPlay, Builtin, Tables, Tuning}
import zio.test.*

/**
 * 攻击魔法招的条件（#1834，人机和玩家智能挂机共用的 CastPlan）：用一个假局面直接判，不跑世界。
 * 人机这边打法不变用固定种子场面比对过（#1834 评论），挂机这边的整套在 AutoPilotSpec「智能挂机」。
 */
object CastPlanSpec extends ZIOSpecDefault:
  /** 假局面里的一个对象 */
  private final case class Thing(cell: Cell, person: Boolean = false, undead: Boolean = false, slowed: Boolean = false, poisonable: Boolean = true)

  private final case class Fake(me: Cell, target: Option[Thing], others: Vector[Thing] = Vector.empty, fire: Set[Cell] = Set.empty) extends Board[Thing]:
    def cellOf(a: Thing): Cell         = a.cell
    def isPerson(a: Thing): Boolean    = a.person
    def isUndead(a: Thing): Boolean    = a.undead
    def isSlowed(a: Thing): Boolean    = a.slowed
    def canPoison(a: Thing): Boolean   = a.poisonable
    def foes: Iterable[Thing]          = target.toVector ++ others
    def burning(c: Cell): Boolean      = fire(c)

  private val me = Cell(50, 50)
  private def at(dx: Int, dy: Int, undead: Boolean = false) = Thing(Cell(50 + dx, 50 + dy), undead = undead)

  private def plan(m: BotMove, b: Fake, on: Option[BotMark] = None): Plan[Thing] =
    given BotTactics = BotTactics.standard
    CastPlan.of(BotPlay(m, on), b)

  def spec = suite("出招判断 CastPlan（#1834）")(
    test("地狱雷光：身边 2 格内敌人够 3 个、不死系占一半以上才放，对自己脚下；不够数、不死系少、在 2 格外的不算") {
      val tg = at(1, 0, undead = true)
      val ok      = plan(BotMove.ThunderStorm, Fake(me, Some(tg), Vector(at(0, 2, undead = true), at(-2, -2))))
      val few     = plan(BotMove.ThunderStorm, Fake(me, Some(tg), Vector(at(0, 2, undead = true))))
      val living  = plan(BotMove.ThunderStorm, Fake(me, Some(tg), Vector(at(0, 2), at(-2, -2))))
      val far     = plan(BotMove.ThunderStorm, Fake(me, Some(tg), Vector(at(0, 3, undead = true), at(-2, -2, undead = true))))
      assertTrue(ok == Plan.Spell(Skill.ThunderStorm, None, me), few == Plan.Pass, living == Plan.Pass, far == Plan.Pass)
    },
    test("多铺火墙：2 格内够 3 个才铺，先铺目标脚下，目标脚下有火了铺最近的没火的；都有火不铺") {
      val tg    = at(2, 0)
      val near  = at(0, 1)
      val other = at(-2, 2)
      def b(fire: Set[Cell]) = Fake(me, Some(tg), Vector(other, near), fire)
      assertTrue(
        plan(BotMove.FireWalls, b(Set.empty)) == Plan.Spell(Skill.FireWall, Some(tg), tg.cell),
        plan(BotMove.FireWalls, b(Set(tg.cell))) == Plan.Spell(Skill.FireWall, Some(near), near.cell),
        plan(BotMove.FireWalls, b(Set(tg.cell, near.cell, other.cell))) == Plan.Pass,
        plan(BotMove.FireWalls, Fake(me, Some(tg), Vector(near))) == Plan.Pass
      )
    },
    test("流星火雨、雷电在施法距离内就放；寒冰掌只打没减速的人；条件「@人」对不上不放；战士招、辅助交给调用方") {
      val beast = at(5, 0)
      val far   = at(9, 0)
      val man   = Thing(Cell(53, 50), person = true)
      assertTrue(
        plan(BotMove.MeteorRain, Fake(me, Some(beast))) == Plan.Spell(Skill.MeteorRain, Some(beast), beast.cell),
        plan(BotMove.MeteorRain, Fake(me, Some(far))) == Plan.Pass,
        plan(BotMove.Thunder, Fake(me, Some(beast)), Some(BotMark.Person)) == Plan.Pass,
        plan(BotMove.FrostPalm, Fake(me, Some(beast))) == Plan.Pass,
        plan(BotMove.FrostPalm, Fake(me, Some(man))) == Plan.Spell(Skill.FrostPalm, Some(man), man.cell),
        plan(BotMove.FrostPalm, Fake(me, Some(man.copy(slowed = true)))) == Plan.Pass,
        plan(BotMove.Thunder, Fake(me, None)) == Plan.Pass,
        plan(BotMove.Strike, Fake(me, Some(beast))) == Plan.Own,
        plan(BotMove.MagicShield, Fake(me, None)) == Plan.Own
      )
    },
    test("「@群」：目标周围 1 格内（含目标）不是不死系的够 3 个才放冰咆哮；不死系不算、离目标 2 格的不算") {
      val tg = at(5, 0)
      def ice(others: Thing*) = plan(BotMove.IceStorm, Fake(me, Some(tg), others.toVector), Some(BotMark.Crowd))
      assertTrue(
        ice(at(6, 0), at(5, 1)) == Plan.Spell(Skill.IceStorm, Some(tg), tg.cell),
        ice(at(6, 0)) == Plan.Pass,
        ice(at(6, 0), at(5, 1, undead = true)) == Plan.Pass,
        ice(at(6, 0), at(7, 0)) == Plan.Pass
      )
    },
    test("换表校验：要有「挂机」一列，它的法师道士出招只能写攻击魔法招") {
      def errs(edit: String => String): List[String] =
        val files = Builtin.files.updated(BotParams.File, edit(Builtin.files(BotParams.File)))
        Tables.decode(files).fold(identity, t => BotParams.check(t.botTactics))
      val noColumn = errs(_.replace("\t挂机\t", "\t挂机x\t"))
      val support  = errs(_.replace("\t下毒 噬血 火符\t", "\t治愈 下毒 噬血 火符\t"))
      assertTrue(
        noColumn.exists(_.contains("要有「挂机」一列")), support.exists(e => e.contains("治愈") && e.contains("不是攻击魔法招")),
        BotParams.check(Tuning.current.botTactics) == Nil
      )
    }
  )
