package mir.rules

import mir.core.Cell
import mir.model.Skill
import mir.tuning.{BotMark, BotMove, BotParams, BotPlay}

/**
 * 局面（#1834）：挑攻击魔法招要看的东西。A 是「一个对象」在这一边的样子：人机在服务端用世界里的 Actor，
 * 玩家智能挂机在客户端用视野里的 ActorView。两边各自把自己看到的填进来，出招的判断只有 CastPlan 这一份。
 */
trait Board[A]:
  /** 自己站的格子 */
  def me: Cell
  /** 正在打的目标 */
  def target: Option[A]
  def cellOf(a: A): Cell
  /** 是人（玩家角色，含人机）；不是人就是怪（含宝宝） */
  def isPerson(a: A): Boolean
  /** 不死系怪（monsters.tsv「类别」不死） */
  def isUndead(a: A): Boolean
  /** 中了寒冰掌减速 */
  def isSlowed(a: A): Boolean
  /** 还能给它下毒：身上带着它还没中的那种药粉、它不免疫中毒 */
  def canPoison(a: A): Boolean
  /** 身边看得见的敌人（含目标） */
  def foes: Iterable[A]
  /** 这一格已经有地上法术（火墙等，谁放的都算） */
  def burning(c: Cell): Boolean

/** 出招表里的一招在这个局面下怎么办 */
enum Plan[+A]:
  /** 攻击魔法，条件对上了：放 skill，对 target（空 = 对自己脚下），落点 cell。放不放得出（学没学会、蓝、符、冷却）由调用方判 */
  case Spell(skill: Skill, target: Option[A], cell: Cell)
  /** 条件对不上，试下一招 */
  case Pass
  /** 不是攻击魔法招（战士招、辅助、躲近战）：调用方自己判（人机在 mir.world.BotAi；玩家挂机的表里不许写这些招） */
  case Own

/**
 * 攻击魔法招的条件（#1834 从 mir.world.BotAi 抽出来，人机和玩家智能挂机共用；各招的意思见 BotMove 的注释和 bot-tactics.tsv 的说明）：
 * 都要有目标、目标对得上表里写的「@人/@怪」（#1711）。
 */
object CastPlan:
  /** 目标 a 对得上这一招写的条件（「@人/@怪」#1711、「@群」#1834；没写 = 不限）；人机的战士招、兜底也用它 */
  def fits[A](play: BotPlay, b: Board[A], a: A)(using t: BotTactics): Boolean = play.on.forall {
    case BotMark.Person => b.isPerson(a)
    case BotMark.Beast  => !b.isPerson(a)
    case BotMark.Crowd  =>
      val c = b.cellOf(a)
      b.foes.count(f => b.cellOf(f).chebyshev(c) <= SpellRules.BlastRadius && !b.isUndead(f)) >= t(BotParams.crowdFoes)
  }

  def of[A](play: BotPlay, b: Board[A])(using t: BotTactics): Plan[A] =
    def dist(a: A): Int     = b.cellOf(a).chebyshev(b.me)
    def inRange(a: A)       = dist(a) <= SpellRules.CastRange
    def at(s: Skill)(a: A)  = Plan.Spell(s, Some(a), b.cellOf(a))
    def onFoe(ok: A => Boolean)(plan: A => Plan[A]): Plan[A] = b.target.filter(a => fits(play, b, a) && ok(a)).fold(Plan.Pass)(plan)
    play.move match
      case BotMove.IceStorm     => onFoe(inRange)(at(Skill.IceStorm))
      case BotMove.Thunder      => onFoe(inRange)(at(Skill.Thunder))
      case BotMove.HeavenFire   => onFoe(inRange)(at(Skill.HeavenFire))
      case BotMove.MeteorRain   => onFoe(inRange)(at(Skill.MeteorRain))
      case BotMove.GreatFireBall => onFoe(inRange)(at(Skill.GreatFireBall))
      case BotMove.FireBall     => onFoe(inRange)(at(Skill.FireBall))
      case BotMove.SoulFireBall => onFoe(inRange)(at(Skill.SoulFireBall))
      case BotMove.BloodBite    => onFoe(inRange)(at(Skill.BloodBite))
      case BotMove.Poisoning    => onFoe(a => inRange(a) && b.canPoison(a))(at(Skill.Poisoning))
      // 寒冰掌为的是减速（#1773：只减玩家）：只打人（表里漏写「@人」也不打宝宝和怪，#1775），对方已在减速就跳过，换别的招输出
      case BotMove.FrostPalm => onFoe(a => b.isPerson(a) && inRange(a) && !b.isSlowed(a))(at(Skill.FrostPalm))
      // 火墙铺在贴上来的目标脚下；那格已有地上法术就不铺（铺了也不叠，Conditions.addField）
      case BotMove.FireWall =>
        onFoe(a => dist(a) <= t(BotParams.fireWallNear) && !b.burning(b.cellOf(a)))(at(Skill.FireWall))
      // 多铺火墙：身边够多敌人时挑一个脚下没火的（目标优先，再挑近的）
      case BotMove.FireWalls =>
        onFoe(_ => true) { tg =>
          val near = b.foes.filter(a => dist(a) <= t(BotParams.fireWallNear)).toVector
          if near.size < t(BotParams.fireWallsFoes) then Plan.Pass
          else
            (tg +: near.sortBy(dist)).find(a => dist(a) <= t(BotParams.fireWallNear) && !b.burning(b.cellOf(a)))
              .fold(Plan.Pass)(at(Skill.FireWall))
        }
      // 地狱雷光：打自己身边一圈，不死系占够了才放
      case BotMove.ThunderStorm =>
        onFoe(_ => true) { _ =>
          val around = b.foes.filter(a => dist(a) <= SpellRules.ThunderStormRadius).toVector
          val undead = around.count(b.isUndead)
          if around.size >= t(BotParams.thunderStormFoes) && undead * mir.tuning.Percent.Whole >= around.size * t(BotParams.thunderStormUndeadPct)
          then Plan.Spell(Skill.ThunderStorm, None, b.me)
          else Plan.Pass
        }
      case _ => Plan.Own
