package mir.rules

import mir.core.{ItemName, SkillId}
import mir.model.{EquipSlot, Job, Sex}
import mir.tuning.{BotParams, BotPrey, BotRank, SupplyUse, Tuning}
import mir.model.DeathDrop
import mir.model.Skill
import mir.data.SkillDef

/**
 * 人机（#1440，用户 11-29 定，原版没有）：穿整套装备、主动打玩家、会放技能、互相配合。
 * 现在用在各图的人机站点（#1570 卧龙山庄起，#1626 起站点表 bot-spots.tsv 各图通用：守点或沿路线巡逻）和试炼房的对手（#1515，TrialRules）；
 * 攻沙巴克（#1441）12-03 #1626 删了。
 * 人机是服务端里没人操作的玩家角色：走、打、放技能、喝药和真人走同一套规则（Combat、技能处理器、PlayerOps.useItem），不作弊；
 * 阵营算野怪（Look.side），杀它不涨 PK 值，被它杀不算 PK（死了掉什么看死亡掉落表 death-drop.tsv「人机」那行，#1573）；不存档、不算在线人数。打法在 mir.world.BotAi。
 * 各档的数在人机档表 bot-ranks.tsv（名字、一组几个职业、等级、经验、掉率、套装、补给、风格（bot-tactics.tsv 的哪一列，#1707 起代替原「喝药方式」列）、放大和快慢），
 * 套装在 bot-outfits.tsv，药符在 bot-supplies.tsv（#1743），另掉的在 bot-drops.tsv，打法的旋钮（反应延迟、喝药门槛、技能等级等，BotTactics）在 bot-tactics.tsv（#1575）。
 * 道士照玩家的上限召满骷髅（48 级起是白虎）和神兽各 SpellRules.SummonsEach 只，死了有符有蓝就补召（用户 11-29 17:35 #1441）。
 */
object BotSquads:
  /** 人机档表里的一档：每次用到时查现在生效的表，换表后新刷出、新死的人机按新数 */
  def rank(key: String): Option[BotRank] = Tuning.current.botRanks(key)

  /** 这一档的打法（bot-ranks.tsv「风格」那一列，#1707）；表里没这档了照标准 */
  def tactics(key: String): BotTactics = rank(key).fold(BotTactics.standard)(BotTactics.of)

  /** 一身装备（装备位 → 物品名）：这一档的套装里这个职业的（bot-outfits.tsv），衣服按性别；套装里没这个职业就光着 */
  def outfit(rk: BotRank, job: Job, sex: Sex): Map[EquipSlot, ItemName] =
    Tuning.current.botOutfits(rk.outfit, job).fold(Map.empty)(_.on(sex))

  /**
   * 不看等级就学会的技能（等级都是 BotTactics(BotParams.skillLevel)）：本职业打法里用得上的 1.76 技能
   * （用户 12-02 #1562 定的简化打法，见 mir.world.BotAi；人机一直不看学习等级，低级的试炼对手也会，#1772 不改）
   */
  def skills(job: Job): List[Skill] = job match
    case Job.Warrior =>
      List(Skill.OneSword, Skill.SpiritSword, Skill.PowerHit, Skill.LongHit, Skill.WideHit, Skill.FireSword, Skill.Rush)
    case Job.Wizard =>
      List(Skill.IceStorm, Skill.MagicShield, Skill.Thunder, Skill.FireWall) // 雷电：雇佣兵法师打怪（#1711）；火墙 #1772
    case Job.Taoist =>
      List(Skill.Healing, Skill.Poisoning, Skill.SoulFireBall, Skill.SoulShield, Skill.HolyArmor, Skill.SummonSkeleton, Skill.SummonShinsu)

  /**
   * 照学习等级学的技能（#1772，用户 12-08 定人机用上官服新技能）：人机的等级够得着才学，学到够得着的那一级
   * （技能表的一二三级等级，SkillTiers.reachable），再不超过 BotParams.skillLevel。
   */
  def leveledSkills(job: Job): List[Skill] = job match
    case Job.Warrior => List(Skill.SunSword)
    case Job.Wizard  => List(Skill.FrostPalm, Skill.HeavenFire)
    case Job.Taoist  => List(Skill.UltEnhancer, Skill.BloodBite)

  /** 这个职业 level 级的人机学会的技能和等级（cap = 这一档风格的 skillLevel）；技能表里没有的跳过 */
  def learned(job: Job, level: Int, cap: Int, defs: SkillId => Option[SkillDef]): List[(Skill, Int)] =
    skills(job).filter(s => defs(s.id).isDefined).map(_ -> cap) ++
      leveledSkills(job).flatMap(s => defs(s.id).flatMap(_.needLevel.reachable(level)).map(lv => s -> math.min(cap, lv)))

  /**
   * 包裹里带的（不会掉）：这一档「补给」那一包里这个职业带的，按 bot-supplies.tsv 的先后（#1743；原来数量在档表、物品名在打法表）。
   * 带了就喝，不看这张图的许喝药规矩（用户 12-07 #1707：只一个开关；试炼房对手只配蓝药、卧龙山庄不配急救药太阳水，都写在补给表里）。
   */
  def supplies(rk: BotRank, job: Job): Vector[(ItemName, Int)] =
    rk.supplies.fold(Vector.empty)(Tuning.current.botSupplies.kit(_, job))

  /** 这一档这个职业带的某种用途的药（喝药照它认包裹里哪瓶）；没带为空 */
  def supply(rk: BotRank, job: Job, use: SupplyUse): Option[ItemName] =
    rk.supplies.flatMap(Tuning.current.botSupplies.item(_, job, use))

  /** 这一档这个职业带的药各是什么用途（刷出时记在人机身上，喝药只认它，#1747） */
  def drugs(rk: BotRank, job: Job): Map[SupplyUse, ItemName] =
    SupplyUse.values.flatMap(u => supply(rk, job, u).map(u -> _)).toMap

  /**
   * 这个职业有目标时辅助和攻击轮着来（用户 12-03 #1604：道士上一招放了补召、加血、加防，下一招先攻击，mir.world.BotAi.fight）；
   * 战士、法师按出招先后从头试。
   */
  def alternates(job: Job): Boolean = job match
    case Job.Taoist                => true
    case Job.Warrior | Job.Wizard => false

  /** 死的时候掉什么：身上每件按这一档的掉率独立判（没写 = 不掉），包裹（药、符）不掉 */
  def deathDrop(rk: BotRank): DeathDrop = DeathDrop(bagPerTenThousand = 0, wornPerTenThousand = rk.spoils.fold(0)(_.wornDropPerTenThousand))

/**
 * 人机打法的旋钮（#1440，难度：用户要「比较大」；不让人遛：用户 11-29 15:52 补充）：bot-tactics.tsv 的一列（一种风格，#1707）。
 * 数都在 bot-tactics.tsv（#1575，每个键的意思写在表的「说明」列）。别存着用：每次从 BotTactics.of / standard 现取，换表后在场的人机下一次想事情就按新数。
 */
final class BotTactics private (v: BotParams.Values):
  /** 这一列里一个键的值：`t(BotParams.键)`（每个键的意思见 BotParams 和表的「说明」列；加键只在 BotParams 加） */
  def apply[A](key: BotParams.Key[A]): A = v(key)

object BotTactics:
  /** 「标准」那一列 */
  def standard: BotTactics = BotTactics(Tuning.current.botTactics.base)

  /** 某种风格那一列；表里没有这一列（换表校验会拦，只防万一）照标准 */
  def of(style: String): BotTactics = Tuning.current.botTactics(style).fold(standard)(BotTactics(_))

  /** 这一档用的风格 */
  def of(rk: BotRank): BotTactics = of(rk.style)

  /**
   * 一个玩家按挑目标的先后排的键（逐条：对得上为 false，false 排在前面，按字典序比）：lowHp = 血低于 switchLowHpPct，
   * withPets = 带着宝宝。
   */
  def preyRank(order: Vector[BotPrey], lowHp: Boolean, job: Job, withPets: Boolean): Vector[Boolean] =
    order.map {
      case BotPrey.LowHp     => !lowHp
      case BotPrey.Wizard    => job != Job.Wizard
      case BotPrey.PetTaoist => !(job == Job.Taoist && withPets)
      case BotPrey.Taoist    => job != Job.Taoist
      case BotPrey.Warrior   => job != Job.Warrior
    }
