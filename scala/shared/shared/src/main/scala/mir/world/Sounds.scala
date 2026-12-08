package mir.world

/** 原版音效编号（Sound/SoundUtil.pas、Actor.pas SetSound）。这里只决定「什么事发什么声」，播放在客户端。 */
object Sounds:
  val walkGround: (Int, Int) = (1, 2)
  val runGround: (Int, Int)  = (3, 4)
  val walkCave: (Int, Int)   = (21, 22)
  val runCave: (Int, Int)    = (23, 24)
  val hitFist      = 57
  val money        = 106
  val spaceOut     = 109
  val spaceIn      = 110
  val yedoMan      = 130
  val yedoWoman    = 131
  val longHit      = 132
  val wideHit      = 133
  val fireHitReady = 136
  val fireHit      = 137
  /** 逐日剑法出招（GxxM2 Actor.pas M56-0 / M56-3，男/女；不在 sound.lst 里，build_sounds.py 放在这两个号，#1763） */
  val sunSwordMan   = 10560
  val sunSwordWoman = 10563
  val manStruck    = 138
  val womStruck    = 139
  val manDie       = 144
  val womDie       = 145

  /** 武器挥动声：按武器外观（Shape），Actor.pas:2156；空手为 None。 */
  def weaponSwing(shape: Option[Int]): Int = shape match
    case None                                              => hitFist
    case Some(6 | 20)                                      => 50
    case Some(1)                                           => 51
    case Some(2 | 13 | 9 | 5 | 14 | 22)                    => 52
    case Some(4 | 17 | 10 | 15 | 16 | 23)                  => 53
    case Some(3 | 7 | 11)                                  => 54
    case Some(24)                                          => 55
    case Some(8 | 12 | 18 | 21)                            => 56
    case Some(_)                                           => hitFist

  /** 被武器打中的声音：Actor.pas:2215。 */
  def struckBody(shape: Option[Int]): Int = shape match
    case Some(6 | 1 | 2 | 4 | 5 | 9 | 10 | 13 | 14 | 15 | 16 | 17) => 70
    case Some(3 | 11)                                             => 71
    case Some(8 | 12 | 18)                                        => 72
    case _                                                        => 73

  /** 怪物的几种声音（200 + 外观×10 + 编号）。 */
  enum MonsterCry(val k: Int):
    case Appear extends MonsterCry(0)
    case Idle   extends MonsterCry(1)
    case Attack extends MonsterCry(2)
    case Weapon extends MonsterCry(3)
    case Struck extends MonsterCry(4)
    case Die    extends MonsterCry(5)

  def monster(appr: Int, cry: MonsterCry): Int = 200 + appr * 10 + cry.k

  /** 魔法的几段声音（10000 + 技能编号×10 + 编号）。 */
  enum SpellPhase(val k: Int):
    case Start extends SpellPhase(0)
    case Fly   extends SpellPhase(1)
    case Burst extends SpellPhase(2)

  def magic(skill: mir.core.SkillId, phase: SpellPhase): Int = (skill, phase) match
    // 狮子吼起手是 10430（GxxM2 Actor.pas SetMagicSound 41；10410 是别的声音，#1764）
    case (s, SpellPhase.Start) if s == mir.model.Skill.LionRoar.id => lionRoar
    // 流星火雨起手、飞行同一个声音，落下另一个（GxxM2 Actor.pas SetMagicSound 58：M58-0 / M58-3，#1765）
    case (s, SpellPhase.Burst) if s == mir.model.Skill.MeteorRain.id => meteorFall
    case (s, _) if s == mir.model.Skill.MeteorRain.id                => meteorCast
    case _ => 10000 + soundOf.getOrElse(skill, skill.value) * 10 + phase.k

  /**
   * 声音按别的编号放的技能（GxxM2 Actor.pas SetMagicSound：57 噬血术用 48、48 气功波用 37、50 无极真气用 36，#1766）；
   * 素材里只有 10360、10370、10480、10482，其余段没有就不响
   */
  private val soundOf: Map[mir.core.SkillId, Int] = Map(
    mir.model.Skill.BloodBite.id   -> 48,
    mir.model.Skill.EnergyWave.id  -> 37,
    mir.model.Skill.UltEnhancer.id -> 36
  )

  /** 流星火雨（不在 sound.lst 里，build_sounds.py 放在这两个号，#1763） */
  val meteorCast = 10580
  val meteorFall = 10583

  /** 狮子吼的吼声 */
  val lionRoar = 10430
