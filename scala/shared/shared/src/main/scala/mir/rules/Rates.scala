package mir.rules

import mir.core.{Exp, MonsterName}
import mir.data.SkillDef
import mir.model.{Job, MonsterRank}

/**
 * 倍率（用户 11-23 在 #1137 定：大幅降低升级难度、大幅提高爆率、每只怪能爆什么不变）。
 * 原版数值在 game.json 里不动，只在这里换算。
 * 全局倍数（经验、熟练度、诱惑、每只最多掉几件、掉落保护、骷髅赶路）#1452 起在数值表 tables/rates.tsv，
 * 爆率 #1520 起不再换算：每只怪每张图每样东西的实际掉率直接写在 tables/drops.tsv（用户 12-01 定）。
 * 怪的档位（boss/精英名单）在 tables/monster-ranks.tsv、各档的走路加快在 tables/monster-tiers.tsv，刷怪点和刷新间隔在 tables/spawns.tsv
 * （数值和谁哪天定的都写在表里），这里只是按名字取现在生效的那份（mir.tuning.Tuning）。本服改过的数都在 tables/，这里剩下的是照原版的数和机制。
 */
object Rates:
  private def t = mir.tuning.Tuning.current.rates
  /** 打怪经验倍数（表 rates.tsv） */
  def exp: Int = t.exp
  /** 怪的档位（表 monster-ranks.tsv；没写的是普通） */
  def rankOf(m: MonsterName): MonsterRank = mir.tuning.Tuning.current.ranks(m)
  /** 现在算 boss 的怪（表 monster-ranks.tsv 里档位写 boss 的） */
  def bosses: Set[MonsterName] = mir.tuning.Tuning.current.ranks.named(MonsterRank.Boss)
  // 刷新间隔不在这里换算，每个刷怪点的实际间隔写在表 spawns.tsv（#1528）；爆率同样直接写在表 drops.tsv（#1520）

  /** 怪平时的走路间隔（毫秒）：数据表的 WALK_SPD，再按档位封顶（表 monster-tiers.tsv，boss 加快 #1333） */
  def walkMs(m: MonsterName, tableMs: Int): Int = mir.tuning.Tuning.current.tierOf(m).walkMs(tableMs)
  /** 怪掉的东西只给归属者和他的队友捡的时间（毫秒，表 rates.tsv），见 Ward */
  def lootWardMs: Long = t.lootWardMs
  /** 召唤骷髅没仗打、往主人身边赶时每格最多多少毫秒（表 rates.tsv），打怪追怪照原版公式 SpellRules.skeletonWalkMs */
  def petCatchUpMs: Int = t.petCatchUpMs
  /** 打死一只怪最多掉几件物品（金币不算；一叠可叠物算一件；表 rates.tsv），多了按 DropRules.cap 留最稀有的 */
  def maxDropsPerKill: Int = t.maxDropsPerKill
  /** 诱惑之光收服概率倍数，最高 100%（表 rates.tsv） */
  def tame: Int = t.tame
  /** 职业加成（攻防魔防、攻击技能、白送攻速档；表 jobs.tsv，数值和谁哪天定的写在表里） */
  def jobBonus(job: Job): mir.tuning.JobBonus = mir.tuning.Tuning.current.jobs(job)
  // 召唤宝宝的成长（骷髅、神兽、白虎各一份）在表 pets.tsv，见 SpellRules.growthOf
  /** 技能每级要的熟练度除以这个数（向上取整、至少 1；表 rates.tsv） */
  def skillTrain: Int = t.skillTrain

  /** 技能从 level（0..2）升到 level+1 实际要的熟练度：数据表数值 ÷ skillTrain。 */
  def trainNeed(d: SkillDef, level: Int): Int = trainNeed(d, level, t)
  /** 同上，按给定的一份全局倍率算（RulesGoldenSpec 和冻结的对照值比时用当时的倍率） */
  def trainNeed(d: SkillDef, level: Int, g: mir.tuning.GlobalRates): Int = math.max(1, (d.train(level) + g.skillTrain - 1) / g.skillTrain)

  /** 职业白送的攻速档（表 jobs.tsv）。 */
  def jobHitSpeed(job: Job): Int = jobBonus(job).hitSpeed

  /** 打死一只怪给的经验：数据表经验 × 复活折扣（复活一次减半），取整后乘经验倍数。 */
  def killExp(baseExp: Int, scale: Double): Exp = Exp(math.floor(baseExp * scale).toLong * exp)
