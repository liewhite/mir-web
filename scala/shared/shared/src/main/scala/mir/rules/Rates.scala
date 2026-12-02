package mir.rules

import mir.core.{Exp, MonsterName}
import mir.data.SkillDef
import mir.model.{Job, MonsterRank}

/**
 * 倍率（用户 11-23 在 #1137 定：大幅降低升级难度、大幅提高爆率、每只怪能爆什么不变）。
 * 原版数值在 game.json 里不动，只在这里换算。
 * 全局倍数（经验、诱惑、每只最多掉几件、掉落保护、骷髅赶路）#1452 起在数值表 tables/rates.tsv（熟练度 #1584 起在 skills.tsv），
 * 爆率 #1520 起不再换算：每只怪每张图每样东西的实际掉率直接写在 tables/drops.tsv（用户 12-01 定）。
 * boss 名单（连同 boss 走路加快、本服怪物属性）在 tables/monsters.tsv，刷怪点和刷新间隔在 tables/spawns.tsv
 * （数值和谁哪天定的都写在表里），这里只是按名字取现在生效的那份（mir.tuning.Tuning）。本服改过的数都在 tables/，这里剩下的是照原版的数和机制。
 */
object Rates:
  private def t = mir.tuning.Tuning.current.rates
  import mir.tuning.GlobalRates as G
  /** 打怪经验倍数（表 rates.tsv） */
  def exp: Int = t(G.exp)
  /** 怪的档位（表 monsters.tsv 的 boss 列；没写的是普通） */
  def rankOf(m: MonsterName): MonsterRank = mir.tuning.Tuning.current.monsters.rankOf(m)
  /** 现在算 boss 的怪（表 monsters.tsv 的 boss 列写「是」的） */
  def bosses: Set[MonsterName] = mir.tuning.Tuning.current.monsters.bosses
  // 刷新间隔不在这里换算，每个刷怪点的实际间隔写在表 spawns.tsv（#1528）；爆率同样直接写在表 drops.tsv（#1520）

  // boss 走得快（#1333）直接写在表 monsters.tsv 各 boss 的走路间隔里（#1536），不在这里封顶
  /** 怪掉的东西只给归属者和他的队友捡的时间（毫秒，表 rates.tsv），见 Ward */
  def lootWardMs: Long = t(G.lootWardMs)
  /** 召唤骷髅没仗打、往主人身边赶时每格最多多少毫秒（表 rates.tsv），打怪追怪照原版公式 SpellRules.skeletonWalkMs */
  def petCatchUpMs: Int = t(G.petCatchUpMs)
  /** 打死一只怪最多掉几件物品（金币不算；一叠可叠物算一件；表 rates.tsv），多了按 DropRules.cap 留最稀有的 */
  def maxDropsPerKill: Int = t(G.maxDropsPerKill)
  /** 诱惑之光收服概率倍数，最高 100%（表 rates.tsv） */
  def tame: Int = t(G.tame)
  /** 职业加成（攻防魔防、攻击技能、白送攻速档；表 jobs.tsv，数值和谁哪天定的写在表里） */
  def jobBonus(job: Job): mir.tuning.JobBonus = mir.tuning.Tuning.current.jobs(job)
  // 召唤宝宝的成长（骷髅、神兽、白虎各一份）在表 pets.tsv，见 SpellRules.growthOf
  /** 技能每级要的熟练度除以这个数（向上取整、至少 1；表 skills.tsv，#1584 从 rates.tsv 搬过去） */
  def skillTrain: Int = mir.tuning.Tuning.current.skills(mir.tuning.SkillParams.skillTrain)

  /** 技能从 level（0..2）升到 level+1 实际要的熟练度：数据表数值 ÷ skillTrain。 */
  def trainNeed(d: SkillDef, level: Int): Int = trainNeed(d, level, skillTrain)
  /** 同上，按给定的除数算（RulesGoldenSpec 和冻结的对照值比时用当时的倍率） */
  def trainNeed(d: SkillDef, level: Int, div: Int): Int = math.max(1, (d.train(level) + div - 1) / div)

  /** 砍一刀（基本剑术、精神力战法）或放一次魔法涨几点熟练度：1 + 随机 trainRoll（表 skills.tsv，原版 Random(3) + 1）。 */
  def trainGain(using rng: Rng): Int = 1 + rng.random(mir.tuning.Tuning.current.skills(mir.tuning.SkillParams.trainRoll))

  /** 职业白送的攻速档（表 jobs.tsv）。 */
  def jobHitSpeed(job: Job): Int = jobBonus(job).hitSpeed

  /** 打死一只怪给的经验：数据表经验 × 复活折扣（复活一次减半），取整后乘经验倍数。 */
  def killExp(baseExp: Int, scale: Double): Exp = Exp(math.floor(baseExp * scale).toLong * exp)
