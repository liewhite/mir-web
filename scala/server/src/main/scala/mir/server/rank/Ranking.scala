package mir.server.rank

import mir.core.MonsterName
import mir.model.{Job, Sex}
import mir.rules.Pk
import mir.server.store.BossTally
import mir.world.CharacterData
import zio.json.*

/**
 * 玩家看的排行页（#1555，页面 rank.html，接口 `GET api/rank`）怎么排、给出哪些东西。纯函数，只吃已经取好的数。
 *
 * 安全要求（用户 12-02 定）：只给角色名、等级、职业、性别、金币、PK 值、boss 归属次数和各项总数；
 * 账号名、角色编号、坐标、地图、建号/上线时间、谁在线都不给——所以上榜的人一律先压成 `Standing`，后面只碰得到这几项。
 *
 * 上榜范围：库里全部没删的角色都算（测试号也是真人在玩，不按名字去；人机不在库里，本来就不上榜）。
 * boss 榜只认库里的角色名（人机拿到的归属不算），只数 boss 名单里的怪（虎卫、鹰卫这类只盯不算 boss 的不数）。
 */
object Ranking:
  /** 等级总榜几名、每个职业几名、财富/PK/boss 榜几名（用户 12-02 定） */
  val LevelTop = 50
  val JobTop   = 20
  val Top      = 20
  /** boss 榜统计最近几天 */
  val BossDays = 7
  /** 各等级段人数按几级一段 */
  val BandWidth = 10

  /** 上榜用的一个角色：只有能公开的几项。 */
  final case class Standing(name: String, job: Job, sex: Sex, level: Int, exp: Long, gold: Long, pk: Int)

  object Standing:
    def of(d: CharacterData): Standing = Standing(d.name, d.job, d.sex, d.level, d.exp.value, d.gold.value.toLong, d.pkPoints)

  // ---- 回给页面的 JSON ----

  /** 榜上一行：value 是这张榜比的数（等级榜不用，为 0）；mark 是名字颜色（PK 榜的「黄名」「红名」，别的榜为空）。 */
  final case class Row(name: String, job: String, sex: String, level: Int, value: Long, mark: String)
  /** 一个等级段：from–to 级几人（最后一段 to 也写满 10 级） */
  final case class Band(from: Int, to: Int, count: Int)
  final case class Overview(online: Int, total: Int, warriors: Int, wizards: Int, taoists: Int, bands: List[Band], bossKills: Int)
  final case class Board(
      updatedAt: Long,
      bossDays: Int,
      overview: Overview,
      level: List[Row],
      warrior: List[Row],
      wizard: List[Row],
      taoist: List[Row],
      gold: List[Row],
      pk: List[Row],
      boss: List[Row]
  )
  given JsonEncoder[Row]      = DeriveJsonEncoder.gen
  given JsonEncoder[Band]     = DeriveJsonEncoder.gen
  given JsonEncoder[Overview] = DeriveJsonEncoder.gen
  given JsonEncoder[Board]    = DeriveJsonEncoder.gen

  /**
   * 排一次。tallies：最近 BossDays 天每人每种 boss 的归属次数；isBoss：现在算不算 boss；online：现在游戏里几人。
   * 同分的先比等级、再比经验，最后按名字，排出来每次一样。
   */
  def compute(all: List[Standing], tallies: List[BossTally], isBoss: MonsterName => Boolean, online: Int, now: Long): Board =
    val byLevel = Ordering.by[Standing, (Int, Long, String)](s => (-s.level, -s.exp, s.name))
    val ranked  = all.sorted(using byLevel)
    def row(s: Standing, value: Long = 0L, mark: String = "") = Row(s.name, s.job.label, s.sex.label, s.level, value, mark)
    def ofJob(j: Job) = ranked.filter(_.job == j)
    /** 按 score 从大到小取前 Top 个（score 为 0 的不上榜） */
    def scored(score: Standing => Long, mark: Standing => String = _ => ""): List[Row] =
      ranked.map(s => s -> score(s)).filter(_._2 > 0).sortBy(-_._2).take(Top).map((s, v) => row(s, v, mark(s)))

    val names = all.map(_.name).toSet
    val bossCounts = tallies.filter(t => isBoss(t.monster) && names(t.owner)).groupMapReduce(_.owner)(_.count)(_ + _)
    val maxLevel = all.map(_.level).maxOption.getOrElse(0)
    val bands = (0 to maxLevel / BandWidth).toList.map { b =>
      val (from, to) = (math.max(1, b * BandWidth), b * BandWidth + BandWidth - 1)
      Band(from, to, all.count(s => s.level >= from && s.level <= to))
    }

    Board(
      updatedAt = now,
      bossDays = BossDays,
      overview = Overview(online, all.size, ofJob(Job.Warrior).size, ofJob(Job.Wizard).size, ofJob(Job.Taoist).size, bands, bossCounts.values.sum),
      level = ranked.take(LevelTop).map(row(_)),
      warrior = ofJob(Job.Warrior).take(JobTop).map(row(_)),
      wizard = ofJob(Job.Wizard).take(JobTop).map(row(_)),
      taoist = ofJob(Job.Taoist).take(JobTop).map(row(_)),
      gold = scored(_.gold),
      pk = scored(_.pk.toLong, s => pkMark(s.pk)),
      boss = scored(s => bossCounts.getOrElse(s.name, 0).toLong)
    )

  /** 名字颜色（原版 PKLevel：1 黄名，2 及以上红名） */
  def pkMark(points: Int): String = Pk.level(points) match
    case 0 => ""
    case 1 => "黄名"
    case _ => "红名"
