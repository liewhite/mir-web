package mir.tuning

import mir.data.Catalog

import scala.collection.mutable.ListBuffer

/**
 * 本服的数值表（#1452，用户 11-30 定「机制 + 表」）：公式和行为留在代码里，代码按标签查表；表是叠在原版 1.76 数据（game.json）上的调整层。
 * 表的原文在仓库 `tables/` 下（一张表一个 .tsv），编译时嵌进程序当默认值（Builtin）；线上服务端可以不重启换一份（mir176ctl tables，见 deploy/jvm/tables.sh），
 * 换的时候先整份解码、校验，有一处不对就整份不要、接着用旧的。客户端从服务端只拿和自己不同的那几张表的原文（ServerMsg.Tables(TablePatch)，#1529），并上后整份解码，说明和面板跟着变。
 * 加一张表：写一个解码器（照 GlobalRates / SpellVsTable / JobTable），在 Tables 里加一个字段、在 FileNames 和 Tables.decode 里接上，tables/ 下放文件。
 */
final case class Tables(
    files: Map[String, String],
    rates: GlobalRates,
    spellVs: SpellVsTable,
    jobs: JobTable,
    pets: PetTable,
    shield: ShieldTable,
    refine: RefineTable,
    blessOil: BlessOilTable,
    gearTiers: GearTierTable,
    bots: BotTable,
    botOutfits: BotOutfitTable,
    trials: TrialTable,
    drops: DropTable,
    spawns: SpawnTable,
    teleports: TeleportTable,
    monsters: MonsterTable,
    items: ItemTable,
    maps: MapTable,
    deathDrops: DeathDropTable,
    skills: SkillParams.Values,
    combat: CombatParams.Values,
    botTactics: BotParams.Values,
    auto: AutoParams.Values,
    pace: PaceParams.Values,
    economy: EconomyParams.Values,
    growth: GrowthParams.Values,
    randomUpgrade: RandomUpgradeTable,
    levelVitals: LevelVitals,
    levelStats: LevelStats,
    pk: PkParams.Values,
    social: SocialParams.Values,
    siege: SiegeParams.Values,
    trialRoom: TrialRoomParams.Values,
    monsterAi: MonsterAiParams.Values,
    world: WorldParams.Values,
    starterKit: StarterKitTable,
    mineOres: MineOreTable,
    bestiary: BestiaryTable
)

object Tables:
  /** 一份表必须正好是这些文件 */
  val FileNames: Set[String] = Set(GlobalRates.File, SpellVsTable.File, JobTable.File, PetTable.File, ShieldTable.File,
    RefineTable.File, BlessOilTable.File, GearTierTable.File, BotTable.File, BotOutfitTable.File, TrialTable.File, DropTable.File, SpawnTable.File, TeleportTable.File,
    MonsterTable.File, ItemTable.File, MapTable.File, DeathDropTable.File, SkillParams.File, CombatParams.File,
    BotParams.File, AutoParams.File, PaceParams.File, EconomyParams.File, GrowthParams.File, RandomUpgradeTable.File, LevelVitals.File,
    LevelStats.File, PkParams.File, SocialParams.File, SiegeParams.File, TrialRoomParams.File, MonsterAiParams.File, WorldParams.File,
    StarterKitTable.File, MineOreTable.File, BestiaryTable.File)

  /** 整份解码：文件不多不少、每张都解得开才算数；错误一次列全。 */
  def decode(files: Map[String, String]): Either[List[String], Tables] =
    val extra = files.keySet.diff(FileNames).toList.sorted.map(f => s"不认识的表 $f（文件名写错了？）")
    def table[A](f: String, dec: Sheet => Either[List[String], A]): Either[List[String], A] =
      files.get(f).toRight(List(s"缺表 $f")).flatMap(Sheet.parse(f, _)).flatMap(dec)
    val rates   = table(GlobalRates.File, GlobalRates.decode)
    val spellVs = table(SpellVsTable.File, SpellVsTable.decode)
    val jobs    = table(JobTable.File, JobTable.decode)
    val pets    = table(PetTable.File, PetTable.decode)
    val shield  = table(ShieldTable.File, ShieldTable.decode)
    val refine  = table(RefineTable.File, RefineTable.decode)
    val oil     = table(BlessOilTable.File, BlessOilTable.decode)
    val gear    = table(GearTierTable.File, GearTierTable.decode)
    val bots    = table(BotTable.File, BotTable.decode)
    val outfits = table(BotOutfitTable.File, BotOutfitTable.decode)
    val trials  = table(TrialTable.File, TrialTable.decode)
    val drops   = table(DropTable.File, DropTable.decode)
    val spawns  = table(SpawnTable.File, SpawnTable.decode)
    val mons    = table(MonsterTable.File, MonsterTable.decode)
    val items   = table(ItemTable.File, ItemTable.decode)
    val maps    = table(MapTable.File, MapTable.decode)
    val death   = table(DeathDropTable.File, DeathDropTable.decode)
    val skills  = table(SkillParams.File, SkillParams.decode)
    val combat  = table(CombatParams.File, CombatParams.decode)
    val tactics = table(BotParams.File, BotParams.decode)
    val auto    = table(AutoParams.File, AutoParams.decode)
    val pace    = table(PaceParams.File, PaceParams.decode)
    val econ    = table(EconomyParams.File, EconomyParams.decode)
    val growth  = table(GrowthParams.File, GrowthParams.decode)
    val upgrade = table(RandomUpgradeTable.File, RandomUpgradeTable.decode)
    val vitals  = table(LevelVitals.File, LevelVitals.decode)
    val stats   = table(LevelStats.File, LevelStats.decode)
    val pk      = table(PkParams.File, PkParams.decode)
    val social  = table(SocialParams.File, SocialParams.decode)
    val siege   = table(SiegeParams.File, SiegeParams.decode)
    val room    = table(TrialRoomParams.File, TrialRoomParams.decode)
    val ai      = table(MonsterAiParams.File, MonsterAiParams.decode)
    val world   = table(WorldParams.File, WorldParams.decode)
    val kit     = table(StarterKitTable.File, StarterKitTable.decode)
    val ores    = table(MineOreTable.File, MineOreTable.decode)
    val shelves = table(BestiaryTable.File, BestiaryTable.decode)
    // 传送菜单的城市行落在地图表的城上：地图表解不开时只报地图表的错
    val tele    = maps.fold(_ => Left(Nil), m => table(TeleportTable.File, TeleportTable.decode(_, m)))
    val errs    = extra ++ List(rates, spellVs, jobs, pets, shield, refine, oil, gear, bots, outfits, trials, drops, spawns, tele, mons, items, maps, death, skills, combat, tactics, auto, pace, econ, growth, upgrade, vitals, stats,
      pk, social, siege, room, ai, world, kit, ores, shelves).flatMap(_.left.getOrElse(Nil))
    if errs.nonEmpty then Left(errs)
    else
      for r <- rates; s <- spellVs; j <- jobs; p <- pets; m <- shield; w <- refine; o <- oil; g <- gear; b <- bots; bo <- outfits; x <- trials; d <- drops; sp <- spawns; tp <- tele; ms <- mons; it <- items; mp <- maps; dd <- death; sk <- skills; cb <- combat; bt <- tactics; au <- auto
        pc <- pace; ec <- econ; gr <- growth; up <- upgrade; lv <- vitals; ls <- stats
        pkv <- pk; so <- social; sg <- siege; rm <- room; ma <- ai; wd <- world; kt <- kit; mo <- ores; bs <- shelves
      yield Tables(files, r, s, j, p, m, w, o, g, b, bo, x, d, sp, tp, ms, it, mp, dd, sk, cb, bt, au, pc, ec, gr, up, lv, ls, pkv, so, sg, rm, ma, wd, kt, mo, bs)

  /** 和游戏数据对一遍（表里写的技能名、地图在 game.json 里有，地图表每张图正好一行，商人卖的东西在物品表里有），怪名在怪物表里有、物品名在物品表里有，爆率表和刷怪表互相对得上；空表示没问题。 */
  def check(t: Tables, catalog: Catalog): List[String] =
    SpellVsTable.check(t.spellVs, catalog) ++ PetTable.check(t.pets, t.monsters, catalog) ++ MonsterTable.check(t.monsters, catalog) ++ ItemTable.check(t.items, catalog) ++
      GearTierTable.check(t.gearTiers, t.items) ++ BotOutfitTable.check(t.botOutfits, t.gearTiers, t.items) ++ TrialTable.check(t.trials, t.items) ++
      SpawnTable.check(t.spawns, t.monsters, catalog) ++ DropTable.check(t.drops, t.spawns, t.monsters, t.items, catalog) ++
      TeleportTable.check(t.teleports, catalog) ++ MapTable.check(t.maps, t.bestiary, catalog) ++ DeathDropTable.check(t.deathDrops, t.maps, catalog) ++
      GrowthParams.check(t.growth, catalog) ++ SiegeParams.check(t.siege, t.maps, catalog) ++
      TrialRoomParams.check(t.trialRoom, mir.rules.TrialRules.rooms(catalog.data), catalog) ++ MonsterAiParams.check(t.monsterAi, t.monsters) ++
      StarterKitTable.check(t.starterKit, t.items) ++ MineOreTable.check(t.mineOres, t.economy, t.items) ++ EconomyParams.check(t.economy, t.items) ++
      BotParams.check(t.botTactics, t.items)

  /** 解码再对游戏数据：服务端开服、重载时用 */
  def load(files: Map[String, String], catalog: Catalog): Either[List[String], Tables] =
    decode(files).flatMap(t => check(t, catalog) match
      case Nil  => Right(t)
      case errs => Left(errs))

  /**
   * 页面收到差量（#1529）后该用的表：并上之后和现在的一样就原样返回（免得重连一次清一次说明、图鉴缓存），和内置的一样就用内置那份，
   * 否则整份解码；解不开（版本对不上）返回错误，页面接着用手上这份（伤害、掉落照样以服务端为准，只影响说明文字）。
   */
  def patched(current: Tables, patch: TablePatch): Either[List[String], Tables] =
    val files = patch.applyTo(builtin.files, current.files)
    if files == current.files then Right(current)
    else if files == builtin.files then Right(builtin)
    else decode(files)

  /** 编译进程序的那份（仓库 tables/）；解不开说明仓库里的表写坏了，测试会先报 */
  lazy val builtin: Tables =
    decode(Builtin.files).fold(e => throw IllegalStateException(s"内置数值表解不开：${e.mkString("；")}"), identity)

/**
 * 现在生效的数值表。服务端在游戏线程两步之间换（GameServer 执行重载指令时），客户端收到 ServerMsg.Tables 时换；
 * 换的是整份引用，读的人要么看到旧的、要么看到新的。新算的伤害、新掉落、新刷的怪用新值，已经刷出来的怪不回改。
 */
object Tuning:
  @volatile private var now: Tables = Tables.builtin
  /** 只在一个线程里临时用的表（测试用 withTables；线上从不设，读的总是 now） */
  private val local = new ThreadLocal[Tables]
  def current: Tables =
    val l = local.get()
    if l ne null then l else now
  def install(t: Tables): Unit = now = t

  /**
   * 只在当前线程、body 执行期间换成 t，结束（含抛异常）后复原（#1452 审查：测试直接 install 全局表，会让并行跑的别的测试读到改过的表）。
   * body 里的规则调用要在同一个线程上同步跑完。
   */
  def withTables[A](t: Tables)(body: => A): A =
    val prev = local.get()
    local.set(t)
    try body
    finally local.set(prev)

/** 百分比：v × pct%，四舍五入（和原来代码里的 floor(v × 倍数 + 0.5) 一样，但用整数算，没有小数尾差）；100% 原样。 */
object Percent:
  /** 百分之百（百分比的单位） */
  val Whole = 100
  def of(v: Int, pct: Int): Int =
    if pct == 100 then v else Math.floorDiv(v.toLong * pct * 2 + 100, 200L).toInt

/** 表里给人看、防图编号写错的「图名」格子（刷怪表、爆率表、传送菜单）：填了的要和游戏数据里那张图的名字一样。 */
private[tuning] object MapTitles:
  def check(file: String, titles: Set[(mir.core.MapId, String)], catalog: Catalog): List[String] =
    titles.toList.flatMap { (id, title) =>
      catalog.map(id).filter(_.title != title).map(m => s"$file：地图 ${id.value} 叫「${m.title}」，表里写的是「$title」（图编号写错了？）")
    }

/** 键值表的读法：边读边记错，最后一起报。 */
private final class Reader:
  private val errs = ListBuffer.empty[String]
  def take[A](e: Either[String, A], fallback: A): A = e.fold(x => { errs += x; fallback }, identity)
  def fail(e: String): Unit = errs += e
  def result[A](a: => A): Either[List[String], A] = if errs.isEmpty then Right(a) else Left(errs.toList)
