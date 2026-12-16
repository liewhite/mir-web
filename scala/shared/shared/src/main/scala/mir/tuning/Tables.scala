package mir.tuning

import mir.data.Catalog

import scala.collection.mutable.ListBuffer

/**
 * 本服的数值表（#1452，用户 11-30 定「机制 + 表」）：公式和行为留在代码里，代码按标签查表；表是叠在原版 1.76 数据（game.json）上的调整层。
 * 表的原文在仓库 `tables/` 下（一张表一个 .tsv），编译时嵌进程序当默认值（Builtin）；线上服务端可以不重启换一份（mir176ctl tables，见 deploy/jvm/tables.sh），
 * 换的时候先整份解码、校验，有一处不对就整份不要、接着用旧的。客户端从服务端只拿和自己不同的那几张表的原文（ServerMsg.Tables(TablePatch)，#1529），并上后整份解码，说明和面板跟着变。
 * 有哪些表登记在 Tables.Registry（#1584）：加一张表只要写它的 TableDef、在 Registry 加一行、tables/ 下放文件；取值用 `t(那张表的 object)`，
 * 下面同名的取值方法只是常用表的简写。
 */
final class Tables private (val files: Map[String, String], values: Map[String, Any]):
  /** 按登记顺序排好的解好的表：规则每步取表几十万次，按序号取数组，不再每次按文件名查哈希表（#1869） */
  private val bySlot: Array[AnyRef] =
    Tables.Registry.iterator.map(d => values.get(d.File).fold(null: AnyRef)(_.asInstanceOf[AnyRef])).toArray

  /** 某张表解出来的东西 */
  def apply(d: TableDef): d.Out =
    val s = d.slot
    val v = if s >= 0 then bySlot(s) else null
    (if v eq null then values(d.File) else v).asInstanceOf[d.Out]

  /** 换掉某张表解出来的东西（测试里改一处用；原文 files 不变） */
  def updated(d: TableDef)(v: d.Out): Tables = new Tables(files, values.updated(d.File, v))

  def rates: GlobalRates.Values              = this(GlobalRates)
  def spellVs: SpellVsTable                  = this(SpellVsTable)
  def damageVs: DamageVsTable                = this(DamageVsTable)
  def jobs: JobTable                         = this(JobTable)
  def pets: PetTable                         = this(PetTable)
  def shield: ShieldTable                    = this(ShieldTable)
  def forge: ForgeTable                      = this(ForgeTable)
  def blessOil: BlessOilTable                = this(BlessOilTable)
  def gearTiers: GearTierTable               = this(GearTierTable)
  def botRanks: BotRankTable                 = this(BotRankTable)
  def botOutfits: BotOutfitTable             = this(BotOutfitTable)
  def botSupplies: BotSupplyTable            = this(BotSupplyTable)
  def camps: CampTable                       = this(CampTable)
  def botSpots: BotSpotTable                 = this(BotSpotTable)
  def trials: TrialTable                     = this(TrialTable)
  def drops: DropTable                       = this(DropTable)
  def spawns: SpawnTable                     = this(SpawnTable)
  def teleports: TeleportTable               = this(TeleportTable)
  def monsters: MonsterTable                 = this(MonsterTable)
  def items: ItemTable                       = this(ItemTable)
  def skillDefs: SkillTable                  = this(SkillTable)
  def maps: MapTable                         = this(MapTable)
  def deathDrops: DeathDropTable             = this(DeathDropTable)
  def skills: SkillParams.Values             = this(SkillParams)
  def combat: CombatParams.Values            = this(CombatParams)
  def botTactics: BotParams.Styles           = this(BotParams)
  def botRules: BotRuleParams.Values         = this(BotRuleParams)
  def auto: AutoParams.Values                = this(AutoParams)
  def pace: PaceParams.Values                = this(PaceParams)
  def economy: EconomyParams.Values          = this(EconomyParams)
  def growth: GrowthParams.Values            = this(GrowthParams)
  def exp: ExpTable                          = this(ExpTable)
  def upgradePoints: UpgradePointsTable      = this(UpgradePointsTable)
  def upgradeStats: UpgradeStatTable         = this(UpgradeStatTable)
  def upgradeDura: UpgradeDuraTable          = this(UpgradeDuraTable)
  def levelVitals: LevelVitals               = this(LevelVitals)
  def levelStats: LevelStats                 = this(LevelStats)
  def pk: PkParams.Values                    = this(PkParams)
  def social: SocialParams.Values            = this(SocialParams)
  def trialRoom: TrialRoomParams.Values      = this(TrialRoomParams)
  def monsterAi: MonsterAiParams.Values      = this(MonsterAiParams)
  def world: WorldParams.Values              = this(WorldParams)
  def starterKit: StarterKitTable            = this(StarterKitTable)
  def mineOres: MineOreTable                 = this(MineOreTable)
  def bestiary: BestiaryTable                = this(BestiaryTable)
  def guild: GuildParams.Values              = this(GuildParams)
  def botDrops: BotDropTable                 = this(BotDropTable)
  def botStats: BotStatTable                 = this(BotStatTable)
  def dressSwap: DressSwapTable              = this(DressSwapTable)
  def hairstyles: HairstyleTable             = this(HairstyleTable)
  def botHire: BotHireTable                  = this(BotHireTable)
  def hireRules: HireParams.Values           = this(HireParams)
  def bountyRules: BountyParams.Values       = this(BountyParams)
  def npcs: NpcTable                         = this(NpcTable)
  def poker: PokerTable                      = this(PokerTable)
  def pokerRules: PokerParams.Values         = this(PokerParams)
  def links: LinkParams.Values               = this(LinkParams)
  def storage: StorageParams.Values          = this(StorageParams)

object Tables:
  /**
   * 全部的表（#1584 登记式）。解码按这个顺序：要用别的表才解得开的排在它后面（传送菜单在地图表后面）；
   * 解好整份后按这个顺序各自 verify（和别的表、游戏数据对）。
   */
  val Registry: List[TableDef] = List(
    GlobalRates, SpellVsTable, DamageVsTable, JobTable, PetTable, ShieldTable, ForgeTable, ForgeGoldTable, BlessOilTable, GearTierTable, CampTable, BotRankTable, BotOutfitTable, BotSupplyTable,
    TrialTable, DropTable, SpawnTable, MonsterTable, ItemTable, SkillTable, MapTable, TeleportTable, DeathDropTable, SkillParams, CombatParams,
    BotParams, BotRuleParams, AutoParams, PaceParams, EconomyParams, GrowthParams, ExpTable, UpgradePointsTable, UpgradeStatTable, UpgradeDuraTable, LevelVitals, LevelStats, PkParams, SocialParams,
    TrialRoomParams, MonsterAiParams, WorldParams, StarterKitTable, MineOreTable, BestiaryTable,
    ManorParams, BotSpotTable, GuildParams, BotDropTable, BotStatTable, DressSwapTable, HairstyleTable, BarterTable,
    BotHireTable, HireParams, BountyParams, PokerTable, PokerParams, ExchangeParams, NpcTable, LinkParams, StorageParams
  )
  require(Registry.map(_.File).distinct.size == Registry.size, "Tables.Registry 里有两张表同名")

  /** 一份表必须正好是这些文件 */
  val FileNames: Set[String] = Registry.map(_.File).toSet

  /** 解码时已经解好的表（登记顺序里排在前面、自己解得开的） */
  final class Earlier private[Tables] (got: Map[String, Any]):
    def apply(d: TableDef): Option[d.Out] = got.get(d.File).map(_.asInstanceOf[d.Out])

  /** 整份解码：文件不多不少、每张都解得开才算数；错误一次列全。 */
  def decode(files: Map[String, String]): Either[List[String], Tables] =
    val extra = files.keySet.diff(FileNames).toList.sorted.map(f => s"不认识的表 $f（文件名写错了？）")
    val (errs, got) = Registry.foldLeft((Vector.empty[String], Map.empty[String, Any])) { case ((errs, got), d) =>
      val one = files.get(d.File).toRight(List(s"缺表 ${d.File}")).flatMap(Sheet.parse(d.File, _)).flatMap(d.read(_, Earlier(got)))
      one.fold(e => (errs ++ e, got), v => (errs, got.updated(d.File, v)))
    }
    if extra.nonEmpty || errs.nonEmpty then Left(extra ++ errs)
    else if got.size != Registry.size then
      Left(Registry.filterNot(d => got.contains(d.File)).map(d => s"${d.File}：解不开（它要的表没解好）"))
    else Right(new Tables(files, got))

  /** 和游戏数据、别的表对一遍（技能名、地图在 game.json 里有，怪名、物品名在怪物表、物品表里有，爆率表和刷怪表对得上……）；空表示没问题。 */
  def check(t: Tables, catalog: Catalog): List[String] = Registry.flatMap(_.verify(t, catalog))

  /** 线上不重启换表时各表不许的改动（见 TableDef.swapErrors）；空表示可以换 */
  def swapErrors(current: Tables, next: Tables): List[String] = Registry.flatMap(_.swapErrors(current, next))

  /** 解码再对游戏数据：服务端开服、重载时用 */
  def load(files: Map[String, String], catalog: Catalog): Either[List[String], Tables] =
    decode(files).flatMap(t => check(t, catalog) match
      case Nil  => Right(t)
      case errs => Left(errs))

  /**
   * 页面收到差量（#1529）后该用的表：并上之后和现在的一样就原样返回（免得重连一次清一次说明、图鉴缓存），和内置的一样就用内置那份，
   * 否则整份解码。解不开说明服务端的表是新版程序才认的（页面是旧版）：返回错误，页面接着用手上这份并提示玩家刷新——
   * 伤害、掉落照样以服务端为准，但页面上的说明、预测（走跑节奏、挂机）用的还是旧数。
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
  /** 有没有哪个线程用过 withTables：线上从不用，current 就不查 ThreadLocal（每步取表几十万次，#1869） */
  @volatile private var localUsed = false
  def current: Tables =
    if localUsed then
      val l = local.get()
      if l ne null then l else now
    else now
  def install(t: Tables): Unit = now = t

  /**
   * 只在当前线程、body 执行期间换成 t，结束（含抛异常）后复原（#1452 审查：测试直接 install 全局表，会让并行跑的别的测试读到改过的表）。
   * body 里的规则调用要在同一个线程上同步跑完。
   */
  def withTables[A](t: Tables)(body: => A): A =
    localUsed = true
    val prev = local.get()
    local.set(t)
    try body
    finally local.set(prev)

/** 百分比：v × pct%，四舍五入（和原来代码里的 floor(v × 倍数 + 0.5) 一样，但用整数算，没有小数尾差）；100% 原样。 */
object Percent:
  /** 百分之百（百分比的单位） */
  val Whole = 100
  /** 万分之（表里写到两位小数的百分数存成万分之几，见 Sheet.hundredths） */
  val Basis = 10_000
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
