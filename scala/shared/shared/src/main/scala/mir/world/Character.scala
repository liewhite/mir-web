package mir.world

import mir.core.*
import mir.data.Catalog
import mir.model.*
import mir.rules.{Charges, PetBody, SpellRules, Summoning}
import zio.json.*
import zio.json.ast.Json

/** 某张地图上的某一格。 */
final case class Place(map: MapId, cell: Cell)

object Place:
  given JsonCodec[Place] = DeriveJsonCodec.gen

/**
 * 角色存档：下线、换图时从世界里取出的全部持久内容（服务端存数据库，进图时交给世界）。
 * 中毒、魔法盾、冷却这些只在线时有效的状态不存。
 */
final case class CharacterData(
    name: String,
    job: Job,
    sex: Sex,
    hair: Int,
    level: Int,
    exp: Exp,
    gold: Gold,
    hp: Hp,
    mp: Mp,
    place: Place,
    dir: Dir,
    bag: Vector[Option[ItemInstance]],
    belt: Vector[Option[ItemInstance]],
    worn: Map[EquipSlot, ItemInstance],
    storage: List[ItemInstance],
    skills: List[LearnedSkill],
    settings: CharSettings,
    longHitOn: Boolean,
    wideHitOn: Boolean,
    /** 社交偏好（#1220）：世界只原样带着（进图时的值），在线时的当前值归服务端 mir.social，存档时由服务端填上 */
    social: SocialPrefs = SocialPrefs(),
    /** PK 值（#1225；旧存档没有这个字段算 0） */
    pkPoints: Int = 0,
    /** 攻击模式（#1438；新角色和旧存档都是和平） */
    attackMode: AttackMode = AttackMode.Peace,
    /**
     * 活着的宝宝（诱惑的、召唤的）：用户 11-27 在 #1383 定下线宝宝不消失，跟着存档，再上线在身边放回来（离线时不留在图上）。
     * 换图、顶号、停服也都靠它带过去。旧存档没有这个字段算没有宝宝。
     */
    pets: List[PetData] = Nil,
    /** 在试炼房里时的凭证（#1516）：掉线后限时内重连回房重新开打；不在试炼房、旧存档都是没有 */
    trial: Option[TrialPass] = None,
    /**
     * 雇着的雇佣兵（#1712）：下线时它们消失，契约（剩多久）存在这里，上线在身边照现在的雇佣表刷回来接着算；
     * 进试炼房时在外面等的也在这里。旧存档没有这个字段算没有。
     */
    hires: List[Hireling] = Nil,
    /** 死着下线时那次死亡（#1915）：上线回城复活时在聊天框补报；活着的存档、旧存档都是没有 */
    death: Option[DeathNote] = None,
    /** 仓库的自建页（#1961）：名字和各记哪些物品编号，东西本身在 storage 里；没写进哪页的算默认页，旧存档没有这个字段算只有默认页 */
    shelves: List[ShelfTag] = Nil
):
  /**
   * 上线进哪儿：死着下线的（血为 0）照原版回城复活（UsrEngn.pas 上线时 HP≤0 放回城，#1510），不原地复活；
   * 血量由 Vitals.restore 补成三分之一。活着的回存档里的地方。
   */
  def landing: Place = if hp.value <= 0 then CharacterData.start else place

  /** 身上和仓库里全部物品（找最大编号、查重用；仓库各页的东西都在 storage 里）。 */
  def allItems: List[ItemInstance] = bag.flatten.toList ++ belt.flatten ++ worn.values ++ storage

/**
 * 一份雇佣契约（#1712）：雇的哪一档（bot-hire.tsv 用途「雇佣兵」）、什么职业、还剩多少毫秒（只算主人在线、雇佣兵跟在身边的时间）。
 * ticket 认这一份：换图、停服快照时人机随从（Retainer.hire）和存档（CharacterData.hires）各带一份，进图时同一份只放一个。
 */
final case class Hireling(ticket: Long, tier: GearTier, job: Job, leftMs: Long)

object Hireling:
  given JsonCodec[Hireling] = DeriveJsonCodec.gen

/**
 * 一次死亡的经过（#1915）：死在哪、被谁杀（给死者看的说法，Justice.killerText；没有来源为空）、掉了什么（显示名）。
 * 死时发给本人；页面在后台、断线时死的人看不到，死着下线的存进存档（CharacterData.death），上线回城复活时补报一次。
 */
final case class DeathNote(place: Place, killer: Option[String], lost: List[String]):
  private def story(catalog: Catalog): String =
    val title = catalog.map(place.map).fold(place.map.value)(_.title)
    val where = s"在 $title (${place.cell.x},${place.cell.y}) "
    val how   = killer.fold(s"${where}死了")(k => s"${where}被 $k 杀死")
    val drops = if lost.isEmpty then "没掉东西" else s"掉了：${lost.mkString("、")}"
    s"$how，$drops"

  /** 死的那一刻告诉本人 */
  def now(catalog: Catalog): String = s"你${story(catalog)}。点「回城复活」回到城里。"

  /** 死着下线、再上线时补报 */
  def replay(catalog: Catalog): String = s"你下线前${story(catalog)}；已回城复活。"

object DeathNote:
  given JsonCodec[DeathNote] = DeriveJsonCodec.gen

  /** 死着下线、存档里没有经过（#1915 之前的存档）时补报的话 */
  val unrecorded: String = "你下线前死了，已回城复活。"

object CharacterData:
  private val derived: JsonCodec[CharacterData] = DeriveJsonCodec.gen

  /** 解码时顺带把 #1485 之前不分职业的捡装备档位升级成按职业的（要知道职业，见 CharSettings.upgradeTier）。 */
  given JsonCodec[CharacterData] = JsonCodec(
    derived.encoder,
    JsonDecoder[Json.Obj].mapOrFail { o =>
      for
        d   <- derived.decoder.fromJsonAST(o)
        set <- o.get("settings").collect { case s: Json.Obj => s }.fold[Either[String, Option[PickupTiers]]](Right(None))(CharSettings.upgradeTier(_, d.job))
      yield set.fold(d)(t => d.copy(settings = d.settings.copy(pickupTiers = t)))
    }
  )

  /**
   * 出生的城的那一点：新角色出生、回城卷、死后回城复活都到这里（地图表 maps.tsv 写「出生」的城，#1545 用户 12-02 定每座城只留一个点）。
   * 人人都一样、不存档（#1545 前存档里各带一份「回城点」，从没变过；旧存档里的这个字段读时忽略）。
   */
  def start: Place =
    val t = mir.tuning.Tuning.current.maps
    Place(t.homeMap, t.homeAt)

  /**
   * 新建角色：直接 StarterKit.level 级（经验从 0 起），带 starter-kit.tsv 里的东西（#1310 穿一身基础装，快捷栏放小红小蓝，#1577 进表）、
   * growth.tsv 的 starterGold 金币、pk.tsv 的默认攻击模式，满血满蓝。物品编号由 uids 分配。
   */
  def newbie(catalog: Catalog, name: String, job: Job, sex: Sex, uids: UidSource): CharacterData =
    def item(n: ItemName): Option[ItemInstance] = catalog.item(n).map(d => Charges.fresh(uids.next(), d))
    val kit = StarterKit.of(job, sex)
    // 同名药叠成一格（#1159）：快捷栏一行一格，数量写总数
    val potions = kit.belt.toList.map((n, count) => item(n).map(_.copy(count = count)))
    val worn = kit.worn.toList.flatMap((s, n) => item(n).map(s -> _)).toMap
    val effects = worn.values.flatMap(it => catalog.item(it.name).map(mir.data.ItemEffects.of(_, it)))
    val stats   = mir.rules.Rules.computeStats(job, StarterKit.level, effects, mir.rules.PassiveSkills())
    CharacterData(
      name = name, job = job, sex = sex, hair = 1, level = StarterKit.level, exp = Exp.zero, gold = Gold(StarterKit.gold),
      hp = Hp(stats.maxHp), mp = Mp(stats.maxMp), place = start, dir = Dir.Down,
      bag = Vector.fill(Capacity.bag)(None),
      belt = potions.padTo(Capacity.belt, None).take(Capacity.belt).toVector,
      worn = worn, storage = Nil, skills = Nil, settings = CharSettings(), longHitOn = true, wideHitOn = false,
      attackMode = mir.rules.Pk.DefaultAttackMode
    )

/**
 * 新角色的起点（#1310：初始等级在数值表 growth.tsv 的 startLevel，穿一身基础装）。
 * 带什么在 starter-kit.tsv（#1577；装备都是 1.76 数据表里 10 级能穿的普通货，按职业挑，衣服按性别），金币在 growth.tsv 的 starterGold。
 */
object StarterKit:
  def level: Int = mir.tuning.Tuning.current.growth(mir.tuning.GrowthParams.startLevel)
  def gold: Int  = mir.tuning.Tuning.current.growth(mir.tuning.GrowthParams.starterGold)

  /** 这个职业这种性别的新角色带的（穿的、快捷栏的） */
  def of(job: Job, sex: Sex): mir.tuning.NewbieKit = mir.tuning.Tuning.current.starterKit(job, sex)

  /** 穿的：装备位 → 物品 */
  def outfit(job: Job, sex: Sex): Map[EquipSlot, ItemName] = of(job, sex).worn

/** 跟着主人换图的宝宝：此刻的形态、血、身板、宝宝等级，召唤的还有召唤加成（变身时重算身板用）。 */
final case class PetData(kind: MonsterName, hp: Int, body: PetBody, level: Int, summoning: Option[Summoning] = None)

object PetData:
  /**
   * 诱惑来的宝宝只留 SpellRules.TamedMax 只（用户 11-29 在 #1431 定：上线时多出来的直接去掉）。
   * 留哪几只用户没指定，默认留最强的：按最大血量，一样的按宝宝等级；召唤的不算、全留。返回（留下的保持原顺序，去掉的只数）。
   */
  def capTamed(pets: List[PetData]): (List[PetData], Int) =
    // 按下标挑：同种同血同级的宝宝是相等的值，不能按值去重
    val indexed = pets.zipWithIndex
    val dropped = indexed.filterNot((pd, _) => SpellRules.isSummoned(pd.kind))
      .sortBy((pd, _) => (-pd.body.hp, -pd.level)).drop(SpellRules.TamedMax).map(_._2).toSet
    (indexed.collect { case (pd, i) if !dropped(i) => pd }, dropped.size)

  private given JsonCodec[PetBody]   = DeriveJsonCodec.gen
  private given JsonCodec[Summoning] = DeriveJsonCodec.gen
  given JsonCodec[PetData]           = DeriveJsonCodec.gen

/** 物品实例编号的来源：全服唯一（服务端按数据库里最大编号往上发）。 */
trait UidSource:
  def next(): ItemUid

object UidSource:
  /** 从 start 往上数（测试和单进程服务端用）。 */
  def counter(start: Long): UidSource = new UidSource:
    private var n = start
    def next(): ItemUid =
      val v = n
      n += 1
      ItemUid(v)
