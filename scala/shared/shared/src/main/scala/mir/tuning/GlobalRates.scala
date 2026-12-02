package mir.tuning

/**
 * 全局倍率表 rates.tsv：键值表（读法见 KeyValueSchema），键由代码认，不能增删（少了一个就整份不要，免得删错一行经验变回原版 1 倍）。
 * 各键的意思、谁哪天定的写在表的说明、备注列里。死了掉东西的百分比 #1573 起在 death-drop.tsv（DeathDropTable）。
 */
final case class GlobalRates(
    /** 打怪经验倍数 */
    exp: Int,
    /** 技能每级要的熟练度除以这个数（向上取整、至少 1） */
    skillTrain: Int,
    /** 诱惑之光收服概率倍数，最高 100% */
    tame: Int,
    /** 打死一只怪最多掉几件物品（金币不算；一叠可叠物算一件） */
    maxDropsPerKill: Int,
    /** 怪掉的东西只给归属者和他的队友捡的时间（毫秒） */
    lootWardMs: Long,
    /** 召唤骷髅没仗打、往主人身边赶时每格最多多少毫秒 */
    petCatchUpMs: Int,
    /** 诱惑之光收服的宝宝最多几只（召唤的不算） */
    tamedMax: Int,
    /** 召唤宝宝每个名额最多几只（谁占谁的名额见 pets.tsv） */
    summonsEach: Int,
    /** 诱惑之光能收的怪最大血量上限（含） */
    tameMaxHp: Int,
    /** 武器店升级武器：首饰点数每点加几个百分点（基础成功率在 refine.tsv） */
    refineJewelPct: Int,
    /** 武器店升级武器：成功率最高多少 % */
    refineMaxChance: Int,
    /** 祝福油每瓶先有 1/这个数 的机会反被诅咒 */
    blessCurseOdds: Int,
    /** 挖矿：有矿的矿壁每挖一下 1/这个数 的机会出一块矿石 */
    mineOdds: Int,
    /** 商店一次最多买几个 */
    maxPerBuy: Int,
    /** 野怪挨打后这么多毫秒内自然回血打折 */
    struckRegenMs: Int,
    /** 野怪挨打后打折期间，每跳只回原来的百分之几 */
    struckRegenPct: Int,
    /** 宝宝这么多毫秒内没挨打也没出手算脱离战斗 */
    petCalmMs: Int,
    /** 脱离战斗的宝宝每隔多少毫秒回一次血 */
    petCalmRegenMs: Int,
    /** 脱离战斗的宝宝每次回血上限的百分之几 */
    petCalmRegenPct: Int,
    /** 新建角色的初始等级 */
    startLevel: Int,
    /** 攻沙巴克：守方坚守多少毫秒算赢 */
    siegeDurationMs: Long,
    /** 攻沙巴克：攻方在皇宫里站住多少毫秒算赢 */
    siegeHoldMs: Long,
    /** 攻沙巴克：人机人数是真人的几倍 */
    siegeBotsPerPerson: Int,
    /** 随机传送卷（含卷包、自动随机）无视地图的「不能随机传送」标记（表里写 1 开、0 关） */
    randomScrollAnywhere: Boolean,
    /** 随身仓库：打中别的玩家或挨打之后这么多毫秒内不能用（#1487） */
    pocketStorageCalmMs: Long,
    /** 武器磨损：强度 0 的武器每砍中一刀 1/这个数 的机会磨损（#1535） */
    weaponWearOdds: Int,
    /** 武器磨损一次掉多少持久（千分之一点，存档单位；#1582 从代码搬进表） */
    weaponWearPerHit: Int
)

object GlobalRates extends KeyValueSchema("rates.tsv"):
  val File: String = file
  // 键、类型和允许范围（声明顺序即表里的顺序，不强求）
  private val exp             = int("exp", 1, 100_000)
  private val skillTrain      = int("skillTrain", 1, 10_000)
  private val tame            = int("tame", 1, 1_000)
  private val maxDropsPerKill = int("maxDropsPerKill", 1, 100)
  private val lootWardMs      = long("lootWardMs", 0L, 3_600_000L)
  private val petCatchUpMs    = int("petCatchUpMs", 100, 5_000)
  private val tamedMax        = int("tamedMax", 0, 100)
  private val summonsEach     = int("summonsEach", 1, 20)
  private val tameMaxHp       = int("tameMaxHp", 1, 10_000_000)
  private val refineJewelPct  = int("refineJewelPct", 0, 100)
  private val refineMaxChance = int("refineMaxChance", 0, 100)
  private val blessCurseOdds  = int("blessCurseOdds", 1, 1_000_000)
  private val mineOdds        = int("mineOdds", 1, 10_000)
  private val maxPerBuy       = int("maxPerBuy", 1, 100_000)
  private val struckRegenMs   = int("struckRegenMs", 0, 600_000)
  private val struckRegenPct  = int("struckRegenPct", 0, 100)
  private val petCalmMs       = int("petCalmMs", 0, 600_000)
  private val petCalmRegenMs  = int("petCalmRegenMs", 500, 600_000)
  private val petCalmRegenPct = int("petCalmRegenPct", 1, 100)
  private val startLevel      = int("startLevel", 1, 60)
  private val siegeDurationMs = long("siegeDurationMs", 60_000L, 86_400_000L)
  private val siegeHoldMs     = long("siegeHoldMs", 1_000L, 3_600_000L)
  private val siegeBotsPerPerson   = int("siegeBotsPerPerson", 1, 10)
  private val randomScrollAnywhere = flag("randomScrollAnywhere")
  private val pocketStorageCalmMs  = long("pocketStorageCalmMs", 0L, 3_600_000L)
  private val weaponWearOdds  = int("weaponWearOdds", 1, 1_000_000)
  private val weaponWearPerHit = int("weaponWearPerHit", 0, 65_535)

  def decode(s: Sheet): Either[List[String], GlobalRates] =
    decodeWith(s)(v =>
      GlobalRates(
        exp = v(exp),
        skillTrain = v(skillTrain),
        tame = v(tame),
        maxDropsPerKill = v(maxDropsPerKill),
        lootWardMs = v(lootWardMs),
        petCatchUpMs = v(petCatchUpMs),
        tamedMax = v(tamedMax),
        summonsEach = v(summonsEach),
        tameMaxHp = v(tameMaxHp),
        refineJewelPct = v(refineJewelPct),
        refineMaxChance = v(refineMaxChance),
        blessCurseOdds = v(blessCurseOdds),
        mineOdds = v(mineOdds),
        maxPerBuy = v(maxPerBuy),
        struckRegenMs = v(struckRegenMs),
        struckRegenPct = v(struckRegenPct),
        petCalmMs = v(petCalmMs),
        petCalmRegenMs = v(petCalmRegenMs),
        petCalmRegenPct = v(petCalmRegenPct),
        startLevel = v(startLevel),
        siegeDurationMs = v(siegeDurationMs),
        siegeHoldMs = v(siegeHoldMs),
        siegeBotsPerPerson = v(siegeBotsPerPerson),
        randomScrollAnywhere = v(randomScrollAnywhere),
        pocketStorageCalmMs = v(pocketStorageCalmMs),
        weaponWearOdds = v(weaponWearOdds),
        weaponWearPerHit = v(weaponWearPerHit)
      )
    )
