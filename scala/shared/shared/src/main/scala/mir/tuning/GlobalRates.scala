package mir.tuning

/**
 * 全局倍率表 rates.tsv：键值表（读法见 KeyValueSchema），全服通用的倍数、上限和开关；键由代码认，不能增删（少了一个就整份不要，免得删错一行经验变回原版 1 倍）。
 * 各键的意思、谁哪天定的写在表的说明、备注列里。只管一个玩法的数 #1584 起搬到那个玩法的表（熟练度 skills.tsv，批量买、武器升级、祝福油、挖矿 economy.tsv，
 * 回血、武器磨损 combat.tsv，新角色等级 growth.tsv）；死了掉东西的百分比 #1573 起在 death-drop.tsv（DeathDropTable）。
 * 规则代码现查 `Tuning.current.rates(GlobalRates.键)`（常用的经 mir.rules.Rates 转读）。
 */
object GlobalRates extends KeyValueSchema("rates.tsv"):
  /** 打怪经验倍数 */
  val exp = int("exp", 1, 100_000)
  /** 诱惑之光收服概率倍数，最高 100% */
  val tame = int("tame", 1, 1_000)
  /** 打死一只怪最多掉几件物品（金币不算；一叠可叠物算一件） */
  val maxDropsPerKill = int("maxDropsPerKill", 1, 100)
  /** 怪掉的东西只给归属者和他的队友捡的时间（毫秒） */
  val lootWardMs = long("lootWardMs", 0L, 3_600_000L)
  /** 召唤骷髅没仗打、往主人身边赶时每格最多多少毫秒 */
  val petCatchUpMs = int("petCatchUpMs", 100, 5_000)
  /** 诱惑之光收服的宝宝最多几只（召唤的不算） */
  val tamedMax = int("tamedMax", 0, 100)
  /** 召唤宝宝每个名额最多几只（谁占谁的名额见 pets.tsv） */
  val summonsEach = int("summonsEach", 1, 20)
  /** 诱惑之光能收的怪最大血量上限（含） */
  val tameMaxHp = int("tameMaxHp", 1, 10_000_000)
  /** 随机传送卷（含卷包、自动随机）无视地图的「不能随机传送」标记（表里写 1 开、0 关） */
  val randomScrollAnywhere = flag("randomScrollAnywhere")
  /** 随身仓库：打中别的玩家或挨打之后这么多毫秒内不能用（#1487） */
  val pocketStorageCalmMs = long("pocketStorageCalmMs", 0L, 3_600_000L)
  /** 身上金币上限（#2100；规则经 mir.rules.Purse 现查）；上限的上限留在 2^53 以内，浏览器里的数还是精确的 */
  val goldMax = long("goldMax", 1L, 1_000_000_000_000_000L)
