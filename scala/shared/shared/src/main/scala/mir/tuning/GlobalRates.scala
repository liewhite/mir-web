package mir.tuning

/**
 * 全局倍率表 rates.tsv：纵轴是键，一列值。键由代码认，不能增删（少了一个就整份不要，免得删错一行经验变回原版 1 倍）。
 * 各键的意思、谁哪天定的写在表的说明、备注列里。
 */
final case class GlobalRates(
    /** 打怪经验倍数 */
    exp: Int,
    /** 掉落概率倍数（所有怪、所有物品），最高 100% */
    drop: Int,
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
    /** 高级装备：要求这个等级及以上（或要求攻击/魔法/道术）的装备，boss 等档位的保底按它认 */
    highEquipLevel: Int,
    /** 诱惑之光收服的宝宝最多几只（召唤的不算） */
    tamedMax: Int,
    /** 召唤骷髅、召唤神兽召出的宝宝各最多几只（白虎占骷髅的名额） */
    summonsEach: Int,
    /** 诱惑之光能收的怪最大血量上限（含） */
    tameMaxHp: Int,
    /** 道士这个等级起「召唤骷髅」召出白虎 */
    whiteTigerLevel: Int,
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
    /** 被别的玩家（或他的宝宝）杀死：包裹（含快捷栏）每件独立掉的百分比 */
    slainBagPct: Int,
    /** 被别的玩家（或他的宝宝）杀死：身上每件独立掉的百分比 */
    slainWornPct: Int,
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
    /** 人机（大厅的）死后多少毫秒重刷 */
    botRespawnMs: Long,
    /** 人机图门口保护区：离进图落点这么多格以内的玩家人机不打 */
    botDoorSafe: Int,
    /** 攻沙巴克：守方坚守多少毫秒算赢 */
    siegeDurationMs: Long,
    /** 攻沙巴克：攻方在皇宫里站住多少毫秒算赢 */
    siegeHoldMs: Long,
    /** 攻沙巴克：人机人数是真人的几倍 */
    siegeBotsPerPerson: Int,
    /** 随机传送卷（含卷包、自动随机）无视地图的「不能随机传送」标记（表里写 1 开、0 关） */
    randomScrollAnywhere: Boolean,
    /** 随身仓库：打中别的玩家或挨打之后这么多毫秒内不能用（#1487） */
    pocketStorageCalmMs: Long
)

object GlobalRates:
  val File = "rates.tsv"
  private val KeyCol   = "键"
  private val ValueCol = "值"
  /** 键 → 允许范围 */
  private val Ranges: Vector[(String, (Long, Long))] = Vector(
    "exp"             -> (1L, 100_000L),
    "drop"            -> (1L, 1_000L),
    "skillTrain"      -> (1L, 10_000L),
    "tame"            -> (1L, 1_000L),
    "maxDropsPerKill" -> (1L, 100L),
    "lootWardMs"      -> (0L, 3_600_000L),
    "petCatchUpMs"    -> (100L, 5_000L),
    "highEquipLevel"  -> (1L, 1_000L),
    "tamedMax"        -> (0L, 100L),
    "summonsEach"     -> (1L, 20L),
    "tameMaxHp"       -> (1L, 10_000_000L),
    "whiteTigerLevel" -> (1L, 10_000L),
    "refineJewelPct"  -> (0L, 100L),
    "refineMaxChance" -> (0L, 100L),
    "blessCurseOdds"  -> (1L, 1_000_000L),
    "mineOdds"        -> (1L, 10_000L),
    "maxPerBuy"       -> (1L, 100_000L),
    "slainBagPct"     -> (0L, 100L),
    "slainWornPct"    -> (0L, 100L),
    "struckRegenMs"   -> (0L, 600_000L),
    "struckRegenPct"  -> (0L, 100L),
    "petCalmMs"       -> (0L, 600_000L),
    "petCalmRegenMs"  -> (500L, 600_000L),
    "petCalmRegenPct" -> (1L, 100L),
    "startLevel"      -> (1L, 60L),
    "botRespawnMs"    -> (10_000L, 86_400_000L),
    "botDoorSafe"     -> (0L, 100L),
    "siegeDurationMs" -> (60_000L, 86_400_000L),
    "siegeHoldMs"     -> (1_000L, 3_600_000L),
    "siegeBotsPerPerson" -> (1L, 10L),
    "randomScrollAnywhere" -> (0L, 1L),
    "pocketStorageCalmMs" -> (0L, 3_600_000L)
  )

  def decode(s: Sheet): Either[List[String], GlobalRates] =
    val r = Reader()
    if s.dataColumns != Vector(KeyCol, ValueCol) then r.fail(s"$File：列名要是「$KeyCol、$ValueCol」（另加说明、备注列），现在是「${s.columns.mkString("、")}」")
    val byKey = s.rows.groupBy(_(KeyCol))
    byKey.collect { case (k, rows) if rows.size > 1 => r.fail(s"$File：键 $k 写了 ${rows.size} 行（第 ${rows.map(_.line).mkString("、")} 行）") }
    val known = Ranges.map(_._1).toSet
    byKey.keys.filterNot(known).toList.sorted.foreach(k => r.fail(s"$File：不认识的键「$k」"))
    def int(k: String): Long =
      val (lo, hi) = Ranges.find(_._1 == k).map(_._2).getOrElse((0L, 0L))
      byKey.get(k).flatMap(_.headOption) match
        case None      => r.fail(s"$File：缺键 $k"); lo
        case Some(row) => r.take(Sheet.int(row, File, ValueCol, lo, hi), lo)
    val rates = GlobalRates(
      exp = int("exp").toInt,
      drop = int("drop").toInt,
      skillTrain = int("skillTrain").toInt,
      tame = int("tame").toInt,
      maxDropsPerKill = int("maxDropsPerKill").toInt,
      lootWardMs = int("lootWardMs"),
      petCatchUpMs = int("petCatchUpMs").toInt,
      highEquipLevel = int("highEquipLevel").toInt,
      tamedMax = int("tamedMax").toInt,
      summonsEach = int("summonsEach").toInt,
      tameMaxHp = int("tameMaxHp").toInt,
      whiteTigerLevel = int("whiteTigerLevel").toInt,
      refineJewelPct = int("refineJewelPct").toInt,
      refineMaxChance = int("refineMaxChance").toInt,
      blessCurseOdds = int("blessCurseOdds").toInt,
      mineOdds = int("mineOdds").toInt,
      maxPerBuy = int("maxPerBuy").toInt,
      slainBagPct = int("slainBagPct").toInt,
      slainWornPct = int("slainWornPct").toInt,
      struckRegenMs = int("struckRegenMs").toInt,
      struckRegenPct = int("struckRegenPct").toInt,
      petCalmMs = int("petCalmMs").toInt,
      petCalmRegenMs = int("petCalmRegenMs").toInt,
      petCalmRegenPct = int("petCalmRegenPct").toInt,
      startLevel = int("startLevel").toInt,
      botRespawnMs = int("botRespawnMs"),
      botDoorSafe = int("botDoorSafe").toInt,
      siegeDurationMs = int("siegeDurationMs"),
      siegeHoldMs = int("siegeHoldMs"),
      siegeBotsPerPerson = int("siegeBotsPerPerson").toInt,
      randomScrollAnywhere = int("randomScrollAnywhere") == 1L,
      pocketStorageCalmMs = int("pocketStorageCalmMs")
    )
    r.result(rates)
