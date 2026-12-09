package mir.tuning

import mir.core.{ItemName, ItemUid}
import mir.data.{Catalog, MapDef, MapFlag, MerchantService}
import mir.model.{ItemInstance, Job, RepairKind}
import mir.rules.{Drugs, Bestiary, BotSquads, BotTactics, Mining, RandomMove, Repair, SpellRules, TamedBan, Forge}
import mir.data.DrugRule
import mir.testkit.TestFiles
import zio.test.*

/**
 * 第 6 批（#1580）：第 1–4 批范围里写死的非数字可调项搬进表——挖矿的矿石 mine-ores.tsv、图鉴栏目 bestiary.tsv；
 * economy.tsv 的武器店升级收的矿石和首饰类型名单、修理的类型名单和特修店名用字；bot-tactics.tsv 的挑目标先后和人机带的药符药粉；
 * trial-room.tsv 的诱惑宝宝、随机传送、许喝的药；bots.tsv、trial.tsv 的药量列名改成用途（#1626 起药量在 bot-ranks.tsv，siege.tsv 随攻沙巴克删了）。
 * 内置的值和搬表前代码里写死的一样；改了写法的规则和搬表前的原写法逐点一样；换表后规则立刻读新值；坏表整份不要。
 */
object NamesParamsSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  private val good = Builtin.files
  private def errs(files: Map[String, String]): List[String] = Tables.decode(files).left.getOrElse(Nil)
  private def loadErrs(files: Map[String, String]): List[String] = Tables.load(files, catalog).left.getOrElse(Nil)
  private def tables(files: Map[String, String]): Tables = Tables.decode(files).fold(e => throw new AssertionError(e.mkString("；")), identity)

  /** 在 files 上把 file 这张键值表里这些键的值改掉 */
  private def setKeys(file: String, kv: (String, String)*): Map[String, String] =
    good.updated(file, good(file).split("\n", -1).map { line =>
      val cells = line.split("\t", -1)
      kv.find((k, _) => cells.head == k).fold(line)((k, v) => (Array(k, v) ++ cells.drop(2)).mkString("\t"))
    }.mkString("\n"))
  /** 把 file 里以 prefix 开头的那行换成 line（空 = 删掉） */
  private def setLine(file: String, prefix: String, line: String): Map[String, String] =
    good.updated(file, good(file).split("\n", -1).toList.flatMap(l => if l.startsWith(prefix) then Option.when(line.nonEmpty)(line) else Some(l)).mkString("\n"))

  private def tsvValues(file: String): Map[String, String] =
    good(file).split("\n").toList.filterNot(l => l.startsWith("#") || l.startsWith("键\t") || l.trim.isEmpty)
      .map(_.split("\t", -1)).map(c => c(0) -> c(1)).toMap

  // ---------- 搬表前代码里写死的 ----------
  private val OldDurable   = Set(5, 6, 10, 11, 15, 19, 20, 21, 22, 23, 24, 26, 30, 52, 54)
  private val OldSpecial   = List("铁匠", "修理")
  private val OldOres = List(("金矿", Some((1, 2)), MineHaul.Cash), ("银矿", Some((3, 20)), MineHaul.Cash), ("铁矿", Some((21, 45)), MineHaul.Cash),
    ("黑铁矿石", Some((46, 56)), MineHaul.Keep), ("铜矿", None, MineHaul.Cash))
  private val OldShelves = List("沃玛寺庙", "石墓（猪洞）", "祖玛寺庙", "赤月", "封魔殿", "尸魔洞", "骨魔洞", "牛魔寺庙", "魔龙", "幻境", "圣域",
    "暗殿·不归路", "暗之教主", "火龙神殿" /* #1759 加 */).map(_ -> mir.model.MonsterPick.All) :+ ("封魔谷" -> mir.model.MonsterPick.Bosses)

  private def oldDrug(m: MapDef): DrugRule =
    if !m.has(MapFlag.NoDrug) then DrugRule.Any else if m.has(MapFlag.Trial) then DrugRule.ManaOnly else DrugRule.Banned
  private def oldScroll(m: MapDef, anywhere: Boolean): Option[String] =
    if m.has(MapFlag.Trial) then Some(RandomMove.TrialRefusal) else Option.when(m.has(MapFlag.NoRandomMove) && !anywhere)("这张地图不能随机传送")
  private def oldSpace(m: MapDef): Option[String] =
    if m.has(MapFlag.Trial) then Some(RandomMove.TrialRefusal) else Option.when(m.has(MapFlag.NoRandomMove))("这张地图不能瞬息移动")
  private def oldTamedBan(m: MapDef): Option[TamedBan] =
    Option.when(m.has(MapFlag.Trial))(TamedBan.Trial)
  private def oldOffered(m: mir.data.MerchantDef): List[RepairKind] = m.service match
    case MerchantService.Shop if m.itemModes.exists(OldDurable.contains) =>
      RepairKind.Normal :: (if OldSpecial.exists(m.name.contains) then List(RepairKind.Special) else Nil)
    case _ => Nil
  /**
   * #1743 前各档带几个（档表七列：回血药、回魔药、急救药、护身符、绿毒药粉、红毒药粉；太阳水都是 0），物品名照打法表的 hpPotion 等；
   * 道士才带护身符和药粉。#1743 起合成 bot-supplies.tsv，带的东西和先后要一样。
   */
  private val oldCounts: Map[String, (Int, Int, Int, Int, Int, Int)] =
    val manor = List("护卫", "将军", "护法", "长老", "庄主").map(_ -> (9999, 9999, 0, 9999, 9999, 9999))
    val trial = List("沃玛", "祖玛", "赤月", "雷霆", "终极").map(t => s"试炼$t" -> (0, 300, 0, 600, 500, 500))
    val urgent = List("沃玛" -> 0, "祖玛" -> 0, "赤月" -> 30, "雷霆" -> 60, "终极" -> 100, "星王" -> 150)
    val hire   = urgent.map((t, u) => s"雇佣$t" -> (99999, 99999, u, 1200, 600, 600)) // 红蓝药 12-09 #1847 给够
    val bounty = urgent.map((t, u) => s"赏金$t" -> (300, 300, u / 2, 600, 300, 300))
    (manor ++ trial ++ hire ++ bounty ++ List("沃玛强盗" -> (9999, 9999, 0, 600, 300, 300), "祖玛强盗" -> (9999, 9999, 0, 600, 300, 300), "赤月强盗" -> (9999, 9999, 0, 600, 300, 300), "雷霆强盗" -> (9999, 9999, 0, 600, 300, 300), "终极强盗" -> (9999, 9999, 0, 1000, 500, 500))).toMap
  private def oldSupplies(rank: String, job: Job): List[(String, Int)] =
    val (hp, mp, ur, ta, gr, ye) = oldCounts(rank)
    val potions = List("强效金创药" -> hp, "强效魔法药" -> mp, "万年雪霜" -> ur)
    val charms  = if job == Job.Taoist then List("护身符(大)" -> ta, "灰色药粉(大量)" -> gr, "黄色药粉(大量)" -> ye) else Nil
    potions.filter(_._2 > 0) ++ charms.filter(_._2 > 0)
  /** 搬表前 BotAi.best 的排序键（不含距离）：先残血，再法师、带宝宝的道士、其他 */
  private def oldRank(lowHp: Boolean, job: Job, pets: Boolean): (Boolean, (Boolean, Boolean)) =
    (!lowHp, (job != Job.Wizard, !(job == Job.Taoist && pets)))

  /** 搬表前就有的图（卧龙山庄 #1570 是之后加的，规矩另在 ManorSpec 测） */
  private def maps: List[MapDef] = catalog.data.maps.filterNot(mir.rules.ManorRules.isManor)
  private def items = Tuning.current.items.all

  def spec = suite("非数字的可调项搬进表（#1580）")(
    test("内置表的值和搬表前代码里写死的一样") {
      val econ = tsvValues(EconomyParams.File)
      val bot  = tsvValues(BotParams.File)
      val room = tsvValues(TrialRoomParams.File)
      val t    = Tables.builtin
      assertTrue(
        econ("forgeJewelSlots") == "项链 左手镯 右手镯 左戒指 右戒指",
        econ("repairModes").split(" ").map(_.toInt).toSet == OldDurable,
        econ("repairSpecialWords").split(" ").toList == OldSpecial,
        t.mineOres.rows.toList.map(o => (o.item.value, o.band, o.haul)) == OldOres,
        t.bestiary.shelves.toList.map(s => s.label -> s.pick) == OldShelves,
        bot("targetOrder") == "残血 法师 带宝宝的道士",
        room("tamedPets") == "0", room("randomMove") == "0", room("drugs") == "只能喝魔法药",
        Tables.check(t, catalog) == Nil
      )
    },
    test("改了写法的规则和搬表前逐点一样：每张图的许喝药、随机传送、诱惑宝宝，每家店的修理，人机带的东西和挑目标先后，图鉴栏目") {
      val dmg  = items.filter(_.dura > 0).map(d => d -> ItemInstance(ItemUid(1L), d.name, d.dura / 2, d.dura)).toList
      val shops = catalog.merchants
      val bag  = items.zipWithIndex.map((d, i) => ItemInstance(ItemUid(i.toLong), d.name, d.dura, d.dura))
      val combos = for l <- List(true, false); j <- Job.values.toList; p <- List(true, false) yield (l, j, p)
      import scala.math.Ordering.Implicits.seqOrdering
      val order = BotTactics.standard(BotParams.targetOrder)
      // 新旧两种排序键对任意两人比出的先后一样
      val sameOrder = combos.forall(a => combos.forall { b =>
        val n = Ordering[Vector[Boolean]].compare(BotTactics.preyRank(order, a._1, a._2, a._3), BotTactics.preyRank(order, b._1, b._2, b._3)).sign
        val o = Ordering[(Boolean, (Boolean, Boolean))].compare(oldRank(a._1, a._2, a._3), oldRank(b._1, b._2, b._3)).sign
        n == o
      })
      assertTrue(
        maps.exists(_.has(MapFlag.Trial)), maps.filter(_.has(MapFlag.Trial)).forall(_.has(MapFlag.NoDrug)),
        maps.forall(m => Drugs.at(m) == oldDrug(m)),
        maps.forall(m => List(true, false).forall(a => RandomMove.scrollRefusal(m, a) == oldScroll(m, a))),
        maps.forall(m => RandomMove.spaceMoveRefusal(m) == oldSpace(m)),
        maps.forall(m => SpellRules.tamedBan(m) == oldTamedBan(m)),
        shops.exists(m => Repair.offered(m).contains(RepairKind.Special)),
        shops.forall(m => Repair.offered(m) == oldOffered(m)),
        shops.forall(m => dmg.forall((d, it) => RepairKind.values.forall { k =>
          Repair.refusal(m, k, d, it).isEmpty == (oldOffered(m).contains(k) && OldDurable.contains(d.mode) && m.itemModes.contains(d.mode) && Repair.worth(d, it) > 0)
        })),
        Tables.builtin.botRanks.rows.forall(rk => Job.values.forall(j => BotSquads.supplies(rk, j).toList.map((n, c) => n.value -> c) == oldSupplies(rk.key, j))),
        Tables.builtin.botRanks.rows.size == oldCounts.size,
        sameOrder,
        Bestiary.Shelves.map(s => s.label -> s.monsters) == OldShelves
      )
    },
    test("换表后规则立刻读新值") {
      val trial = maps.find(_.has(MapFlag.Trial)).get
      val shop  = catalog.merchants.find(m => Repair.offered(m).contains(RepairKind.Special)).get
      val edited = tables(
        setKeys(TrialRoomParams.File, "tamedPets" -> "1", "randomMove" -> "1", "drugs" -> "随便喝") ++
          Map(EconomyParams.File -> setKeys(EconomyParams.File, "forgeJewelSlots" -> "项链", "repairSpecialWords" -> "", "repairModes" -> "5")(EconomyParams.File)) ++
          Map(BotParams.File -> setKeys(BotParams.File, "targetOrder" -> "战士")(BotParams.File)) ++
          Map(BotSupplyTable.File -> setLine(BotSupplyTable.File, "卧龙山庄\t\t强效金创药\t", "卧龙山庄\t\t金创药(中量)\t9999\t回血药")(BotSupplyTable.File)) ++
          Map(MineOreTable.File -> setLine(MineOreTable.File, "黑铁矿石\t", "黑铁矿石\t46\t56\t换金币")(MineOreTable.File)) ++
          Map(BestiaryTable.File -> setLine(BestiaryTable.File, "封魔谷\t", "封魔谷\t全部")(BestiaryTable.File))
      )
      def snapshot = (
        Drugs.at(trial), RandomMove.scrollRefusal(trial, false), SpellRules.tamedBan(trial),
        Forge.isJewel(Tuning.current.items.item(ItemName("力量戒指")).get), Repair.offered(shop),
        BotSquads.supplies(BotSquads.rank("护卫").get, Job.Warrior).head._1.value,
        BotTactics.preyRank(BotTactics.standard(BotParams.targetOrder), true, Job.Warrior, false),
        Mining.kept.map(_.item.value), Bestiary.Shelves.last.monsters
      )
      val before = snapshot
      val during = Tuning.withTables(edited)(snapshot)
      assertTrue(
        before == (DrugRule.ManaOnly, Some(RandomMove.TrialRefusal), Some(TamedBan.Trial), true, List(RepairKind.Normal, RepairKind.Special),
          "强效金创药", Vector(false, true, true), List("黑铁矿石"), mir.model.MonsterPick.Bosses),
        during._1 == DrugRule.Any, during._2 == None, during._3 == None, during._4 == false,
        during._5 == (if shop.itemModes.contains(5) then List(RepairKind.Normal) else Nil),
        during._6 == "金创药(中量)", during._7 == Vector(false), during._8 == Nil, during._9 == mir.model.MonsterPick.All,
        Tables.check(edited, catalog) == Nil,
        snapshot == before
      )
    },
    test("坏表整份不要") {
      val badMode   = errs(setKeys(EconomyParams.File, "repairModes" -> "5 5"))
      val wrongKind = loadErrs(setLine(BotSupplyTable.File, "卧龙山庄\t\t强效金创药\t", "卧龙山庄\t\t太阳水\t9999\t回血药"))
      val twoUses   = errs(setLine(BotSupplyTable.File, "卧龙山庄\t\t强效魔法药\t", "卧龙山庄\t\t金创药(中量)\t9999\t回血药"))
      val charmUse  = loadErrs(setLine(BotSupplyTable.File, "卧龙山庄\t道士\t护身符(大)\t", "卧龙山庄\t道士\t护身符(大)\t9999\t急救药"))
      val noUse     = loadErrs(setLine(BotSupplyTable.File, "卧龙山庄\t\t强效金创药\t", "卧龙山庄\t\t强效金创药\t9999\t"))
      val noPack    = loadErrs(setLine(BotSupplyTable.File, "试炼\t", ""))
      val badPrey   = errs(setKeys(BotParams.File, "targetOrder" -> "残血 牧师"))
      val dupPrey   = errs(setKeys(BotParams.File, "targetOrder" -> "法师 法师"))
      val badDrug   = errs(setKeys(TrialRoomParams.File, "drugs" -> "只能喝红药"))
      val overlap   = errs(setLine(MineOreTable.File, "银矿\t", "银矿\t3\t21\t换金币"))
      val twoRest   = errs(setLine(MineOreTable.File, "金矿\t", "金矿\t\t\t换金币"))
      val beyond    = loadErrs(setLine(MineOreTable.File, "黑铁矿石\t", "黑铁矿石\t46\t120\t进包裹"))
      val oreItem   = loadErrs(setLine(MineOreTable.File, "铜矿\t", "紫金矿\t\t\t换金币"))
      val badHaul   = errs(setLine(MineOreTable.File, "铜矿\t", "铜矿\t\t\t卖掉"))
      val noShelf   = loadErrs(setLine(BestiaryTable.File, "圣域\t", ""))
      val badPick   = errs(setLine(BestiaryTable.File, "圣域\t", "圣域\t一半"))
      assertTrue(
        badMode.exists(_.contains("写了不止一次")),
        wrongKind.exists(e => e.contains("太阳水") && e.contains("回血药")),
        twoUses.exists(_.contains("一种用途只能带一样")), charmUse.exists(_.contains("要空着")), noUse.exists(_.contains("要写")),
        noPack.exists(_.contains("补给「试炼」")),
        badPrey.exists(_.contains("牧师")), dupPrey.exists(_.contains("写了不止一次")),
        badDrug.exists(_.contains("只能喝红药")),
        overlap.exists(_.contains("重叠")), twoRest.exists(_.contains("其余")),
        beyond.exists(_.contains("mineOreRoll")), oreItem.exists(_.contains("紫金矿")), badHaul.exists(_.contains("卖掉")),
        noShelf.exists(_.contains("圣域")), badPick.exists(_.contains("一半"))
      )
    }
  )
