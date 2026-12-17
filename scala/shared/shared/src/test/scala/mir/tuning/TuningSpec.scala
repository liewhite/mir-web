package mir.tuning

import mir.data.Catalog
import mir.core.MonsterName
import mir.model.{MonsterRank, PetBreed}
import mir.core.{ItemName, ItemUid}
import mir.model.ItemInstance
import mir.model.GearTier
import mir.rules.{DeathDrops, BlessOil, Forge, GearTiers, Mining, Purchase, Rates, SpellRules}
import mir.model.DeathDrop
import mir.testkit.TestFiles
import zio.test.*

/** 本服数值表（#1452）：内置那份解得开、和迁移前的代码常量一模一样；坏表整份被拒；换表后规则立刻读新值。 */
object TuningSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  private val good = Builtin.files

  private def errs(files: Map[String, String]): List[String] = Tables.decode(files).left.getOrElse(Nil)
  private def rates(edit: String => String) = good.updated(GlobalRates.File, edit(good(GlobalRates.File)))
  /** 把全局倍率表里这些键的值改掉（不管表里现在是多少） */
  private def setRates(kv: (String, String)*) = setIn(good, GlobalRates.File)(kv*)
  /** 把键值表 file 里这些键的值改掉（不管表里现在是多少），在 files 上改 */
  private def setIn(files: Map[String, String], file: String)(kv: (String, String)*): Map[String, String] =
    files.updated(file, files(file).split("\n", -1).map { line =>
      val cells = line.split("\t", -1)
      kv.find((k, _) => cells.head == k).fold(line)((k, v) => (Array(k, v) ++ cells.drop(2)).mkString("\t"))
    }.mkString("\n"))
  private def setRate(k: String, v: String) = setRates(k -> v)
  private def spellVs(edit: String => String) = good.updated(SpellVsTable.File, edit(good(SpellVsTable.File)))
  private def mons(edit: String => String)    = good.updated(MonsterTable.File, edit(good(MonsterTable.File)))
  private val monCols = MonsterTable.Columns :+ "备注"
  /** 怪物表里 name 那一行改几格（列名 → 新值） */
  private def editMon(name: String, cells: (String, String)*)(text: String): String =
    text.split("\n", -1).map { line =>
      val cs = line.split("\t", -1)
      if cs.head == name then monCols.indices.map(i => cells.toMap.getOrElse(monCols(i), cs(i))).mkString("\t") else line
    }.mkString("\n")
  /** 照 base 那一行抄一行新的（改名、改几格），接在表末尾用 */
  private def monLine(base: String, name: String, cells: (String, String)*): String =
    val cs = good(MonsterTable.File).split("\n").find(_.startsWith(base + "\t")).get.split("\t", -1)
    monCols.indices.map(i => (cells.toMap + ("怪名" -> name)).getOrElse(monCols(i), cs(i))).mkString("\t") + "\n"
  private def spawns(edit: String => String)  = good.updated(SpawnTable.File, edit(good(SpawnTable.File)))
  private def menu(edit: String => String)    = good.updated(TeleportTable.File, edit(good(TeleportTable.File)))
  private def mapsTsv(edit: String => String) = good.updated(MapTable.File, edit(good(MapTable.File)))
  /** 地图表里编号 id 那一行换成 row（制表符分格，不带备注） */
  private def setMap(id: String, row: String)(text: String): String =
    text.split("\n", -1).map(l => if l.startsWith(id + "\t") then row else l).mkString("\n")

  /** 合并怪物表（#1536）前 monster-ranks.tsv 里的 25 个 boss */
  private val oldBosses = Set(
    "沃玛教主 祖玛教主 千年树妖 石墓尸王 牛魔王 赤月恶魔 双头金刚 双头血魔 黄泉教主 虹魔教主",
    "暗之沃玛教主 暗之牛魔王 暗之双头金刚 暗之双头血魔 暗之黄泉教主 暗之虹魔教主 魔龙教主 暗之魔龙教主 暗之赤月恶魔",
    "圣域血魔 圣域金刚 圣域修罗 圣域教主 圣域魔魂 圣域牛魔王"
  ).flatMap(_.split(" ")).map(MonsterName(_))

  def spec = suite("数值表（#1452）")(
    test("内置表解得开、和游戏数据对得上") {
      assertTrue(Tables.decode(good).isRight, Tables.check(Tables.builtin, catalog).isEmpty, Tables.load(good, catalog).isRight)
    },
    test("数值表差量（#1529）：只带改了的表；以内置为底、以现在为底各自并对；并上没变就原样、回到内置就用内置那份；并上解不开报错") {
      val builtin = Tables.builtin
      val dearer  = Tables.decode(setRate("exp", "777")).toOption.get
      val both    = Tables.decode(setRate("exp", "777").updated(SpellVsTable.File, good(SpellVsTable.File) + "# 说明\n")).toOption.get
      val enter   = TablePatch.onEnter(dearer)
      val reload  = TablePatch.onReload(dearer, both)
      val back    = TablePatch.onReload(both, builtin)
      // 页面手上是上次连接收的表（both），重连又收到以内置为底的：照样得到服务端用的 dearer
      val reconnect = Tables.patched(both, enter)
      val onBuiltin = Tables.patched(dearer, TablePatch.onEnter(builtin))
      val bad       = Tables.patched(builtin, TablePatch.OverCurrent(Map(GlobalRates.File -> "键\t值\nexp\t很多\n")))
      assertTrue(
        TablePatch.onEnter(builtin) == TablePatch.OverBuiltin(Map.empty),
        enter == TablePatch.OverBuiltin(Map(GlobalRates.File -> dearer.files(GlobalRates.File))),
        reload == TablePatch.OverCurrent(Map(SpellVsTable.File -> both.files(SpellVsTable.File))),
        back.files.keySet == Set(GlobalRates.File, SpellVsTable.File),
        Tables.patched(builtin, enter).map(_.files) == Right(dearer.files),
        Tables.patched(builtin, enter).map(_.rates(GlobalRates.exp)) == Right(777),
        Tables.patched(dearer, reload).map(_.files) == Right(both.files),
        Tables.patched(both, back).exists(_ eq builtin),
        reconnect.map(_.files) == Right(dearer.files),
        onBuiltin.exists(_ eq builtin),
        Tables.patched(dearer, enter).exists(_ eq dearer),
        Tables.patched(dearer, TablePatch.OverCurrent(Map.empty)).exists(_ eq dearer),
        bad.isLeft
      )
    },
    // 迁移时确认和原来的代码常量一样（行为零变化）；以后改表里的数，这里跟着改，算一次确认
    test("全局倍率是表里写的那些；#1584 按玩法搬走的键在新表里还是原来的数") {
      val t = Tables.builtin
      import GlobalRates as G
      assertTrue(
        GlobalRates.keyNames.toSet == Set("exp", "tame", "maxDropsPerKill", "lootWardMs", "petCatchUpMs", "tamedMax", "summonsEach", "tameMaxHp",
          "randomScrollAnywhere", "pocketStorageCalmMs", "goldMax"),
        t.rates(G.exp) == 100, t.rates(G.tame) == 5, t.rates(G.maxDropsPerKill) == 10, t.rates(G.lootWardMs) == 60_000L, t.rates(G.petCatchUpMs) == 300,
        t.rates(G.tamedMax) == 6, t.rates(G.summonsEach) == 2, t.rates(G.tameMaxHp) == 2000, t.rates(G.randomScrollAnywhere), t.rates(G.pocketStorageCalmMs) == 10_000L,
        t.rates(G.goldMax) == 1_000_000_000_000L,
        // 搬走的：原 rates.tsv 的数
        t.skills(SkillParams.skillTrain) == 100,
        t.economy(EconomyParams.blessCurseOdds) == 100,
        t.economy(EconomyParams.mineOdds) == 2, t.economy(EconomyParams.maxPerBuy) == 999,
        t.combat(CombatParams.struckRegenMs) == 5000, t.combat(CombatParams.struckRegenPct) == 20, t.combat(CombatParams.petCalmMs) == 5000,
        t.combat(CombatParams.petCalmRegenMs) == 2000, t.combat(CombatParams.petCalmRegenPct) == 10,
        t.combat(CombatParams.weaponWearOdds) == 3, t.combat(CombatParams.weaponWearPerHitMilli) == 1,
        t.growth(GrowthParams.startLevel) == 10
      )
    },
    test("人机档表（#1626）：bots.tsv、manor-ranks.tsv、manor.tsv 的药量和 trial.tsv 的回魔药合并前后逐档一样") {
      import mir.core.Exp
      import mir.model.Job
      // 合并前 manor-ranks.tsv：名号 → (名字, 等级, 经验, 每件掉率万分之几, 补齐分钟, 放大百分数, 走, 跑, boss报告)；一组的职业原由 manor-outfits.tsv 推出
      val manor = Map(
        "护卫" -> ("卧龙护卫", 45, 1_000_000L, 500, 15, 100, 600, 600, false, List(Job.Warrior, Job.Wizard, Job.Taoist)),
        "将军" -> ("卧龙将军", 50, 2_000_000L, 200, 15, 110, 560, 560, false, List(Job.Warrior, Job.Wizard, Job.Taoist)),
        "护法" -> ("卧龙护法", 55, 5_000_000L, 100, 15, 120, 520, 520, false, List(Job.Warrior, Job.Wizard, Job.Taoist)),
        "长老" -> ("卧龙长老", 60, 20_000_000L, 50, 15, 130, 480, 480, false, List(Job.Warrior, Job.Wizard, Job.Taoist)),
        "庄主" -> ("卧龙庄主", 80, 100_000_000L, 50, 60, 150, 450, 450, true, List(Job.Warrior, Job.Wizard, Job.Taoist))  // 12-03 #1627：补齐 60 分钟；星王长老并进来成三个庄主；12-04 #1642：每件 0.2% → 0.5%
      )
      // 合并前 ManorRules.nameOf：一组几个职业的加「【职业第一个字】」
      def oldManorName(name: String, job: Job, size: Int) = if size > 1 then s"$name【${job.label.take(1)}】" else name
      val t = Tables.builtin.botRanks
      val manorSame = manor.forall { case (k, (name, lv, exp, drop, refill, scale, walk, run, watched, jobs)) =>
        t(k).exists(rk =>
          rk.level.contains(lv) && rk.spoils.contains(mir.tuning.BotSpoils(Exp(exp), drop)) &&
            Tables.builtin.botSpots.rows.filter(_.rank == k).forall(_.refill.contains(BotRefill(refill * 60_000L, 0))) &&
            rk.scalePct == scale && rk.gait.contains(BotGait(walk, run)) && rk.watched == watched && rk.jobs == jobs &&
            // manor.tsv 的 manorSupplyStock 9999：红药蓝药、道士的符和药粉，不带急救药（#1743 起在 bot-supplies.tsv，NamesParamsSpec 逐档核对）；不满就喝（原代码 Thirst.Full）
            rk.supplies.contains("卧龙山庄") && rk.style == "卧龙山庄" && // 原「不满就喝」，#1707 改成风格列的门槛 100
            Tables.builtin.botTactics("卧龙山庄").exists(v => v(BotParams.potionHpPct) == 100 && v(BotParams.manaPct) == 100) &&
            jobs.forall(j => rk.nameOf(j) == oldManorName(name, j, jobs.size)))
      }
      // 合并前试炼房的对手：TrialRules.foeSupplies = bots.tsv 那档去掉红药急救药、蓝药换成 trial.tsv 的 300 瓶；名字 BotSquads.Slot.name「档位职业·组号」（房里只有 0 号组）
      // 12-04 #1658 起一档按职业拆成三行，12-07 #1743 又并回一行（一个人三个职业，挑战者挑），其余照旧
      val trialSame = Tables.builtin.trials.offered.forall { g =>
        Tables.builtin.trials.get(g).flatMap(tt => t(tt.foe)).exists(r =>
          // 道士对手 12-07 #1716 起遛人（「试炼」列只改了道士的出招）
          r.level.isEmpty && r.supplies.contains("试炼") && r.style == "试炼" && r.gait.isEmpty && r.pickable &&
            r.scalePct == 100 && r.outfit == g.label && Job.values.forall(j => r.nameOf(j) == s"${g.label}${j.label}·1"))
      }
      assertTrue(manorSame, trialSame, Tables.builtin.trials.offered.size == 5, t.rows.size == 27) // 12-03 #1627 星王长老并进庄主；试炼对手 5 档、雇佣兵 6 档、赏金猎人 6 档（#1743 起各一档一行）；12-07 #1722 强盗 2 档（职业随机），12-08 加沃玛、祖玛、赤月强盗共 5 档
    },
    test("宝宝成长：和迁移前的 SpellRules.StandardGrowth（骷髅）、Rates.shinsuGrowth（神兽、白虎）一样") {
      val t        = Tables.builtin.pets
      val skeleton = SummonGrowth(350, StatGrowth(1000, 18), StatGrowth(1000, 18), StatGrowth(1000, 18))
      val shinsu   = SummonGrowth(300, StatGrowth(1000, 16), StatGrowth(650, 12), StatGrowth(850, 6))
      assertTrue(
        t(PetBreed.Skeleton) == skeleton,
        t(PetBreed.Shinsu) == shinsu,
        t(PetBreed.WhiteTiger) == shinsu
      )
    },
    test("宝宝品种（#1539）：和搬表前代码里写死的一样（骷髅、神兽 ↔ 神兽1、48 级起召唤骷髅召出白虎并占骷髅的名额）") {
      import mir.model.Skill
      import mir.data.{Extra, ShiftWhen}
      val t = Tables.builtin.pets
      def m(s: String) = MonsterName(s)
      def shift(n: String) = catalog.monster(m(n)).get.behavior.extras.collect { case Extra.Shapeshift(when) => (t.otherForm(m(n)), when) }
      assertTrue(
        t.row(PetBreed.Skeleton).copy(growth = null) == PetRow(m("变异骷髅"), None, Skill.SummonSkeleton, PetBreed.Skeleton, 0, null),
        t.row(PetBreed.Shinsu).copy(growth = null) == PetRow(m("神兽"), Some(m("神兽1")), Skill.SummonShinsu, PetBreed.Shinsu, 0, null),
        t.row(PetBreed.WhiteTiger).copy(growth = null) == PetRow(m("白虎"), None, Skill.SummonSkeleton, PetBreed.Skeleton, 48, null),
        (0 to 47).forall(l => t.summonFor(Skill.SummonSkeleton, l) == PetBreed.Skeleton),
        (48 to 200).forall(l => t.summonFor(Skill.SummonSkeleton, l) == PetBreed.WhiteTiger),
        (0 to 200).forall(l => t.summonFor(Skill.SummonShinsu, l) == PetBreed.Shinsu),
        List("变异骷髅", "神兽", "神兽1", "白虎", "骷髅").map(n => t.breedOf(m(n))) ==
          List(Some(PetBreed.Skeleton), Some(PetBreed.Shinsu), Some(PetBreed.Shinsu), Some(PetBreed.WhiteTiger), None),
        List("神兽", "神兽1", "白虎", "变异骷髅").map(n => t.otherForm(m(n))) == List(Some(m("神兽1")), Some(m("神兽")), None, None),
        SpellRules.summonedAs(m("白虎")).contains(m("变异骷髅")), SpellRules.summonedAs(m("神兽1")).contains(m("神兽")),
        SpellRules.skillOf(PetBreed.WhiteTiger) == Skill.SummonSkeleton,
        // 神兽两种形态的变身（原来写死在 Behavior 的 Race 113/114 里；#1540 起什么时候变写在怪物表「本领」）
        shift("神兽") == List((Some(m("神兽1")), ShiftWhen.Engaged)),
        shift("神兽1") == List((Some(m("神兽")), ShiftWhen.Calm)),
        shift("白虎").isEmpty, shift("变异骷髅").isEmpty
      )
    },
    test("宝宝表（#1539）：技能、名额不认识或对不上、技能缺 0 级那行、等级重复、怪名重复或写错都不要，错误一次列全") {
      def pets(edit: String => String) = good.updated(PetTable.File, edit(good(PetTable.File)))
      val skill  = errs(pets(_.replace("白虎\t白虎\t\t召唤骷髅\t骷髅\t48", "白虎\t白虎\t\t召唤白虎\t老虎\t48")))
      val slot   = errs(pets(_.replace("白虎\t白虎\t\t召唤骷髅\t骷髅\t48", "白虎\t白虎\t\t召唤神兽\t骷髅\t48")))
      val chain  = errs(pets(_.replace("骷髅\t变异骷髅\t\t召唤骷髅\t骷髅\t0", "骷髅\t变异骷髅\t\t召唤骷髅\t白虎\t0")))
      val ladder = errs(pets(_.replace("骷髅\t变异骷髅\t\t召唤骷髅\t骷髅\t0", "骷髅\t变异骷髅\t\t召唤骷髅\t骷髅\t48")))
      val dupMon = errs(pets(_.replace("白虎\t白虎\t\t", "白虎\t神兽1\t\t")))
      val typo   = Tables.load(pets(_.replace("神兽\t神兽\t神兽1\t", "神兽\t神兽\t神兽2\t")), catalog).left.getOrElse(Nil)
      assertTrue(
        skill.exists(_.contains("「召唤技能」：只认召唤神兽、召唤骷髅，现在是「召唤白虎」")),
        skill.exists(_.contains("「占谁的名额」：要写一种宝宝（骷髅、神兽、白虎），现在是「老虎」")),
        slot.exists(_.contains("白虎 占骷髅的名额，两者的召唤技能要一样")),
        chain.exists(_.contains("骷髅 占白虎的名额，白虎自己却占骷髅的")),
        ladder.exists(_.contains("召唤骷髅 没有「道士几级起召出」写 0 的一行")), ladder.exists(_.contains("召唤骷髅 有几行「道士几级起召出」都是 48")),
        dupMon.exists(_.contains("怪 神兽1 在几种宝宝里都写了")),
        typo.contains("pets.tsv：怪物表 monsters.tsv 里没有怪「神兽2」"),
        typo.contains("pets.tsv：神兽1 在怪物表里会变身，这里没写它变成什么（「变身成」）")
      )
    },
    test("怪物类别（#1539）：照原版数据表 Undead、Race 51～53 填（#1539、#1540 搬表时逐只和原数据比对过；#1552 起不数总数，加怪不用改这里）") {
      val all = Tables.builtin.monsters.rows.values.map(_.defn).toList
      def kind(n: String) = Tables.builtin.monsters.rows(MonsterName(n)).defn.kind
      assertTrue(
        List("稻草人", "骷髅", "沃玛教主", "僵尸10", "红野猪", "祖玛雕像").forall(kind(_) == mir.model.MonsterKind.Undead),
        List("半兽人", "触龙神", "楔蛾").forall(kind(_) != mir.model.MonsterKind.Undead),
        all.filter(_.kind == mir.model.MonsterKind.Animal).map(_.name.value).toSet == Set("鸡", "鹿", "羊", "狼", "护卫")
      )
    },
    test("魔法盾：和迁移前一样 0–3 级挡 40/50/60/70%、上限 200/400/600/800；表外的等级按 0 级；挡伤算法和迁移前逐点一致") {
      val t = Tables.builtin.shield
      // 迁移前的算法（小数比例 + math.round）
      def old(level: Int, so: Int, in: Int): SpellRules.ShieldHit =
        val absorb = Vector(0.4, 0.5, 0.6, 0.7).lift(level).getOrElse(0.4)
        val cap    = Vector(200, 400, 600, 800).lift(level).getOrElse(200)
        val would  = in - math.max(1, math.round(in * (1 - absorb)).toInt)
        val block  = math.max(0, math.min(would, cap - so))
        SpellRules.ShieldHit(in - block, so + block, so + block >= cap)
      val cases = for l <- -1 to 4; so <- List(0, 150, 399, 790); in <- 0 to 1200 yield (l, so, in)
      assertTrue(
        t.levels == Vector(ShieldLevel(40, 200), ShieldLevel(50, 400), ShieldLevel(60, 600), ShieldLevel(70, 800)),
        t(7) == ShieldLevel(40, 200), t(-1) == ShieldLevel(40, 200),
        cases.forall((l, so, in) => SpellRules.shieldHit(l, so, in) == old(l, so, in))
      )
    },
    test("宝宝成长表、魔法盾表：缺行、重复、不认识、超范围、两位小数、列名不对都不要") {
      def pets(edit: String => String)   = errs(good.updated(PetTable.File, edit(good(PetTable.File))))
      def shield(edit: String => String) = errs(good.updated(ShieldTable.File, edit(good(ShieldTable.File))))
      def drop(prefix: String)(t: String) = t.split("\n").filterNot(_.startsWith(prefix)).mkString("\n")
      assertTrue(
        pets(drop("白虎\t")).exists(_.contains("缺宝宝 白虎")),
        pets(_ + "骷髅\t变异骷髅\t\t召唤骷髅\t骷髅\t0\t35\t100\t1.8\t100\t1.8\t100\t1.8\t\n").exists(_.contains("宝宝 骷髅 写了 2 行")),
        pets(_ + "猫\t猫\t\t召唤骷髅\t骷髅\t0\t35\t100\t1.8\t100\t1.8\t100\t1.8\t\n").exists(_.contains("不认识的宝宝「猫」")),
        pets(t => drop("骷髅\t")(t) + "\n骷髅\t变异骷髅\t\t召唤骷髅\t骷髅\t0\t35\t100\t1.85\t5\t1.8\t100\t\t\n").count(e => e.contains("一位小数") || e.contains("超出") || e.contains("不是数")) == 3,
        pets(_.replace("\t血底数%\t", "\t血底数\t")).exists(_.contains("列名要是")),
        shield(drop("3\t")).exists(_.contains("每级都要写一行")),
        shield(_ + "1\t50\t400\t\n").exists(_.contains("「技能等级」1 写了 2 行")),
        shield(_ + "4\t80\t1000\t\n").exists(_.contains("要是 0～3")),
        shield(t => drop("2\t")(t) + "\n2\t150\t0\t\n").count(_.contains("超出允许范围")) == 2
      )
    },
    test("祝福油：和迁移前的 BlessOil 公式逐级一样（#1477）") {
      // 迁移前：0→1 必成，1→3 是 1/2，3 点起 (10 + 5 × (幸运 − 3)) × max(1, k) 次里中 2 次，9 封顶
      def oldOil(luck: Int, k: Int): Option[Double] =
        if luck >= 9 then None
        else if luck < 1 then Some(1.0)
        else if luck < 3 then Some(2.0)
        else Some((10 + 5 * (luck - 3)) * math.max(1, k) / 2.0)
      assertTrue(
        BlessOil.maxLuck == 9, BlessOil.curseOdds == 100,
        (0 to 12).forall(l => (0 to 12).forall(k => BlessOil.odds(l, k).map(_.oneIn) == oldOil(l, k))),
        Mining.chipOdds == 2, Purchase.maxPerBuy == 999
      )
    },
    test("装备档位：迁移前的 GearTiers.all（102 件，#1477）加 12-02 的三龙盔（终极，#1565）、12-07 的星王套 27 件和麻痹戒指（单独的星王档，#1705）") {
      def names(t: GearTier, s: String) = s.split(" ").map(n => ItemName(n) -> t)
      val old = (
        names(GearTier.Woma, "炼狱 魔杖 银蛇 幽灵项链 龙之戒指 幽灵手套 生命项链 红宝石戒指 思贝儿手镯 天珠项链 铂金戒指 心灵手镯 虹魔项链 虹魔手镯 虹魔戒指 魔血项链 魔血手镯 魔血戒指 记忆头盔 记忆项链 记忆手镯 记忆戒指") ++
          names(GearTier.Zuma, "裁决之杖 骨玉权杖 无极棍 龙纹剑 血饮 绿色项链 骑士手镯 力量戒指 恶魔铃铛 龙之手镯 紫碧螺 灵魂项链 三眼手镯 泰坦戒指 阎罗手套 黑铁头盔 战神盔甲(男) 战神盔甲(女) 恶魔长袍(男) 恶魔长袍(女) 幽灵战衣(男) 幽灵战衣(女)") ++
          names(GearTier.Redmoon, "屠龙 嗜魂法杖 龙牙 怒斩 逍遥扇 圣战头盔 圣战项链 圣战手镯 圣战戒指 法神头盔 法神项链 法神手镯 法神戒指 天尊头盔 天尊项链 天尊手镯 天尊戒指 天魔神甲 圣战宝甲 法神披风 霓裳羽衣 天尊道袍 天师长袍") ++
          names(GearTier.Thunder, "雷霆战甲(男) 雷霆战甲(女) 雷霆项链 雷霆护腕 雷霆战戒 雷霆腰带 雷霆战靴 烈焰魔衣(男) 烈焰魔衣(女) 烈焰项链 烈焰护腕 烈焰魔戒 烈焰腰带 烈焰魔靴 光芒道袍(男) 光芒道袍(女) 光芒项链 光芒护腕 光芒道戒 光芒腰带 光芒道靴") ++
          names(GearTier.Ultimate, "开天 镇天 玄天 凤天魔甲 凰天魔衣 战神项链 战神手镯 战神戒指 圣魔项链 圣魔手镯 圣魔戒指 真魂项链 真魂手镯 真魂戒指")
      ).toMap
      val helms = names(GearTier.Ultimate, "天龙盔 魔龙盔 圣龙盔").toMap // 12-02 #1565
      val manor = (catalog.items.map(_.name).filter(_.value.startsWith("星王")) :+ ItemName("麻痹戒指")).map(_ -> GearTier.Star).toMap // 12-07 #1705
      val dragon = names(GearTier.Star, "炎龙刃 雷龙杖 青龙刺 龙炎之刃").toMap // 12-08 #1759 火龙神殿
      assertTrue(old.size == 102, manor.size == 28, Tables.builtin.gearTiers.tiers == old ++ helms ++ manor ++ dragon, GearTiers.of(ItemName("钢铁腰带")).isEmpty)
    },
    test("物品表（#1541）：泰坦戒指表价 15000（#1518）、卖店 7500，修理按它折算；换表立刻读新数；类别、要求、属性格子写错，名字或编号重复，捆的东西不在表里，商人货单、爆率、档位里的物品不在表里都不要") {
      import mir.rules.{Pricing, Repair}
      import mir.model.{ItemInstance, RepairKind}
      import mir.core.ItemUid
      import mir.data.{ItemKind, Requirement, ScrollEffect, Stacking}
      val titan  = catalog.item(ItemName("泰坦戒指")).get
      val dragon = catalog.item(ItemName("龙之戒指")).get
      val worn   = ItemInstance.fresh(ItemUid(1L), titan).copy(dura = titan.dura / 2)
      def items(e: String => String) = good.updated(ItemTable.File, e(good(ItemTable.File)))
      def row(n: String)              = good(ItemTable.File).split("\n").find(_.split("\t", -1).lift(1).contains(n)).get
      def swap(n: String)(f: String => String)(t: String) = t.replace(row(n), f(row(n)))
      val cheaper = Tables.decode(items(swap("泰坦戒指")(_.replace("\t15000\t", "\t8000\t")))).toOption.get
      val during  = Tuning.withTables(cheaper)(catalog.item(titan.name).map(d => (Pricing.buy(d), Pricing.sell(d))))
      def kindErr(cell: String) = errs(items(swap("金创药(小量)")(_.replace("药 回血 20 回魔 0", cell))))
      val loaded  = Tables.load(items(swap("龙之戒指")(_.replace("龙之戒指", "龙之戒指X"))), catalog).left.getOrElse(Nil)
      assertTrue(
        catalog.items.map(_.id).distinct.size == catalog.items.size,
        titan.price == 15000, Pricing.buy(titan) == 15000, Pricing.sell(titan) == 7500,
        Pricing.sell(dragon) == dragon.price / 2,
        Repair.worth(titan, worn) == Repair.worth(dragon, worn.copy(name = dragon.name)),
        Repair.cost(RepairKind.Normal, titan, worn) > 100,
        during.contains((8000, 4000)),
        // 类别直接写（#1541）：药、书、捆装、超级祝福油、1.80 腰带、勋章
        catalog.item(ItemName("太阳水")).map(_.kind).contains(ItemKind.Potion(30, 40, instant = true)),
        catalog.item(ItemName("召唤神兽")).map(_.kind).contains(ItemKind.Book(Some(mir.model.Job.Taoist), 35)),
        catalog.item(ItemName("打捆护身符")).map(_.kind).contains(ItemKind.Bundle(ItemName("护身符"), 6)),
        catalog.bundleContent(catalog.item(ItemName("超级金创药")).get).map(_.name).contains(ItemName("强效金创药")),
        catalog.item(ItemName("超级祝福油")).map(_.kind).contains(ItemKind.Scroll(ScrollEffect.SuperBless)),
        catalog.item(ItemName("钢铁腰带")).map(_.kind).contains(ItemKind.Equip(List(mir.model.EquipSlot.Belt))),
        catalog.item(ItemName("荣誉勋章45号")).map(_.requirement).contains(Requirement.Level(28)),
        catalog.item(ItemName("战神戒指")).map(_.requirement).contains(Requirement.Dc(54)),
        // 身上特效（#1769，用户 12-08 定只给星王衣服）：金凤凰 3 男 4 女；空着 = 没有；超出图库套数不要
        catalog.item(ItemName("星王战甲(男)")).flatMap(_.humEffect).contains(3),
        catalog.item(ItemName("星王道袍(女)")).flatMap(_.humEffect).contains(4),
        catalog.items.count(_.humEffect.isDefined) == 6,
        errs(items(swap("星王战甲(男)")(_.replace("\t10\t3\t", "\t10\t21\t")))).exists(_.contains("超出允许范围")),
        kindErr("药 回血 20").exists(_.contains("「类别」：只能写")),
        kindErr("宝石").exists(_.contains("「类别」：只能写")),
        kindErr("技能书 弓手 7级").exists(_.contains("「类别」：只能写")),
        errs(items(swap("打捆护身符")(_.replace("捆装 护身符", "捆装 护身符X")))).exists(_.contains("打捆护身符 是「捆装 护身符X」，表里没有「护身符X」")),
        errs(items(swap("打捆护身符")(_.replace("捆装 护身符", "捆装 回城卷包")))).exists(_.contains("又是捆装")),
        errs(items(swap("龙之戒指")(_.replace("\t0-5\t", "\t5\t")))).exists(_.contains("「下限-上限」或空着")),
        errs(items(swap("龙之戒指")(_.replace("攻击 37", "智力 37")))).exists(_.contains("「要求」")),
        errs(items(_ + row("泰坦戒指") + "\n")).exists(_.contains("物品 泰坦戒指 写了 2 行")),
        errs(items(_ + row("泰坦戒指").replace("泰坦戒指", "泰坦戒指2") + "\n")).exists(_.contains("编号 335 写了 2 行")),
        errs(items(swap("龙之戒指")(_.replace("\t15000\t", "\t-1\t")))).exists(_.contains("超出允许范围")),
        errs(items(swap("龙之戒指")(_.replace("\t15000\t", "\t1.5\t")))).exists(_.contains("不是整数")),
        // 改名 = 原名没了：商人卖的、爆率表、档位表、人机装备里写的都对不上
        loaded.exists(_.contains("物品表 items.tsv 里没有物品「龙之戒指」")),
        ItemTable.dropped(Tables.builtin.items, Tables.decode(items(swap("龙之戒指")(_.replace("龙之戒指", "龙之戒指X")))).toOption.get.items) ==
          List("items.tsv：换表不能删掉或改名已有的物品「龙之戒指」（玩家身上可能有；要删先发版处理存档）"),
        ItemTable.dropped(Tables.builtin.items, Tables.builtin.items).isEmpty,
        // 材料、其他后面的「可叠」（#2011）：龙魂叠，矿石不叠；带持久的不许标；线上换表只许加不许去
        catalog.item(ItemName("龙魂")).map(_.kind).contains(ItemKind.Material(Stacking.Pile)),
        catalog.item(ItemName("龙魂")).exists(ItemKind.stacks),
        catalog.item(ItemName("铁矿")).map(_.kind).contains(ItemKind.Material(Stacking.Single)),
        !catalog.item(ItemName("铁矿")).exists(ItemKind.stacks),
        kindErr("材料 叠").exists(_.contains("「类别」：只能写")),
        errs(items(swap("铁矿")(_.replace("\t材料\t", "\t材料 可叠\t")))).exists(_.contains("铁矿 标了「可叠」，「持久」就要空着")),
        Tables.swapErrors(Tables.builtin, Tables.decode(items(swap("龙魂")(_.replace("材料 可叠", "材料")))).toOption.get) ==
          List("items.tsv：换表不能把可叠的「龙魂」改成不可叠（玩家手里的一叠会只剩 1 个；要改先发版处理存档）"),
        Tables.swapErrors(Tables.builtin, Tables.decode(items(swap("祖玛头像")(_.replace("\t其他\t", "\t其他 可叠\t")))).toOption.get).isEmpty,
        // 旧表带持久的、挖矿出的矿石不许换表改成可叠（#2104：每件持久/纯度不同，并成一叠会丢）
        Tables.swapErrors(Tables.builtin, Tables.decode(items(swap("食人树叶")(_.replace("\t材料\t", "\t材料 可叠\t").replace("\t20\t", "\t\t")))).toOption.get) ==
          List("items.tsv：换表不能把「食人树叶」改成可叠（每件持久/纯度不同，并成一叠会丢掉）"),
        Tables.swapErrors(Tables.builtin, Tables.decode(items(swap("铁矿")(_.replace("\t材料\t", "\t材料 可叠\t").replace("\t10000\t", "\t\t")))).toOption.get) ==
          List("items.tsv：换表不能把「铁矿」改成可叠（每件持久/纯度不同，并成一叠会丢掉）")
      )
    },
    test("线上换表不许改召唤品种的怪名、变身成（#1586）：在场、存档里的宝宝会被当成诱惑来的而删掉；成长、等级照改") {
      def pets(edit: Array[String] => Array[String]): Tables =
        Tables.decode(good.updated(PetTable.File, good(PetTable.File).split("\n", -1).map { l =>
          val c = l.split("\t", -1)
          if c.head == "神兽" then edit(c).mkString("\t") else l
        }.mkString("\n"))).fold(e => throw AssertionError(e.mkString("；")), identity)
      val noShift = pets(_.updated(2, "")) // 变身成：神兽1 → 不变身
      val grow    = pets(_.updated(7, "90")) // 血底数%
      val want    = List("pets.tsv：换表不能改「神兽」的怪名、变身成（在场、存档里的这种宝宝会被当成诱惑来的而删掉；要改先发版处理存档）")
      assertTrue(
        Tables.swapErrors(Tables.builtin, noShift) == want,
        Tables.swapErrors(Tables.builtin, grow).isEmpty,
        Tables.swapErrors(Tables.builtin, Tables.builtin).isEmpty,
        // 物品改名也走同一个入口
        Tables.swapErrors(Tables.builtin, Tables.decode(good.updated(ItemTable.File, good(ItemTable.File).replace("\t龙之戒指\t", "\t龙之戒指X\t"))).toOption.get)
          .exists(_.contains("换表不能删掉或改名已有的物品「龙之戒指」"))
      )
    },
    test("祝福油表、装备档位表：跳号、重复、超范围、空表、是否写错、两位小数、档位或物品名写错都不要，错误一次列全") {
      def edit(f: String)(e: String => String) = good.updated(f, e(good(f)))
      def drop(prefix: String)(t: String)       = t.split("\n").filterNot(_.startsWith(prefix)).mkString("\n")
      def oil(e: String => String)              = errs(edit(BlessOilTable.File)(e))
      def gear(e: String => String)             = errs(edit(GearTierTable.File)(e))
      val typo     = Tables.load(edit(GearTierTable.File)(_ + "屠龙刀\t赤月\t\n"), catalog).left.getOrElse(Nil)
      assertTrue(
        oil(t => drop("8\t")(t) + "\n8\t17.25\t对\t\n").count(e => e.contains("一位小数") || e.contains("要写「是」或「否」")) == 2,
        oil(drop("4\t")).exists(_.contains("缺 4")),
        oil(_.replace("\t乘武器档k\t", "\t乘k\t")).exists(_.contains("列名要是")),
        gear(_ + "钢铁腰带\t金\t\n").exists(_.contains("不认识的档位「金」")),
        gear(_ + "屠龙\t祖玛\t\n").exists(_.contains("装备 屠龙 写了 2 行")),
        typo == List("gear-tiers.tsv：物品表 items.tsv 里没有物品「屠龙刀」")
      )
    },
    test("换强化、祝福油、装备档位表后规则立刻读新值，换回来复原（#1477）") {
      val edited = good
        .updated(ForgeTable.File, good(ForgeTable.File).replace("\n攻击\t1\t12\t20\t30\t90", "\n攻击\t1\t12\t20\t30\t50"))
        .updated(BlessOilTable.File, good(BlessOilTable.File).split("\n").filterNot(l => l.startsWith("7\t") || l.startsWith("8\t")).mkString("\n"))
        .updated(GearTierTable.File, good(GearTierTable.File).replace("\n屠龙\t赤月\t", "\n屠龙\t祖玛\t"))
      def snapshot = (Forge.quote(ItemInstance.fresh(ItemUid(1), catalog.item(ItemName("屠龙")).get), UpgradeStat.Dc, Nil, catalog.item).step.map(_.fullChance), BlessOil.maxLuck, BlessOil.odds(7, 1).map(_.oneIn), GearTiers.of(ItemName("屠龙")))
      val before = snapshot
      val during = Tuning.withTables(Tables.decode(edited).toOption.get)(snapshot)
      assertTrue(
        before == (Some(9000), 9, Some(15.0), Some(GearTier.Redmoon)),
        during == (Some(5000), 7, None, Some(GearTier.Zuma)),
        snapshot == before
      )
    },
    test("换回血、初始等级、死亡掉落表后规则立刻读新值，换回来复原（#1478、#1573）") {
      import mir.rules.Recovery
      import mir.model.KillerKind
      import mir.world.StarterKit
      val edited = setIn(setIn(good, CombatParams.File)(
        "struckRegenMs" -> "8000", "struckRegenPct" -> "50",
        "petCalmMs" -> "3000", "petCalmRegenMs" -> "1000", "petCalmRegenPct" -> "25"
      ), GrowthParams.File)("startLevel" -> "5").updated(DeathDropTable.File, good(DeathDropTable.File) + "*\t\t怪\t7\t2.5\t\n")
      // 血上限 750：原版每跳 750/75+1 = 11
      def snapshot = (
        DeathDrops.slainBy(mir.core.MapId("0"), KillerKind.Monster), Recovery.monster(750, Some(6000L)), Recovery.monster(750, Some(1000L)),
        Recovery.pet(750, 4000L), StarterKit.level
      )
      val before = snapshot
      val during = Tuning.withTables(Tables.decode(edited).toOption.get)(snapshot)
      assertTrue(
        before == (DeathDrop(bagPerTenThousand = 200, wornPerTenThousand = 100), Recovery.Tick(6000, 11, 0), Recovery.Tick(6000, 2, 0), Recovery.Tick(6000, 11, 0), 10),
        during == (DeathDrop(bagPerTenThousand = 700, wornPerTenThousand = 250), Recovery.Tick(6000, 5, 0), Recovery.Tick(6000, 5, 0), Recovery.Tick(1000, 187, 0), 5),
        snapshot == before,
        errs(setIn(good, CombatParams.File)("struckRegenPct" -> "101")).exists(_.contains("101 超出允许范围 0～100")),
        errs(setIn(good, GrowthParams.File)("startLevel" -> "0")).exists(_.contains("0 超出允许范围 1～60")),
        errs(good.updated(CombatParams.File, good(CombatParams.File).split("\n").filterNot(_.startsWith("petCalmMs\t")).mkString("\n"))).contains("combat.tsv：缺键 petCalmMs")
      )
    },
    test("技能伤害比例：雷电术、疾光电影、灭天火、流星火雨打不死 150%，地狱雷光不死 100%、其余 10%，没写的 100%") {
      val t = Tables.builtin.spellVs
      assertTrue(
        t.pct == Map(
          "雷电术"   -> Map(Versus.Undead -> 150),
          "疾光电影" -> Map(Versus.Undead -> 150),
          "灭天火"   -> Map(Versus.Undead -> 150),
          "流星火雨" -> Map(Versus.Undead -> 150),
          "地狱雷光" -> Map(Versus.Common -> 10, Versus.Undead -> 100, Versus.Animal -> 10, Versus.Human -> 10)
        ),
        t.percent("火球术", Versus.Undead) == 100,
        t.specials("地狱雷光") == List(Versus.Common -> 10, Versus.Animal -> 10, Versus.Human -> 10)
      )
    },
    test("职业加成：战士攻防魔防 180%、普攻基础间隔 720 毫秒，法师攻击技能 150%（#1809 去掉施法提速列）") {
      import mir.model.Job
      val t = Tables.builtin.jobs
      assertTrue(
        t(Job.Warrior) == JobBonus(bodyPct = 180, spellPct = 100, hitIntervalMs = Some(720)),
        t(Job.Wizard) == JobBonus(bodyPct = 100, spellPct = 150, hitIntervalMs = None),
        t(Job.Taoist) == JobBonus(bodyPct = 100, spellPct = 100, hitIntervalMs = None)
      )
    },
    test("怪物表的 boss 和名单：合并前的 25 个 boss 加原精英里的 12 种、后加的魔龙树妖、不能诱惑、boss报告，没写的是普通（#1536、#1548、#1565）") {
      val t = Tables.builtin.monsters
      def names(s: String) = s.split(" ").map(MonsterName(_)).toSet
      val elites = names("白野猪 邪恶毒蛇 邪恶钳虫 触龙神 骷髅精灵 暗之骷髅精灵 虹魔猪卫 虹魔猪卫0 半兽统领 魔龙巨蛾 魔龙力士 魔龙战将")
      val swarm  = names("楔蛾 沃玛战将 尸王") // 成群刷的原精英，12-02 #1548 拿掉
      assertTrue(
        oldBosses.size == 25, elites.size == 12, t.bosses == oldBosses ++ elites ++ names("魔龙树妖 火龙神"), Rates.bosses == t.bosses, // 原精英 #1536 改成 boss
        swarm.forall(n => t.rankOf(n) == MonsterRank.Common),
        t.rankOf(MonsterName("沃玛教主1")) == MonsterRank.Common, // 带数字后缀的变体不跟着本名（和合并前一样）
        t.rankOf(MonsterName("虎卫")) == MonsterRank.Common,
        // 诱惑只看这个名单和血量（#1536）：原 boss 里血量够低的暗之牛魔王、沃玛教主1 补进名单，保持不能收
        t.flagged(MonsterFlag.NoTame) == names("练功师 宝箱 稻草人 圣域稻草人 触龙神 暗之牛魔王 沃玛教主1") ++ names("稻草人1 鸡 鹿 羊 狼 护卫") ++ // 后 6 个 #1539 写进名单
          names("火龙神 火龙守护兽 火龙守护兽1 恶魔蝙蝠"), // 12-08 #1759 火龙神殿
        t.flagged(MonsterFlag.Watched) == names("虎卫 鹰卫")
      )
    },
    test("boss 走路写在怪物表（#1536）：原「boss 每格最多 333」管到的 boss 写成 333，游戏数据本来更快或不走的照旧") {
      def walk(n: MonsterName) = catalog.monster(n).get.walkSpeed
      def walks(s: String)     = s.split(" ").toList.map(n => walk(MonsterName(n)))
      assertTrue(
        oldBosses.forall(walk(_) <= 333),
        walks("沃玛教主 千年树妖 牛魔王 魔龙教主 暗之魔龙教主").forall(_ == 333),
        walks("祖玛教主 赤月恶魔 暗之赤月恶魔") == List(300, 0, 0)
      )
    },
    test("爆率表（#1520）：怪名、物品、地图、图名写错整份不要") {
      val d = Tables.builtin.drops
      def drops(edit: String => String) = good.updated(DropTable.File, edit(good(DropTable.File)))
      val typo = Tables.load(drops(_ + "鸡\t*\t\t鸡腿\t1/2\t1\t1\n沃玛教猪\t*\t\t肉\t1/2\t1\t1\n鸡\tXX9\t\t肉\t1/2\t1\t1\n鸡\t0 1\t比奇省 银杏山谷\t肉\t1/2\t1\t1\n"), catalog).left.getOrElse(Nil)
      // 祖玛教主只单写了刷它的几张图、没有 * 行：把 D515 的行写成 D514（图存在但不刷教主），D515 就什么都不掉
      val moved = Tables.load(drops(_.replace("祖玛教主\tD515\t", "祖玛教主\tD514\t")), catalog).left.getOrElse(Nil)
      assertTrue(
        moved.exists(_.contains("祖玛教主 单写了地图 D514，但它不刷在那张图")),
        moved.exists(_.contains("祖玛教主 刷在 D515，表里既没有这张图的行也没有 * 行")),
        d.monsters.nonEmpty, // 不数有掉落的怪有几种（#1552，加怪不用改这里）；刷怪表和爆率表对不对得上由 Tables.load 整份校验
        d.monsters.keys.forall(catalog.monster(_).isDefined),
        typo.exists(_.contains("没有物品「鸡腿」")), typo.exists(_.contains("没有怪「沃玛教猪」")), typo.exists(_.contains("没有地图「XX9」")),
        typo.exists(_.contains("地图 1 叫「"))  // 图名对不上（#1536 起图名是校验的列）
      )
    },
    test("刷怪表（#1528）：12-01 原样导出 game.json 的刷怪点（#1552 起不数总数，加刷怪点不用改这里）；列名、空格子、超范围、图和怪写错、图名对不上都不要，和爆率表对不上也不要") {
      val t        = Tables.builtin.spawns
      val badCol   = errs(spawns(_.replace("\t刷新分钟\t", "\t刷新\t")))
      val cells    = errs(spawns(_ + "D515\t\t\t1\t1\t0\t0\t1441\t\n"))
      val typo     = Tables.load(spawns(_ + "XX9\t\t鸡\t1\t1\t0\t1\t5\t\nD515\t\t沃玛教猪\t1\t1\t0\t1\t5\t\nD515\t比奇省\t鸡\t1\t1\t0\t1\t5\t\n"), catalog).left.getOrElse(Nil)
      // 祖玛教主在爆率表只单写了刷它的几张图、没有 * 行：刷到别的图上就什么都不掉，整份不要
      val stray    = Tables.load(spawns(_ + "D514\t\t祖玛教主\t1\t1\t0\t1\t30\t\n"), catalog).left.getOrElse(Nil)
      assertTrue(
        t.on(mir.core.MapId("D515")).map(s => (s.monster.value, s.count, s.minutes)) == Vector(("角蝇", 2, 16), ("祖玛教主", 1, 30)),
        badCol.exists(_.contains("列名要是")),
        cells.exists(_.contains("「怪名」是空的")), cells.exists(_.contains("「数量」：0 超出允许范围")),
        typo.exists(_.contains("没有地图「XX9」")), typo.exists(_.contains("没有怪「沃玛教猪」")),
        typo.exists(_.contains("地图 D515 叫「祖玛教主之家」，表里写的是「比奇省」")),
        stray.exists(_.contains("祖玛教主 刷在 D514，表里既没有这张图的行也没有 * 行"))
      )
    },
    test("怪物表（#1540）：查怪读现在生效的表，换表后立刻读新数，换回来复原；行为、守卫也写在表里") {
      import mir.data.{GuardKind, GuardPrey, Hiding, MissileFx, Retarget, Strike}
      val moth   = MonsterName("魔龙巨蛾")
      val now    = catalog.monster(moth).get
      val edited = Tables.decode(mons(editMon("魔龙巨蛾", "血" -> "9000"))).toOption.get
      val during = Tuning.withTables(edited)(catalog.monster(moth).get)
      def mon(n: String) = catalog.monster(MonsterName(n)).get
      assertTrue(
        now.hp == 6000, now.dc == mir.data.Span(70, 130),
        during == now.copy(hp = 9000),
        catalog.monster(moth).get == now,
        // 巨蛾远程带毒（原来用编造的 Race 121），毒刺照外观
        now.behavior.strike == Strike.Missile(7, Some(MissileFx("mon22", 350, 10, 6, eightDirs = true)), poison = true),
        mon("食人花").behavior == mir.data.Behavior(Strike.Melee, Hiding.Burrow(4, 4), rooted = true, retarget = Retarget.EachAttack),
        mon("赤月恶魔").behavior.strike == Strike.Area(16, venom = None, mark = Some(mir.data.Behavior.BigHeartSpike)),
        mon("卫士").guard.contains(GuardKind.Blade), mon("弓箭守卫").guard.contains(GuardKind.Archer),
        mon("狼").guardPrey == GuardPrey.ArcherOnly, mon("鸡").guardPrey == GuardPrey.Nobody, mon("骷髅").guardPrey == GuardPrey.All,
        mon("僵尸10").display == MonsterName("僵尸1"), catalog.displayName(MonsterName("僵尸10")) == MonsterName("僵尸1"),
        mon("白虎").lib == "mon23"
      )
    },
    test("怪物表（#1533、#1536、#1540）：列名不对、重复、空格子、超范围、不是整数、名单格子不是「是」、行为写法不对、放的小怪没有、攻下限大于上限、画法没有动作表都不要，错误一次列全") {
      val badCol = errs(mons(_.replace("\t出手间隔毫秒\t", "\t出手\t")))
      val cells = errs(mons(_ + monLine("鸡", "魔龙教主") + monLine("鸡", "测血", "血" -> "0") + monLine("鸡", "测出手", "出手间隔毫秒" -> "60001") +
        monLine("鸡", "测小数", "血" -> "1.5") + monLine("鸡", "测空", "经验" -> "") + monLine("鸡", "测诱惑", "不能诱惑" -> "对") +
        monLine("鸡", "测boss", "boss" -> "大王") + monLine("鸡", "测类别", "类别" -> "妖怪") + monLine("鸡", "测出招", "出招" -> "飞天") +
        monLine("鸡", "测本领", "本领" -> "复活 复活") + monLine("鸡", "测换", "换目标" -> "每0秒") + monLine("鸡", "测守卫", "守卫" -> "大刀") +
        monLine("鸡", "测放怪", "出招" -> "放怪 天兵") + monLine("鸡", "测攻", "攻下限" -> "1000")))
      val load = Tables.load(mons(t => editMon("鸡", "怪名" -> "母鸡")(t) + monLine("鹿", "测画法", "画法" -> "999")), catalog).left.getOrElse(Nil)
      assertTrue(
        badCol.exists(_.contains("列名要是")),
        cells.exists(_.contains("怪 魔龙教主 写了 2 行")),
        cells.exists(_.contains("「血」：0 超出允许范围")), cells.exists(_.contains("「出手间隔毫秒」：60001 超出允许范围")),
        cells.exists(_.contains("「血」：「1.5」不是整数")), cells.exists(_.contains("「经验」：「」不是整数")),
        cells.exists(_.contains("「不能诱惑」：只能写「是」或空着，现在是「对」")),
        cells.exists(_.contains("「boss」：只能写「是」或空着，现在是「大王」")),
        cells.exists(_.contains("「类别」：只能写空着、「不死」、「动物」，现在是「妖怪」")),
        cells.exists(_.contains("「出招」：只能写近战、")), cells.exists(_.contains("现在是「飞天」")),
        cells.exists(_.contains("「本领」：只能写空着或这几个")), cells.exists(_.contains("「换目标」：只能写每N秒、每次出手、不换，现在是「每0秒」")),
        cells.exists(_.contains("「守卫」：只能写空着、「刀卫」")),
        cells.exists(_.contains("测放怪 会放出「天兵」，表里没有这种怪")),
        cells.exists(_.contains("测攻 攻下限 1000 大于攻上限")),
        load.exists(_.contains("测画法 的画法 999、外观 161 在游戏数据里没有动作表")),
        load.exists(_.contains("spawns.tsv：怪物表 monsters.tsv 里没有怪「鸡」")), load.exists(_.contains("drops.tsv：怪物表 monsters.tsv 里没有怪「鸡」"))
      )
    },
    test("百分比四舍五入和迁移前的 floor(v × 倍数 + 0.5) 一样") {
      val vs = (0 to 2000).toList
      assertTrue(
        vs.forall(v => Percent.of(v, 180) == math.floor(v * 1.8 + 0.5).toInt),
        vs.forall(v => Percent.of(v, 150) == math.floor(v * 1.5 + 0.5).toInt),
        vs.forall(v => Percent.of(v, 100) == v),
        Percent.of(-3, 150) == math.floor(-3 * 1.5 + 0.5).toInt
      )
    },
    test("职业加成表：不认识的职业、超范围、重复、列名不对都不要") {
      def jobs(edit: String => String) = errs(good.updated(JobTable.File, edit(good(JobTable.File))))
      assertTrue(
        jobs(_ + "刺客\t120\t\t\t\n").exists(_.contains("不认识的职业「刺客」")),
        jobs(_ + "道士\t\t\t20\t\n").exists(_.contains("职业 道士 写了 2 行")),
        jobs(t => t.split("\n").filterNot(_.startsWith("道士\t")).mkString("\n") + "\n道士\t\t\t20\t\n").exists(_.contains("超出允许范围 100～10000")),
        jobs(_.replace("\t普攻间隔\t", "\t攻速档\t")).exists(_.contains("列名要是"))
      )
    },
    test("说明行、空行、Windows 换行不影响") {
      val crlf = good.view.mapValues(_.replace("\n", "\r\n") + "\n\n# 末尾说明\n").toMap
      assertTrue(Tables.decode(crlf).map(_.rates) == Right(Tables.builtin.rates))
    },
    test("全局倍率表：缺键、多键、重复键、不是数、超范围都整份不要，错误一次列全") {
      val missing = errs(rates(_.linesIterator.filterNot(_.startsWith("exp\t")).mkString("\n")))
      val unknown = errs(rates(_ + "expp\t3\n"))
      val dup     = errs(rates(_ + "tame\t30\n"))
      val notNum  = errs(setRate("tame", "二十"))
      val tooBig  = errs(setRate("tame", "5000"))
      val both    = errs(setRates("tame" -> "x", "exp" -> "0"))
      assertTrue(
        missing.exists(_.contains("缺键 exp")),
        unknown.exists(_.contains("不认识的键「expp」")),
        dup.exists(_.contains("键 tame 写了 2 行")),
        notNum.exists(_.contains("不是整数")),
        tooBig.exists(_.contains("超出允许范围")),
        both.size == 2,
        errs(setRate("randomScrollAnywhere", "2")).exists(_.contains("2 超出允许范围 0～1")),
        GlobalRates.keyNames.toSet == good(GlobalRates.File).linesIterator.filterNot(l => l.startsWith("#") || l.startsWith("键\t") || l.isBlank).map(_.takeWhile(_ != '\t')).toSet
      )
    },
    test("死亡掉落表（#1573、#1578）：地图 × 凶手，查的先后是 图+凶手 → 图+* → *+凶手 → 默认；内置表试炼房、带 FIGHT 的图（竞技场、虎卫堂等室内图，#1587）不掉，别的图 2%/1%（#1627）") {
      import mir.model.KillerKind
      import mir.core.MapId
      val head = "地图\t图名\t凶手\t包裹%\t身上%\n"
      def table(rows: String*) = Tables.decode(good.updated(DeathDropTable.File, head + rows.mkString("\n") + "\n")).map(_.deathDrops)
      val t = table("*\t\t*\t5\t2", "*\t\t人机\t1\t1", "D601 D602\t\t*\t10\t3", "D601\t\t玩家 怪\t20\t4").toOption.get
      val (d601, d602, bichi) = (MapId("D601"), MapId("D602"), MapId("0"))
      val b = Tables.builtin.deathDrops
      val rooms = mir.rules.TrialRules.rooms(catalog.data)
      assertTrue(
        t(d601, KillerKind.Person) == DeathDrop(2000, 400), t(d601, KillerKind.Monster) == DeathDrop(2000, 400),
        t(d601, KillerKind.Bot) == DeathDrop(1000, 300), t(d602, KillerKind.Person) == DeathDrop(1000, 300),
        t(bichi, KillerKind.Bot) == DeathDrop(100, 100), t(bichi, KillerKind.Guard) == DeathDrop(500, 200),
        rooms.size == 20, rooms.forall(r => KillerKind.values.forall(k => b(r, k) == DeathDrop(0, 0))),
        KillerKind.values.forall(k => b(MapId("0137"), k) == DeathDrop(0, 0) && b(bichi, k) == DeathDrop(200, 100)),
        catalog.data.maps.filter(_.has(mir.data.MapFlag.Fight)).forall(d => KillerKind.values.forall(k => b(d.id, k) == DeathDrop(0, 0)))
      )
    },
    test("死亡掉落表（#1573、#1578）：没有默认值、同一格写两次、不认识的凶手、* 夹着别的、图名对不上、超范围、三位小数、列名不对都整份不要") {
      val head = "地图\t图名\t凶手\t包裹%\t身上%\n"
      def bad(rows: String*) = Tables.load(good.updated(DeathDropTable.File, head + rows.mkString("\n") + "\n"), catalog).left.getOrElse(Nil)
      val dflt = "*\t\t*\t5\t2"
      assertTrue(
        bad("*\t\t人机\t5\t2").exists(_.contains("要有一行默认值")),
        bad(dflt, dflt).exists(_.contains("地图 * × 凶手 * 写了 2 次")),
        bad(dflt, "0\t\t玩家\t1\t1", "0 3\t\t怪 玩家\t1\t1").exists(_.contains("地图 0 × 凶手 玩家 写了 2 次")),
        bad(dflt, "*\t\t野兽\t5\t2").exists(_.contains("「野兽」要是 * 或 玩家、怪、守卫、人机、自己")),
        bad(dflt, "* 0\t\t*\t5\t2").exists(_.contains("* 要单独写")),
        bad(dflt, "0137\t竞技\t*\t0\t0").exists(_.contains("地图 0137 叫「竞技场」")),
        bad(dflt, "0137 3\t竞技场\t*\t0\t0").exists(_.contains("写了 1 个图名，地图有 2 张")),
        bad(dflt, "NOPE\t\t*\t0\t0").exists(_.contains("游戏数据里没有地图「NOPE」")),
        bad("*\t\t*\t101\t2").exists(e => e.contains("「包裹%」：101") && e.contains("超出允许范围")),
        bad("*\t\t*\t5\t2.125").exists(_.contains("最多写两位小数")),
        Tables.load(good.updated(DeathDropTable.File, good(DeathDropTable.File).replace("身上%", "穿戴%")), catalog).left.getOrElse(Nil).exists(_.contains("列名要是"))
      )
    },
    test("技能伤害比例表：列名不对、格子不是数、超范围、技能名不在游戏数据里都不要") {
      val badCol   = errs(spellVs(_.replace("\t动物\t", "\t野兽\t")))
      val notNum   = errs(spellVs(_ + "火球术\t\t一百五\n"))
      val negative = errs(spellVs(_ + "火球术\t\t-5\n"))
      val tooMany  = errs(spellVs(_ + "火球术\t1\t2\t3\t4\t备注\t多一格\n"))
      val typo     = Tables.load(spellVs(_ + "雷电数\t\t200\n"), catalog).left.getOrElse(Nil)
      assertTrue(
        badCol.exists(_.contains("列名要是")),
        notNum.exists(_.contains("不是整数")),
        negative.exists(_.contains("超出允许范围")),
        tooMany.exists(_.contains("有 7 格")),
        typo == List("spell-vs.tsv：技能表 magic.tsv 里没有技能「雷电数」")
      )
    },
    test("人机装备表（#1536，#1626 按套装）：和搬进表前 BotSquads.outfit 一样；卧龙山庄各档穿的和合并前 manor-outfits.tsv 一样；衣服按性别，手镯戒指左右一对") {
      import mir.model.{EquipSlot, Job, Sex}
      import mir.rules.BotSquads
      val o = Tables.builtin.botOutfits
      def worn(rank: String, j: Job, s: Sex) = BotSquads.outfit(BotSquads.rank(rank).get, j, s).view.mapValues(_.value).toMap
      // 合并前 manor-outfits.tsv 里庄主、星王长老的（护卫到长老逐件照抄 bot-outfits.tsv 同档，#1626 起直接引用那套）
      val king = Map(EquipSlot.Weapon -> "星王圣剑", EquipSlot.Dress -> "星王战甲(男)", EquipSlot.Helmet -> "星王战盔", EquipSlot.Necklace -> "星王项链(战)",
        EquipSlot.BraceletL -> "星王护腕(战)", EquipSlot.BraceletR -> "星王护腕(战)", EquipSlot.RingL -> "星王战戒", EquipSlot.RingR -> "麻痹戒指",
        EquipSlot.Belt -> "星王腰带(战)", EquipSlot.Boots -> "星王战靴")
      assertTrue(
        o.rows.size == 21,
        worn("试炼沃玛", Job.Warrior, Sex.Male) == Map(
          EquipSlot.Weapon -> "炼狱", EquipSlot.Dress -> "重盔甲(男)", EquipSlot.Helmet -> "骷髅头盔", EquipSlot.Necklace -> "幽灵项链",
          EquipSlot.BraceletL -> "幽灵手套", EquipSlot.BraceletR -> "幽灵手套", EquipSlot.RingL -> "龙之戒指", EquipSlot.RingR -> "龙之戒指"
        ),
        worn("试炼赤月", Job.Taoist, Sex.Female)(EquipSlot.Dress) == "天师长袍",
        worn("试炼雷霆", Job.Wizard, Sex.Male)(EquipSlot.Weapon) == "嗜魂法杖", // 雷霆档借赤月档的武器
        worn("试炼终极", Job.Taoist, Sex.Male).get(EquipSlot.Boots).contains("光芒道靴"),
        !worn("试炼祖玛", Job.Warrior, Sex.Male).contains(EquipSlot.Belt),
        List("护卫" -> "试炼祖玛", "将军" -> "试炼赤月", "护法" -> "试炼雷霆", "长老" -> "试炼终极").forall((m, t) =>
          Job.values.forall(j => Sex.values.forall(s => worn(m, j, s) == worn(t, j, s)))),
        worn("长老", Job.Warrior, Sex.Male)(EquipSlot.Helmet) == "圣龙盔",
        worn("庄主", Job.Warrior, Sex.Male) == king,
        worn("庄主", Job.Wizard, Sex.Female)(EquipSlot.Dress) == "星王魔衣(女)", worn("庄主", Job.Taoist, Sex.Male)(EquipSlot.Weapon) == "星王道剑",
        // #1731：法师庄主右手护身戒指，雇佣星王法师照旧两只星王魔戒
        worn("庄主", Job.Wizard, Sex.Male)(EquipSlot.RingL) == "星王魔戒", worn("庄主", Job.Wizard, Sex.Male)(EquipSlot.RingR) == "护身戒指",
        // #1735：道士庄主右手复活戒指
        worn("庄主", Job.Taoist, Sex.Male)(EquipSlot.RingL) == "星王道戒", worn("庄主", Job.Taoist, Sex.Male)(EquipSlot.RingR) == "复活戒指",
        worn("雇佣星王", Job.Wizard, Sex.Male)(EquipSlot.RingR) == "星王魔戒",
        BotSquads.supplies(BotSquads.rank("试炼沃玛").get, Job.Taoist).toList.map((n, k) => (n.value, k)) ==
          List("强效魔法药" -> 300, "护身符(大)" -> 600, "灰色药粉(大量)" -> 500, "黄色药粉(大量)" -> 500)
      )
    },
    test("人机装备表（#1536）：重复、不认识的职业和档位上限、物品写错、穿不到那个位置、男女装放反、档位高过上限都整份不要；档表引用的套装缺职业也不要") {
      def outfits(edit: String => String) = good.updated(BotOutfitTable.File, edit(good(BotOutfitTable.File)))
      val blank   = "\t" * 9
      val dup     = errs(outfits(_ + s"沃玛\t战士\t$blank\n"))
      val badJob  = errs(outfits(_ + s"沃玛\t刺客\t$blank\n"))
      val badCap  = errs(outfits(_ + s"新套\t战士\t赤血$blank\n"))
      val wrong   = Tables.load(outfits(_.replace("沃玛\t战士\t沃玛\t炼狱\t重盔甲(男)\t重盔甲(女)\t骷髅头盔\t", "沃玛\t战士\t沃玛\t屠龙刀\t重盔甲(女)\t重盔甲(男)\t龙之戒指\t")), catalog).left.getOrElse(Nil)
      val high    = Tables.load(outfits(_.replace("沃玛\t战士\t沃玛\t炼狱\t", "沃玛\t战士\t沃玛\t屠龙\t")), catalog).left.getOrElse(Nil)
      val gone    = Tables.load(outfits(_.split("\n", -1).filterNot(_.startsWith("终极\t道士\t")).mkString("\n")), catalog).left.getOrElse(Nil)
      assertTrue(
        dup.exists(_.contains("沃玛战士 写了 2 行")),
        badJob.exists(_.contains("不认识的职业「刺客」")),
        badCap.exists(_.contains("不认识的档位「赤血」")),
        wrong.exists(_.contains("物品表 items.tsv 里没有物品「屠龙刀」")),
        wrong.exists(_.contains("沃玛战士的「衣服(男)」「重盔甲(女)」 穿不到这个位置")),
        wrong.exists(_.contains("沃玛战士的「头盔」「龙之戒指」 穿不到这个位置")),
        high == List("bot-outfits.tsv：沃玛战士的「武器」「屠龙」 是赤月档，高过「档位上限」"),
        gone.toSet == Set("bot-ranks.tsv：长老的套装「终极」在 bot-outfits.tsv 里没有道士的", "bot-ranks.tsv：试炼终极的套装「终极」在 bot-outfits.tsv 里没有道士的",
          "bot-ranks.tsv：雇佣终极的套装「终极」在 bot-outfits.tsv 里没有道士的", "bot-ranks.tsv：终极强盗的套装「终极」在 bot-outfits.tsv 里没有道士的",
          "bot-ranks.tsv：赏金终极的套装「终极」在 bot-outfits.tsv 里没有道士的")
      )
    },
    test("人机档表（#1626）：名号重复、职业写错、走跑只写一个、掉率多于两位小数、超范围、经验掉率只写一格、补给没这包都整份不要；站点用了没等级的档、试炼对手写了等级或职业不能任挑、雇佣档写了经验也不要") {
      def ranks(edit: String => String) = good.updated(BotRankTable.File, edit(good(BotRankTable.File)))
      def row(k: String) = good(BotRankTable.File).split("\n").find(_.startsWith(k + "\t")).get
      val head = good(BotRankTable.File).split("\n").find(l => !l.startsWith("#") && l.trim.nonEmpty).get.split("\t", -1)
      // 按列名改格子（#1707 加了太阳水、风格两列，不按位置数）
      def setCell(k: String, col: String, v: String) = ranks(_.replace(row(k), row(k).split("\t", -1).updated(head.indexOf(col), v).mkString("\t")))
      val dup     = errs(ranks(_ + row("护卫") + "\n"))
      val badJob  = errs(setCell("护卫", "一组", "战士 刺客"))
      val gait    = errs(setCell("护卫", "跑一次毫秒", ""))
      val fine    = errs(setCell("护卫", "每件装备掉率%", "0.125"))
      val far     = errs(setCell("护卫", "放大倍数", "4"))
      val noLevel = Tables.load(setCell("护卫", "等级", ""), catalog).left.getOrElse(Nil)
      val leveled = Tables.load(setCell("试炼祖玛", "等级", "40"), catalog).left.getOrElse(Nil)
      val oneJob  = Tables.load(setCell("试炼祖玛", "一组", "法师"), catalog).left.getOrElse(Nil)
      val halfSpoil = errs(setCell("护卫", "经验", ""))
      val hireExp = Tables.load(ranks(_.replace(row("雇佣沃玛"),
        row("雇佣沃玛").split("\t", -1).updated(head.indexOf("经验"), "0").updated(head.indexOf("每件装备掉率%"), "0").mkString("\t"))), catalog).left.getOrElse(Nil)
      val noPack  = Tables.load(setCell("护卫", "补给", "没有的包"), catalog).left.getOrElse(Nil)
      assertTrue(
        dup.exists(_.contains("名号 护卫 写了 2 行")),
        badJob.exists(_.contains("不认识的职业「刺客」")),
        gait.exists(_.contains("要么都写、要么都空着")),
        fine.exists(_.contains("最多写两位小数")),
        far.exists(_.contains("「放大倍数」")),
        noLevel == List("bot-spots.tsv：名号「护卫」在 bot-ranks.tsv 里等级要写"),
        leveled == List("trial.tsv：祖玛档的对手「试炼祖玛」在 bot-ranks.tsv 里等级要空着（和挑战者同级）"),
        oneJob.contains("trial.tsv：祖玛档的对手「试炼祖玛」在 bot-ranks.tsv 的「一组」要写一个人「战士|法师|道士」（职业由玩家挑）"),
        halfSpoil.exists(_.contains("要么都写、要么都空着")),
        hireExp == List("bot-hire.tsv：雇佣兵的沃玛档「雇佣沃玛」在 bot-ranks.tsv 的「经验」「每件装备掉率%」要空着（有主人的死了谁也不给）"),
        noPack == List("bot-ranks.tsv：护卫的补给「没有的包」bot-supplies.tsv 里没有这一包")
      )
    },
    test("换人机档表后规则立刻读新值，换回来复原") {
      import mir.core.Exp
      import mir.rules.BotSquads
      val edited = good.updated(BotRankTable.File, good(BotRankTable.File).replace("护卫\t卧龙护卫【{职}】\t战士 法师 道士\t45\t1000000\t5\t", "护卫\t卧龙卫兵【{职}】\t战士 法师 道士\t30\t100000\t7.5\t"))
      def snapshot = BotSquads.rank("护卫").map(rk => (rk.nameOf(mir.model.Job.Taoist), rk.level, rk.exp, BotSquads.deathDrop(rk).wornPerTenThousand))
      val before = snapshot
      val during = Tuning.withTables(Tables.decode(edited).toOption.get)(snapshot)
      assertTrue(
        before == Some(("卧龙护卫【道】", Some(45), Exp(1_000_000), 500)),
        during == Some(("卧龙卫兵【道】", Some(30), Exp(100_000), 750)),
        snapshot == before
      )
    },
    test("审查补的校验（#1452）：01/全角/+1 不算整数、魔法盾重复等级、职业必须写全、档位只收装备、BOM、控制字符") {
      def edit(f: String)(g: String => String) = good.updated(f, g(good(f)))
      val shieldDup  = errs(edit(ShieldTable.File)(_ + "01\t99\t9999\n"))
      val fullWidth  = errs(setRate("exp", "１００"))
      val plus       = errs(setRate("exp", "+100"))
      val sci        = errs(edit(BlessOilTable.File)(_.replace("\n1\t2\t", "\n1\t2e0\t")))
      val noWarrior  = errs(edit(JobTable.File)(_.split("\n").filterNot(_.startsWith("战士\t")).mkString("\n")))
      val potion     = Tables.load(edit(GearTierTable.File)(_ + "金创药(小量)\t终极\n"), catalog).left.getOrElse(Nil)
      val bom        = Tables.decode(good.updated(GlobalRates.File, "\uFEFF" + good(GlobalRates.File)))
      val ctrl       = errs(setRate("exp", "10\u000c0"))
      assertTrue(
        shieldDup.exists(_.contains("「技能等级」是「01」")),
        fullWidth.exists(_.contains("不是整数")), plus.exists(_.contains("不是整数")), sci.exists(_.contains("不是数")),
        noWarrior.exists(_.contains("缺职业 战士")),
        potion.exists(_.contains("不是装备")),
        bom.map(_.rates) == Right(Tables.builtin.rates),
        ctrl.exists(_.contains("控制字符"))
      )
    },
    test("传送菜单不查 boss（#1536 用户定：不传 boss 层是编辑规矩，代码不查）：往菜单能到的图加 boss 照样换得上") {
      val rows = Tables.builtin.teleports.rows
      val pick = Tables.builtin.spawns.rows.find(s => rows.exists(_.map == s.map) && !Tables.builtin.monsters.bosses.contains(s.monster)).get
      assertTrue(Tables.load(mons(editMon(pick.monster.value, "boss" -> "是")), catalog).isRight)
    },
    test("传送菜单表：同组重名、没有的图、落点在图外、图名对不上都不要（#1532）") {
      def errs(row: String) = Tables.load(menu(_ + row), catalog).left.getOrElse(Nil)
      assertTrue(
        errs("城市\t比奇省\t0\t\t\t\t\n").exists(_.contains("分组「城市」里「比奇省」写了 2 行")),
        errs("城市\t乱写\tNOPE\t\t1\t1\t\n").exists(_.contains("地图「NOPE」游戏数据里没有")),
        errs("城市\t图外\t2\t\t7000\t1\t\n").exists(_.contains("在图 2 外")),
        errs("城市\t图名\t2\t盟重省\t1\t1\t\n").exists(_.contains("地图 2 叫「毒蛇山谷」")),
        errs("城市\t多列\t0\t\t1\t1\t是\t\n").exists(_.contains("有 8 格")), // 「有boss照列」列 #1536 删了
        // 内置菜单（12-01 从 game.json 导出，之后手改）：不数条数（#1552），只要解得开
        Tables.builtin.teleports.rows.nonEmpty
      )
    },
    test("地图表（#1544）：内置表的安全区、试炼出口、图鉴和搬表前代码里的一样（攻沙列 #1626 随玩法删了）；换表后规则立刻读新值") {
      val t      = Tables.builtin.maps
      val wholes = t.rows.filter(_.safe.contains(SafeArea.Whole)).map(_.map)
      val points = t.rows.collect { case r if r.safe.exists(_ != SafeArea.Whole) => r.map.value -> r.safe.get }.toMap
      val moved  = Tables.decode(mapsTsv(setMap("0137", "0137\t竞技场\t整张\t\t\t\t").andThen(setMap("3", "3\t盟重省\t\t330,330\t\t350,340\t")))).toOption.get
      assertTrue(
        t.rows.size == catalog.data.maps.size,
        wholes.size == 77, !wholes.contains(mir.core.MapId("0137")),
        points == Map(
          "0" -> SafeArea.Around(List(mir.core.Cell(330, 266), mir.core.Cell(289, 618), mir.core.Cell(650, 631))),
          "2" -> SafeArea.Around(List(mir.core.Cell(503, 483))), "3" -> SafeArea.Around(List(mir.core.Cell(330, 330))),
          "4" -> SafeArea.Around(List(mir.core.Cell(240, 200))), "5" -> SafeArea.Around(List(mir.core.Cell(141, 337))),
          "11" -> SafeArea.Around(List(mir.core.Cell(178, 326))), "6" -> SafeArea.Around(List(mir.core.Cell(124, 156)))
        ),
        t.trialExitMap == mir.core.MapId("3"), t.trialExitAt == mir.core.Cell(333, 340),
        !t.shelf("沃玛寺庙").contains(mir.core.MapId("1")), t.shelf("圣域") == List(mir.core.MapId("SY01")),
        Tuning.withTables(moved)(
          mir.rules.SafeZone.covers(mir.core.MapId("0137"), mir.core.Cell(5, 5)) && mir.rules.TrialRules.ExitAt == mir.core.Cell(350, 340)
        ),
        !mir.rules.SafeZone.covers(mir.core.MapId("0137"), mir.core.Cell(5, 5))
      )
    },
    test("地图表（#1544）：缺图、多写、重复、图名不对、坐标写错或在图外、试炼出口不是正好一张、图鉴栏目不认得或空了都不要") {
      def bad(edit: String => String) = Tables.load(mapsTsv(edit), catalog).left.getOrElse(Nil)
      val sy = "SY01\t圣域\t\t\t\t\t"
      assertTrue(
        bad(setMap("0137", "")).exists(_.contains("「0137 竞技场」没写")),
        bad(_ + "NOPE\t乱写\t\t\t\t\t\n").exists(_.contains("没有地图「NOPE」")),
        bad(_ + "0137\t竞技场\t\t\t\t\t\n").exists(_.contains("「0137」写了 2 行")),
        bad(setMap("0137", "0137\t竞技\t\t\t\t\t")).exists(_.contains("地图 0137 叫「竞技场」")),
        bad(setMap("2", "2\t毒蛇山谷\t503，483\t\t\t\t")).exists(_.contains("不是「X,Y」坐标")),
        bad(setMap("2", "2\t毒蛇山谷\t5030,483\t\t\t\t")).exists(_.contains("在图外")),
        bad(setMap("0137", "0137\t竞技场\t\t\t\t1,1\t")).exists(_.contains("试炼出口要正好一张图")),
        bad(setMap("0137", "0137\t竞技场\t\t\t\t\t乱写")).exists(_.contains("图鉴没有「乱写」这一栏")),
        bad(setMap("SY01", sy)).exists(_.contains("图鉴「圣域」这一栏一张图都没写"))
      )
    },
    test("每座城一个点（#1545，用户 12-02 定）：传送菜单的城市行、新角色出生、回城都落在地图表「城」那一点，也是安全区中心") {
      val t     = Tables.builtin
      val towns = t.maps.rows.flatMap(r => r.town.map(r.map.value -> _)).toMap
      val tele  = t.teleports.rows.filter(d => towns.contains(d.map.value))
      // 挪盟重的城：菜单落点、安全区跟着挪；改出生的城：出生、回城跟着换
      val moved = Tables.decode(mapsTsv(setMap("3", "3\t盟重省\t\t350,340\t\t355,345\t")
        .andThen(setMap("0", "0\t比奇省\t289,618 650,631\t330,266\t\t\t"))
        .andThen(setMap("11", "11\t白日门\t\t178,326\t是\t\t")))).toOption.get
      def bad(edit: String => String) = Tables.load(mapsTsv(edit), catalog).left.getOrElse(Nil)
      def badMenu(edit: String => String) = Tables.load(menu(edit), catalog).left.getOrElse(Nil)
      assertTrue(
        towns == Map("0" -> mir.core.Cell(330, 266), "3" -> mir.core.Cell(330, 330), "11" -> mir.core.Cell(178, 326),
          "4" -> mir.core.Cell(240, 200), "5" -> mir.core.Cell(141, 337), "6" -> mir.core.Cell(124, 156)),
        tele.map(_.name).toSet == Set("比奇省", "盟重省", "白日门", "封魔谷", "苍月岛", "魔龙城"),
        tele.forall(d => d.at == towns(d.map.value)),
        t.maps.homeMap == mir.core.MapId("0"), t.maps.homeAt == mir.core.Cell(330, 266),
        mir.world.CharacterData.start == mir.world.Place(mir.core.MapId("0"), mir.core.Cell(330, 266)),
        towns.forall((m, c) => mir.rules.SafeZone.covers(mir.core.MapId(m), c)),
        Tuning.withTables(moved)(
          moved.teleports.rows.find(_.name == "盟重省").map(_.at).contains(mir.core.Cell(350, 340)) &&
            mir.rules.SafeZone.covers(mir.core.MapId("3"), mir.core.Cell(360, 350)) && !mir.rules.SafeZone.covers(mir.core.MapId("3"), mir.core.Cell(320, 320)) &&
            mir.world.CharacterData.start == mir.world.Place(mir.core.MapId("11"), mir.core.Cell(178, 326))
        ),
        badMenu(_.replace("城市\t盟重省\t3\t盟重省\t\t", "城市\t盟重省\t3\t盟重省\t350\t340")).exists(_.contains("是城，落点就是地图表")),
        badMenu(_ + "沃玛\t无坐标\t1\t\t\t\t\n").exists(_.contains("「X」")),
        bad(setMap("0", "0\t比奇省\t289,618 650,631\t330,266\t\t\t")).exists(_.contains("「出生」要正好一张图，现在是 0 张")),
        bad(setMap("2", "2\t毒蛇山谷\t503,483\t\t是\t\t")).exists(_.contains("「出生」的图要写「城」")),
        bad(setMap("0137", "0137\t竞技场\t整张\t1,1\t\t\t")).exists(_.contains("不能写「城」")),
        bad(setMap("6", "6\t魔龙城\t\t124,156\t对\t\t魔龙")).exists(_.contains("要是「是」或空"))
      )
    },
    test("技能伤害比例表只收认它的技能，战士的攻击技能格要留空（#1452 审查）") {
      val fireWall = Tables.load(spellVs(_ + "火墙\t\t200\t\t\t\n"), catalog).left.getOrElse(Nil)
      val blank    = Tables.load(spellVs(_ + "雷电数\t\t\t\t\t\n"), catalog).left.getOrElse(Nil)
      val warrior  = errs(good.updated(JobTable.File, good(JobTable.File).replace("战士\t180\t\t720", "战士\t180\t120\t720")))
      assertTrue(
        fireWall.exists(_.contains("「火墙」不认这张表")),
        blank.exists(_.contains("没有技能「雷电数」")),
        warrior.exists(_.contains("战士没有攻击技能"))
      )
    },
    test("缺表、多出不认识的表都不要") {
      assertTrue(
        errs(good - SpellVsTable.File) == List("缺表 spell-vs.tsv"),
        errs(good.updated("rate.tsv", "")).exists(_.contains("不认识的表 rate.tsv"))
      )
    },
    test("换表后规则立刻读新值，换回来复原") {
      val before  = Rates.exp
      val doubled = Tables.decode(setRate("exp", (before * 2).toString)).toOption.get
      val during = Tuning.withTables(doubled)(Rates.exp)
      assertTrue(during == before * 2, Rates.exp == before)
    },
    test("换怪物表后 boss 名单、走路立刻读新值，换回来复原（#1536）") {
      val pig    = MonsterName("多钩猫")
      val woma   = MonsterName("沃玛教主")
      val edited = mons(t => editMon("多钩猫", "boss" -> "是")(editMon("沃玛教主", "走路间隔毫秒" -> "500")(t)))
      def snapshot = (catalog.monster(woma).get.walkSpeed, Rates.rankOf(pig), Rates.bosses(pig))
      val before = snapshot
      val during = Tuning.withTables(Tables.decode(edited).toOption.get)(snapshot)
      assertTrue(
        before == (333, MonsterRank.Common, false),
        during == (500, MonsterRank.Boss, true),
        snapshot == before
      )
    }
  )
