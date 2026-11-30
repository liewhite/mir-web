package mir.tuning

import mir.data.Catalog
import mir.core.MonsterName
import mir.model.{MonsterRank, PetBreed}
import mir.rules.{Rates, Respawn, SpellRules}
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
  private def setRates(kv: (String, String)*) =
    rates(_.split("\n", -1).map { line =>
      val cells = line.split("\t", -1)
      kv.find((k, _) => cells.head == k).fold(line)((k, v) => (Array(k, v) ++ cells.drop(2)).mkString("\t"))
    }.mkString("\n"))
  private def setRate(k: String, v: String) = setRates(k -> v)
  private def spellVs(edit: String => String) = good.updated(SpellVsTable.File, edit(good(SpellVsTable.File)))
  private def ranks(edit: String => String)   = good.updated(MonsterRanks.File, edit(good(MonsterRanks.File)))
  private def tiers(edit: String => String)   = good.updated(TierTable.File, edit(good(TierTable.File)))
  /** 把档位规则表里某档那一行换成这些格子（不管表里现在是多少） */
  private def setTier(label: String, cells: String*) =
    tiers(_.split("\n", -1).map(l => if l.startsWith(s"$label\t") then (label +: cells).mkString("\t") else l).mkString("\n"))

  def spec = suite("数值表（#1452）")(
    test("内置表解得开、和游戏数据对得上") {
      assertTrue(Tables.decode(good).isRight, Tables.check(Tables.builtin, catalog).isEmpty, Tables.load(good, catalog).isRight)
    },
    // 迁移时确认和原来的代码常量一样（行为零变化）；以后改表里的数，这里跟着改，算一次确认
    test("全局倍率是表里写的那些") {
      assertTrue(
        Tables.builtin.rates == GlobalRates(
          exp = 100, drop = 20, skillTrain = 100, tame = 5, maxDropsPerKill = 10, lootWardMs = 60_000L, petCatchUpMs = 300, highEquipLevel = 20,
          tamedMax = 6, summonsEach = 2, tameMaxHp = 2000, whiteTigerLevel = 48
        )
      )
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
        pets(_ + "骷髅\t35\t100\t1.8\t100\t1.8\t100\t1.8\t\n").exists(_.contains("宝宝 骷髅 写了 2 行")),
        pets(_ + "猫\t35\t100\t1.8\t100\t1.8\t100\t1.8\t\n").exists(_.contains("不认识的宝宝「猫」")),
        pets(t => drop("骷髅\t")(t) + "\n骷髅\t35\t100\t1.85\t5\t1.8\t100\t\t\n").count(e => e.contains("一位小数") || e.contains("超出") || e.contains("不是数")) == 3,
        pets(_.replace("\t血底数%\t", "\t血底数\t")).exists(_.contains("列名要是")),
        shield(drop("3\t")).exists(_.contains("缺技能等级 3")),
        shield(_ + "1\t50\t400\t\n").exists(_.contains("技能等级 1 写了 2 行")),
        shield(_ + "4\t80\t1000\t\n").exists(_.contains("要是 0～3")),
        shield(t => drop("2\t")(t) + "\n2\t150\t0\t\n").count(_.contains("超出允许范围")) == 2
      )
    },
    test("技能伤害比例：雷电术、疾光电影打不死 150%，地狱雷光不死 100%、其余 10%，没写的 100%") {
      val t = Tables.builtin.spellVs
      assertTrue(
        t.pct == Map(
          "雷电术"   -> Map(Versus.Undead -> 150),
          "疾光电影" -> Map(Versus.Undead -> 150),
          "地狱雷光" -> Map(Versus.Common -> 10, Versus.Undead -> 100, Versus.Animal -> 10, Versus.Human -> 10)
        ),
        t.percent("火球术", Versus.Undead) == 100,
        t.specials("地狱雷光") == List(Versus.Common -> 10, Versus.Animal -> 10, Versus.Human -> 10)
      )
    },
    test("职业加成：战士攻防魔防 180%、白送 3 档攻速，法师攻击技能 150%，道士不加成") {
      import mir.model.Job
      val t = Tables.builtin.jobs
      assertTrue(
        t(Job.Warrior) == JobBonus(bodyPct = 180, spellPct = 100, hitSpeed = 3),
        t(Job.Wizard) == JobBonus(bodyPct = 100, spellPct = 150, hitSpeed = 0),
        t(Job.Taoist) == JobBonus.Plain
      )
    },
    test("怪物档位名单：和迁移前的 Rates.bosses（25 个）、Respawn.elites（15 个）一样，没写的是普通") {
      val t = Tables.builtin.ranks
      def names(s: String) = s.split(" ").map(MonsterName(_)).toSet
      val bosses = names(
        "沃玛教主 祖玛教主 千年树妖 石墓尸王 牛魔王 赤月恶魔 双头金刚 双头血魔 黄泉教主 虹魔教主 " +
          "暗之沃玛教主 暗之牛魔王 暗之双头金刚 暗之双头血魔 暗之黄泉教主 暗之虹魔教主 魔龙教主 暗之魔龙教主 暗之赤月恶魔 " +
          "圣域血魔 圣域金刚 圣域修罗 圣域教主 圣域魔魂 圣域牛魔王"
      )
      val elites = names(
        "白野猪 邪恶毒蛇 邪恶钳虫 触龙神 骷髅精灵 暗之骷髅精灵 沃玛战将 虹魔猪卫 虹魔猪卫0 尸王 楔蛾 半兽统领 魔龙巨蛾 魔龙力士 魔龙战将"
      )
      assertTrue(
        bosses.size == 25, elites.size == 15,
        t.named(MonsterRank.Boss) == bosses, t.named(MonsterRank.Elite) == elites, t.ranks.size == 40,
        t(MonsterName("沃玛教主1")) == MonsterRank.Common, // 带数字后缀的变体不跟着本名（和迁移前一样）
        t(MonsterName("虎卫")) == MonsterRank.Common
      )
    },
    test("怪物档位规则：boss 刷新 30 分钟（定爆率时 120）、走路 333 毫秒、高级装备保底 10%；精英刷新 30 分钟；普通照原版") {
      val t = Tables.builtin.tiers
      assertTrue(
        t(MonsterRank.Boss) == TierRule(Some(30), Some(120), Some(333), Some(0.1)),
        t(MonsterRank.Elite) == TierRule(Some(30), None, None, None),
        t(MonsterRank.Common) == TierRule.Plain,
        TierRule.Plain.dropScale(360) == 1.0, TierRule.Plain.respawnMinutes(360) == 360, TierRule.Plain.walkMs(800) == 800
      )
    },
    test("怪物档位表：不认识的档位、重复、缺档、超范围、怪名写错都不要，错误一次列全") {
      val badRank  = errs(ranks(_ + "虎卫\t大王\t\n"))
      val dupName  = errs(ranks(_ + "沃玛教主\t精英\t\n"))
      val typo     = Tables.load(ranks(_ + "沃玛教猪\tboss\t\n"), catalog).left.getOrElse(Nil)
      val noRow    = errs(tiers(_.split("\n").filterNot(_.startsWith("普通\t")).mkString("\n")))
      val dupTier  = errs(tiers(_ + "boss\t60\t\t\t\t\n"))
      val range    = errs(setTier("boss", "0", "120", "20", "150", ""))
      val notNum   = errs(setTier("精英", "半小时", "", "", "", ""))
      val badCol   = errs(tiers(_.replace("\t高级装备保底%\t", "\t保底\t")))
      assertTrue(
        badRank.exists(_.contains("不认识的档位「大王」")),
        dupName.exists(_.contains("怪 沃玛教主 写了 2 行")),
        typo == List("monster-ranks.tsv：游戏数据里没有怪「沃玛教猪」"),
        noRow.exists(_.contains("缺档位 普通")),
        dupTier.exists(_.contains("档位 boss 写了 2 行")),
        range.count(_.contains("超出允许范围")) == 3, // 刷新 0、走路 20、保底 150
        notNum.exists(_.contains("不是整数")),
        badCol.exists(_.contains("列名要是"))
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
        jobs(t => t.split("\n").filterNot(_.startsWith("道士\t")).mkString("\n") + "\n道士\t\t\t20\t\n").exists(_.contains("超出允许范围 0～15")),
        jobs(_.replace("\t攻速档\t", "\t攻速\t")).exists(_.contains("列名要是"))
      )
    },
    test("说明行、空行、Windows 换行不影响") {
      val crlf = good.view.mapValues(_.replace("\n", "\r\n") + "\n\n# 末尾说明\n").toMap
      assertTrue(Tables.decode(crlf).map(_.rates) == Right(Tables.builtin.rates))
    },
    test("全局倍率表：缺键、多键、重复键、不是数、超范围都整份不要，错误一次列全") {
      val missing = errs(rates(_.linesIterator.filterNot(_.startsWith("exp\t")).mkString("\n")))
      val unknown = errs(rates(_ + "expp\t3\n"))
      val dup     = errs(rates(_ + "drop\t30\n"))
      val notNum  = errs(setRate("drop", "二十"))
      val tooBig  = errs(setRate("drop", "5000"))
      val both    = errs(setRates("drop" -> "x", "tame" -> "0"))
      assertTrue(
        missing.exists(_.contains("缺键 exp")),
        unknown.exists(_.contains("不认识的键「expp」")),
        dup.exists(_.contains("键 drop 写了 2 行")),
        notNum.exists(_.contains("不是整数")),
        tooBig.exists(_.contains("超出允许范围")),
        both.size == 2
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
        typo == List("spell-vs.tsv：游戏数据里没有技能「雷电数」")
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
      Tuning.install(doubled)
      val during = Rates.exp
      Tuning.install(Tables.builtin)
      assertTrue(during == before * 2, Rates.exp == before)
    },
    test("换档位表后刷新、爆率系数、走路、名单立刻读新值，换回来复原") {
      val zuma  = MonsterName("祖玛教主")
      val pig   = MonsterName("白野猪")
      val edited = setTier("boss", "60", "120", "500", "20", "")
      val moved  = edited.updated(MonsterRanks.File, edited(MonsterRanks.File).replace("白野猪\t精英", "白野猪\tboss"))
      def snapshot = (Respawn.minutes(zuma, 180), Respawn.dropScale(zuma, 180), Rates.walkMs(MonsterName("沃玛教主"), 800), Rates.rankOf(pig), Rates.bosses(pig))
      val before = snapshot
      Tuning.install(Tables.decode(moved).toOption.get)
      val during = snapshot
      Tuning.install(Tables.builtin)
      assertTrue(
        before == (30, 0.25, 333, MonsterRank.Elite, false),
        during == (60, 0.5, 500, MonsterRank.Boss, true),
        snapshot == before
      )
    }
  )
