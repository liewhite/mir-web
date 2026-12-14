package mir.world

import mir.core.*
import mir.data.*
import mir.model.*
import mir.rules.{BotTactics, Pk, Rng}
import mir.terrain.Terrain
import mir.testkit.TestFiles
import mir.tuning.{AttackSpell, BotMark, BotParams, BotPlay, Drill, BotRankTable, BotSupplyTable, Builtin, Tables, Tuning}
import zio.test.*

/**
 * 人机打法表一种风格一列（#1707）：表的读法和校验、每种风格 × 职业都不发呆（空场打木桩 T 秒内打出伤害）、看门狗、太阳水。
 * 标准风格搬表前后一举一动一样，是用固定种子把 63 个场面逐 250 毫秒的位置血蓝比对过的（#1707 评论），这里不另存对照值。
 */
object BotStyleSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog = Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)
  private val field = MapDef(MapId("T"), "T", "测试", Set.empty, 100, 100)
  private val good  = Builtin.files

  /** 在打法表「标准」右边加一列风格 name：cells 里的键写那个值，其余空着（照标准） */
  private def addStyle(files: Map[String, String], name: String, cells: (String, String)*): Map[String, String] =
    val m = cells.toMap
    files.updated(BotParams.File, files(BotParams.File).split("\n", -1).map { line =>
      val c = line.split("\t", -1)
      if line.startsWith("#") || line.trim.isEmpty then line
      else if c.head == "键" then (c.take(2) ++ Array(name) ++ c.drop(2)).mkString("\t")
      else (c.take(2) ++ Array(m.getOrElse(c.head, "")) ++ c.drop(2)).mkString("\t")
    }.mkString("\n"))

  /** 人机档表里 rank 那一行的 col 列改成 v */
  private def setRank(files: Map[String, String], rank: String, col: String, v: String): Map[String, String] =
    val lines = files(BotRankTable.File).split("\n", -1)
    val head  = lines.find(l => !l.startsWith("#") && l.trim.nonEmpty).get.split("\t", -1)
    val i     = head.indexOf(col)
    files.updated(BotRankTable.File, lines.map { l =>
      val c = l.split("\t", -1)
      if c.head == rank then c.updated(i, v).mkString("\t") else l
    }.mkString("\n"))

  /** 试炼房对手那包补给加 count 瓶太阳水（0 = 不加） */
  private def withSun(files: Map[String, String], count: Int): Map[String, String] =
    if count == 0 then files
    else files.updated(BotSupplyTable.File, files(BotSupplyTable.File).stripSuffix("\n") + s"\n试炼\t\t太阳水\t$count\t太阳水\n")

  private def load(files: Map[String, String]): Either[List[String], Tables] = Tables.load(files, catalog)
  private def tables(files: Map[String, String]): Tables = load(files).fold(e => throw new AssertionError(e.mkString("；")), identity)
  private def errs(files: Map[String, String]): List[String] = load(files).left.getOrElse(Nil)

  /** 测试用的几种风格：倒过来出招（攻击招写在「先做的事」里 = 必放）、只会辅助（靠兜底砍人）、只会一招 */
  private val styled: Map[String, String] =
    val a = addStyle(good, "倒序", "warriorMoves" -> "冲撞 砍 烈火", "wizardMoves" -> "冰咆哮 魔法盾", "taoistMoves" -> "火符 下毒 幽灵盾 神圣战甲 治愈 补召神兽 补召骷髅",
      "botThinkMs" -> "500", "stickPct" -> "50")
    // 只辅助：攻击招池只写人机不会（地狱雷光）、45 级还学不到（噬血 47 级）的招，靠兜底砍人
    val b = addStyle(a, "只辅助", "warriorMoves" -> "冲撞", "wizardMoves" -> "魔法盾", "taoistMoves" -> "治愈 神圣战甲 幽灵盾", "wizardSpells" -> "地狱雷光", "taoistSpells" -> "噬血")
    addStyle(b, "一招", "warriorMoves" -> "烈火", "wizardMoves" -> "冰咆哮", "taoistMoves" -> "下毒")

  private def world(seed: Long, map: MapDef = field): World =
    val w = World(catalog, map, Terrain.open(100, 100), Rng.seeded(seed), UidSource.counter(1_000_000), Millis(0))
    w.monsters.filter(_.master.isEmpty).foreach(w.remove)
    w

  private def dummy(w: World, at: Cell, name: String = "木桩", uids: Long = 4242): Player =
    val d = CharacterData.newbie(catalog, name, Job.Warrior, Sex.Male, UidSource.counter(uids))
    val p = w.player(w.join(d.copy(place = Place(w.mapId, at), level = 45))).get
    p.stats = p.stats.copy(maxHp = 100_000)
    p.hp = 100_000
    p.arrivedAt = Millis(-Pk.ArrivalGraceMs)
    p

  private def bots(w: World): Vector[Bot] = w.characters.collect { case b: Bot => b }

  private def run(w: World, ms: Long): Vector[Chronicle] = (0L until ms by 50L).toVector.flatMap { _ =>
    w.tick(w.now + 50)
    w.flush().chronicle
  }

  /** 跑 ms 毫秒：返回（p 掉血的次数，期间的世界日志）；木桩自己回血，只看结尾看不出挨没挨打 */
  private def watchHits(w: World, p: Player, ms: Long): (Int, Vector[Chronicle]) =
    (0L until ms by 50L).foldLeft((0, Vector.empty[Chronicle])) { case ((n, logs), _) =>
      val last = p.hp
      w.tick(w.now + 50)
      val got = w.flush().chronicle
      (if p.hp < last then n + 1 else n, logs ++ got)
    }

  /** 赤月档 job 人机（风格 style）守在离木桩 6 格处：跑 ms 毫秒，返回（木桩掉血的次数，期间的发呆日志） */
  private def bout(t: Tables, style: String, job: Job, ms: Long): (Int, Vector[Chronicle]) =
    val rank = "试炼赤月"
    val tt   = tables(setRank(t.files, rank, "风格", style))
    Tuning.withTables(tt) {
      val w = world(7)
      val p = dummy(w, Cell(50, 50))
      w.bots.muster(rank, Cell(56, 50), Watch(12, 15), Some(45), Some(List(job)))
      val (hits, logs) = watchHits(w, p, ms)
      (hits, logs.collect { case e: Chronicle.BotStalled => e })
    }

  /** 雇佣兵一场的结果：打中木桩几次、发呆几次、放过哪些技能、半月开过没有、开局带几只宝宝 */
  private final case class Hired(hits: Int, stalls: Int, casts: Set[Skill], wide: Boolean, fire: Boolean, pets: Int)

  /**
   * 雇佣兵护主打一场（#1711）：赤月档 job 人机（风格「雇佣兵」）跟着主人，木桩在主人 6 格外：
   * prey 是怪就放一只血很厚的怪、主人正打它；是人就放一个血很厚的玩家、刚打了主人（主人全体攻击模式）。跑 15 秒。
   * 放了哪些魔法看主人听到的、雇佣兵所在格的施法声音（Combat.cast 放成就响 Sounds.magic），蓄烈火听 Sounds.fireHitReady。
   */
  private def hireBout(job: Job, prey: BotMark, masterAt: Cell = Cell(50, 50), flank: List[Cell] = Nil, buddy: Boolean = false, pinned: Boolean = false): Hired =
    // 表里现成的雇佣兵档
    val rank = "雇佣赤月"
    Tuning.withTables(Tables.builtin) {
      val w      = world(9)
      val master = dummy(w, masterAt)
      master.attackMode = AttackMode.All
      // 木桩旁边另放的怪（血很厚）：半月砍得到的第二个敌人
      flank.foreach { c =>
        val m = w.spawner.spawnMonster(catalog.monster(MonsterName("半兽人")).get, None, c, 0).get
        m.hp = 1_000_000
      }
      val foe: Actor = prey match
        case BotMark.Beast =>
          val m = w.spawner.spawnMonster(catalog.monster(MonsterName("半兽人")).get, None, Cell(56, 50), 0).get
          m.hp = 1_000_000
          master.engaged = Some(Engaged(m.id, w.now))
          m
        case BotMark.Person =>
          val q = dummy(w, Cell(56, 50), "对手", 9_000_000)
          w.houses.note(master, q, 0)
          q
      val b = w.bots.enlist(rank, job, master, Some(45)).get
      b.arrivedAt = Millis(-Pk.ArrivalGraceMs)
      // 同一个主人的另一个雇佣兵战士：友军
      if buddy then w.bots.enlist(rank, Job.Warrior, master, Some(45)).get.arrivedAt = Millis(-Pk.ArrivalGraceMs)
      val pets  = w.roster.summoned(b).size
      val sound = Skill.values.map(s => Sounds.magic(s.id, Sounds.SpellPhase.Start) -> s).toMap
      (0L until 15_000L by 50L).foldLeft(Hired(0, 0, Set.empty, false, false, pets)) { (r, _) =>
        val last = foe.hp
        // 木桩守住血，只看有没有掉
        if foe.hp < 1000 then foe.hp = foe.maxHp
        // 主人一直锁着它、一直记着仇（不过 30 秒）
        if prey == BotMark.Beast then master.engaged = Some(Engaged(foe.id, w.now)) else w.houses.note(master, foe, 0)
        // pinned：野怪都一直忙着、不走不打，站位固定
        if pinned then w.monsters.filter(_.master.isEmpty).foreach(_.busyUntil = w.now + 1_000)
        w.tick(w.now + 50)
        val out    = w.flush()
        val heard  = out.messages.getOrElse(master.id, Vector.empty).collect { case mir.protocol.ServerMsg.Sound(id, Some(c)) if c == b.cell => id }
        val casted = heard.flatMap(sound.get)
        val stalls = out.chronicle.count { case e: Chronicle.BotStalled => true; case _ => false }
        Hired(r.hits + (if foe.hp < last then 1 else 0), r.stalls + stalls, r.casts ++ casted, r.wide || b.wideHitOn,
          r.fire || heard.contains(Sounds.fireHitReady), r.pets)
      }
    }

  def spec = suite("人机打法风格（#1707）")(
    test("宽表：别的风格空格子照标准，写了的按它；档表按「风格」取那一列，空着是标准") {
      val t = tables(setRank(styled, "试炼赤月", "风格", "倒序"))
      val s = t.botTactics
      Tuning.withTables(t) {
        val std = BotTactics.standard
        val rev = mir.rules.BotSquads.tactics("试炼赤月")
        assertTrue(
          // addStyle 每次加在标准右边
          s.names == Vector("标准", "一招", "只辅助", "倒序", "卧龙山庄", "雇佣兵", "试炼", "强盗", "赏金猎人", "挂机"),
          s("倒序").get(BotParams.botThinkMs) == 500, s("只辅助").get(BotParams.botThinkMs) == s.base(BotParams.botThinkMs),
          rev(BotParams.moves(Job.Warrior)) == Vector(Drill.Rush, Drill.Strike, Drill.FireSword).map(BotPlay.any), rev(BotParams.botThinkMs) == 500,
          rev(BotParams.stickPct) == 50, rev(BotParams.switchCooldownMs) == std(BotParams.switchCooldownMs),
          std(BotParams.moves(Job.Warrior)) == Vector(Drill.SunSword, Drill.FireSword, Drill.Strike, Drill.Rush).map(BotPlay.any),
          mir.rules.BotSquads.tactics("试炼祖玛")(BotParams.botThinkMs) == std(BotParams.botThinkMs)
        )
      }
    },
    test("换表校验：别的职业的招、风格列里超范围和约束不对、档表写了没有的风格、太阳水写成别的药，都整份不要") {
      val wrongJob  = errs(addStyle(good, "乱", "warriorMoves" -> "砍 冰咆哮"))
      val rush      = errs(addStyle(good, "乱", "rushMinDist" -> "5"))
      val range     = errs(addStyle(good, "乱", "skillLevel" -> "9"))
      val noStyle   = errs(setRank(good, "护卫", "风格", "没有的"))
      val firstCol  = errs(good.updated(BotParams.File, good(BotParams.File).replace("键\t标准", "键\t值")))
      assertTrue(
        wrongJob.exists(e => e.contains("「乱」") && e.contains("冰咆哮")),
        rush.contains("bot-tactics.tsv「乱」列：要 rushMinDist ≤ rushMaxDist（现在是 5、3）"),
        range.exists(e => e.contains("「乱」") && e.contains("超出允许范围")),
        noStyle.exists(e => e.contains("护卫") && e.contains("没有的")),
        firstCol.exists(_.contains("标准")),
        errs(styled) == Nil
      )
    },
    test("每种风格 × 职业：放在守点的一组里，空场打木桩 15 秒内都打出伤害、不报发呆（兜底：只会辅助也走上去砍）") {
      val t = tables(styled)
      val results = for
        style <- t.botTactics.names.toList
        job   <- Job.values.toList
      yield (style, job, bout(t, style, job, 15_000))
      val idle = results.filter((_, _, r) => r._1 <= 0 || r._2.nonEmpty).map((s, j, r) => s"$s$j 打中 ${r._1} 次 发呆 ${r._2.size}")
      assertTrue(results.size == 30, idle == Nil) // 标准、卧龙山庄、雇佣兵、试炼道士、强盗（#1722）、赏金猎人、挂机（#1834）、测试加的一招/只辅助/倒序 10 列 × 3 职业
    },
    test("出招带条件（#1711）：「招式@人/@怪」读得出；辅助招带条件、不认得的条件、两个 @ 整份不要；同一招对人对怪各写一次可以") {
      val both    = tables(addStyle(good, "双", "wizardMoves" -> "冰咆哮@人 冰咆哮@怪 雷电"))
      val support = errs(addStyle(good, "乱", "wizardMoves" -> "魔法盾@人"))
      val unknown = errs(addStyle(good, "乱", "wizardMoves" -> "雷电@狗"))
      val twoAt   = errs(addStyle(good, "乱", "wizardMoves" -> "雷电@怪@人"))
      val dup     = errs(addStyle(good, "乱", "wizardMoves" -> "雷电@怪 雷电@怪"))
      val merc    = Tables.builtin.botTactics("雇佣兵").get
      assertTrue(
        both.botTactics("双").get(BotParams.wizardMoves) ==
          Vector(BotPlay(AttackSpell.IceStorm, Some(BotMark.Person)), BotPlay(AttackSpell.IceStorm, Some(BotMark.Beast)), BotPlay.any(AttackSpell.Thunder)),
        merc(BotParams.wizardMoves) == Vector(BotPlay.any(Drill.MagicShield)),
        // #1867（用户 12-09 定）：打怪打人都按分挑，只有寒冰掌照旧只打人
        merc(BotParams.wizardSpells) == Vector(BotPlay.any(AttackSpell.Thunder), BotPlay.any(AttackSpell.HeavenFire),
          BotPlay(AttackSpell.FrostPalm, Some(BotMark.Person)), BotPlay.any(AttackSpell.FireWall), BotPlay.any(AttackSpell.IceStorm),
          BotPlay.any(AttackSpell.MeteorRain)),
        support.exists(e => e.contains("「乱」") && e.contains("辅助招")),
        unknown.exists(e => e.contains("「乱」") && e.contains("狗")),
        twoAt.exists(e => e.contains("「乱」") && e.contains("只能有一个")),
        dup.exists(e => e.contains("雷电@怪") && e.contains("不止一次"))
      )
    },
    test("雇佣兵风格（#1711）：三个职业护主打怪、打人各自出对的招，都打出伤害、不报发呆") {
      val results = for
        job  <- Job.values.toList
        prey <- List(BotMark.Beast, BotMark.Person)
      yield (job, prey, hireBout(job, prey))
      def of(job: Job, prey: BotMark) = results.collectFirst { case (`job`, `prey`, r) => r }.get
      val idle = results.filter((_, _, r) => r.hits <= 0 || r.stalls > 0).map((j, m, r) => s"$j 打${m.label} 打中 ${r.hits} 次 发呆 ${r.stalls}")
      val mage = (m: BotMark) => of(Job.Wizard, m).casts
      val war  = (m: BotMark) => of(Job.Warrior, m)
      val tao  = (m: BotMark) => of(Job.Taoist, m).casts
      assertTrue(
        idle == Nil,
        // 法师：开盾；打怪不止雷电（#1867 按分挑），寒冰掌只打人
        mage(BotMark.Beast)(Skill.MagicShield), mage(BotMark.Beast)(Skill.Thunder), (mage(BotMark.Beast) - Skill.MagicShield - Skill.Thunder).nonEmpty,
        !mage(BotMark.Beast)(Skill.FrostPalm),
        mage(BotMark.Person)(Skill.MagicShield), mage(BotMark.Person)(Skill.FrostPalm), // 打单个人很少挑冰咆哮（#1970 随机数走法变了后不再碰巧放出）
        // 战士：蓄烈火（不冲撞：列里没有）；只一个敌人不开半月（#1746）
        !war(BotMark.Beast).wide, !war(BotMark.Person).wide, war(BotMark.Beast).fire, war(BotMark.Person).fire,
        Tables.builtin.botTactics("雇佣兵").get(BotParams.warriorMoves) == Vector(Drill.SunSword, Drill.FireSword, Drill.Strike).map(BotPlay.any),
        // 道士：宝宝开局带满，下毒、火符；加防（#1852 起按占血上限打分：打怪那场的半兽人血被一直守住、每下都占它一大截血，
        // 加防排不上，只看打人那场——对手血上限十万，打他一下不到 1%，加防先上）
        tao(BotMark.Beast)(Skill.Poisoning), tao(BotMark.Beast)(Skill.SoulFireBall),
        tao(BotMark.Person)(Skill.HolyArmor), tao(BotMark.Person)(Skill.Poisoning), tao(BotMark.Person)(Skill.SoulFireBall),
        of(Job.Taoist, BotMark.Beast).pets == 2 * mir.rules.SpellRules.SummonsEach
      )
    },
    test("雇佣兵战士开半月看敌人数（#1746）：只有目标一个、身边是主人和另一个雇佣兵不开；目标两边各贴一只怪就开") {
      // 主人站在木桩左上方贴身，另一个雇佣兵也挤过来，雇佣兵身边都是友军
      val friends = hireBout(Job.Warrior, BotMark.Beast, masterAt = Cell(55, 49), buddy = true, pinned = true)
      // 木桩上下各一只怪、都站着不动：雇佣兵从左边贴上木桩，站哪格身边都至少再有一只
      val crowd   = hireBout(Job.Warrior, BotMark.Beast, flank = List(Cell(56, 49), Cell(56, 51)), pinned = true)
      assertTrue(friends.hits > 0, !friends.wide, crowd.hits > 0, crowd.wide)
    },
    test("看门狗：有目标、施法距离内一直放不出招，到 botStallMs 报一条人机发呆并走向目标") {
      Tuning.withTables(Tables.builtin) {
        val w = world(3)
        val p = dummy(w, Cell(50, 50))
        w.bots.muster("试炼赤月", Cell(56, 50), Watch(12, 15), Some(45), jobs = Some(List(Job.Wizard)))
        val b = bots(w).head
        run(w, 1_000)
        val stallMs = BotTactics.standard(BotParams.botStallMs)
        // 冷却卡死：一直在施法距离内等着放招
        b.spellUntil = w.now + 600_000
        val from = b.cell.chebyshev(p.cell)
        val logs = run(w, stallMs + 1_000).collect { case e: Chronicle.BotStalled => e }
        assertTrue(
          logs.size == 1, logs.head.rank == "试炼赤月", logs.head.why.contains("等着放招"),
          b.cell.chebyshev(p.cell) < from
        )
      }
    },
    test("人机喝不喝只看带没带（用户 12-07）：不许用药的图上，配了太阳水的人机照样带、照样喝；真人在那儿喝被拒") {
      val noDrug = MapDef(MapId("ND"), "ND", "禁药", Set(MapFlag.NoDrug), 100, 100)
      def sun(b: Player) = b.bag.iterator.flatten.filter(_.name == ItemName("太阳水")).map(_.count).sum
      Tuning.withTables(tables(withSun(good, 10))) {
        val w = world(5, noDrug)
        val p = dummy(w, Cell(5, 5))
        w.bots.muster("试炼赤月", Cell(56, 50), Watch(12, 15), Some(45), jobs = Some(List(Job.Warrior)))
        val b = bots(w).head
        val carried = sun(b)
        b.hp = b.maxHp / 10
        run(w, 2_000)
        val it = w.newItem(ItemName("太阳水")).get
        p.bag(0) = Some(it)
        val refused = PlayerOps.useItem(w, p, it.uid)
        assertTrue(carried == 10, sun(b) == 9, refused.isLeft)
      }
    },
    test("喝药一条条看：急救药门槛到了没带就跳过，接着看下一条（太阳水）") {
      // 急救药门槛 80%、没带；太阳水门槛 50%：血 70% 不喝，血 40% 喝太阳水
      val files = setRank(addStyle(good, "急", "urgentHpPct" -> "80", "sunHpPct" -> "50"), "试炼赤月", "风格", "急")
      val t     = tables(withSun(files, 10))
      def sun(b: Player) = b.bag.iterator.flatten.filter(_.name == ItemName("太阳水")).map(_.count).sum
      Tuning.withTables(t) {
        val w = world(5)
        dummy(w, Cell(5, 5))
        w.bots.muster("试炼赤月", Cell(56, 50), Watch(12, 15), Some(45), jobs = Some(List(Job.Warrior)))
        val b = bots(w).head
        b.hp = b.maxHp * 7 / 10
        run(w, 2_000)
        val at70 = sun(b)
        b.hp = b.maxHp * 4 / 10
        run(w, 2_000)
        assertTrue(at70 == 10, sun(b) == 9)
      }
    },
    test("太阳水：补给表配了就带、血低于门槛就喝；没配不带") {
      def bag(b: Bot) = b.bag.iterator.flatten.filter(_.name == ItemName("太阳水")).map(_.count).sum
      def setup(count: Int): (World, Bot) =
        val t = tables(withSun(good, count))
        Tuning.withTables(t) {
          val w = world(5)
          dummy(w, Cell(5, 5)) // 图上有人才动（离得远，不当目标）
          w.bots.muster("试炼赤月", Cell(56, 50), Watch(12, 15), Some(45), jobs = Some(List(Job.Warrior)))
          (w, bots(w).head)
        }
      val (w1, with1) = setup(10)
      val (_, without) = setup(0)
      val before = bag(with1)
      Tuning.withTables(tables(withSun(good, 10))) {
        with1.hp = with1.maxHp / 10
        run(w1, 2_000) // 刷出后先过喝药间隔（botPotionGapMs）
      }
      assertTrue(before == 10, bag(with1) == 9, bag(without) == 0)
    },
    test("换表后在场人机照旧认自己带的药（#1747）：补给表拿掉太阳水、或这档改了名，刷出时带的太阳水照样喝") {
      def bag(b: Bot) = b.bag.iterator.flatten.filter(_.name == ItemName("太阳水")).map(_.count).sum
      // 档改名：试炼赤月 → 试炼赤月二（试炼表跟着引用新名字）
      def lead(file: String) = good(file).split("\n", -1).map(l => if l.startsWith("试炼赤月\t") then "试炼赤月二" + l.drop("试炼赤月".length) else l).mkString("\n")
      val renamed = tables(good.updated(BotRankTable.File, lead(BotRankTable.File)).updated(mir.tuning.BotDropTable.File, lead(mir.tuning.BotDropTable.File))
        .updated(mir.tuning.TrialTable.File, good(mir.tuning.TrialTable.File).replace("\t试炼赤月\t", "\t试炼赤月二\t")))
      def drinks(after: Tables): (Int, Int) =
        val (w, b) = Tuning.withTables(tables(withSun(good, 10))) {
          val w = world(5)
          dummy(w, Cell(5, 5))
          w.bots.muster("试炼赤月", Cell(56, 50), Watch(12, 15), Some(45), jobs = Some(List(Job.Warrior)))
          (w, bots(w).head)
        }
        val before = bag(b)
        Tuning.withTables(after) {
          w.retune()
          b.hp = b.maxHp / 10
          run(w, 2_000)
        }
        (before, bag(b))
      assertTrue(drinks(tables(good)) == (10, 9), drinks(renamed) == (10, 9))
    }
  )
