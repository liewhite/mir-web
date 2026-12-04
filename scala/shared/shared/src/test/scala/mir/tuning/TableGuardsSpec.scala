package mir.tuning

import mir.data.Catalog
import mir.testkit.TestFiles
import zio.test.*

/**
 * 配表收尾的校验（#1581）：几个键合起来才有意义的约束、必须全写的表、试炼房和带 FIGHT 的图的死亡掉落必须单写、新角色快捷栏不许同名两行。
 * 内置表都过；每一条约束各写一份坏表，整份不要、报错说清哪里不对。
 */
object TableGuardsSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  private val good = Builtin.files
  private def errs(files: Map[String, String]): List[String] = Tables.load(files, catalog).left.getOrElse(Nil)

  /** 把键值表 file 里这些键的值改掉 */
  private def setKeys(file: String, kv: (String, String)*): Map[String, String] =
    good.updated(file, good(file).split("\n", -1).map { line =>
      val c = line.split("\t", -1)
      kv.find(_._1 == c.head).fold(line)((_, v) => c.updated(1, v).mkString("\t"))
    }.mkString("\n"))

  /** 把 file 里以 prefix 开头的那一行换成 line（line 为空就删掉） */
  private def setLine(file: String, prefix: String, line: String): Map[String, String] =
    good.updated(file, good(file).split("\n", -1).toList.flatMap(l => if l.startsWith(prefix) then Option.when(line.nonEmpty)(line) else Some(l)).mkString("\n"))

  private def append(file: String, line: String): Map[String, String] = good.updated(file, good(file) + line + "\n")

  def spec = suite("配表收尾的校验（#1581）")(
    test("内置表都过") {
      assertTrue(errs(good).isEmpty)
    },
    test("宝宝间隔「底数 − 等级 × 每级」到技能最高等级（3 级）还要大于 0；治愈节拍底数要大于最多能减的") {
      val skel   = errs(setKeys(SkillParams.File, "skeletonWalkBaseMs" -> "750", "skeletonWalkPerLevelMs" -> "250"))
      val edge   = errs(setKeys(SkillParams.File, "skeletonWalkBaseMs" -> "751", "skeletonWalkPerLevelMs" -> "250"))
      val shinsu = errs(setKeys(SkillParams.File, "shinsuHitPerLevelMs" -> "600"))
      val cap    = errs(setKeys(SkillParams.File, "petWalkCapPerLevelMs" -> "500", "petHitCapBaseMs" -> "600"))
      val heal   = errs(setKeys(SkillParams.File, "healTickMaxCutMs" -> "600"))
      assertTrue(
        skel.exists(_.contains("skeletonWalkBaseMs − 3 级 × skeletonWalkPerLevelMs = 0 毫秒")),
        edge.isEmpty,
        shinsu.exists(_.contains("shinsuHitBaseMs")),
        cap.exists(_.contains("petWalkCapBaseMs")), cap.exists(_.contains("petHitCapBaseMs")),
        heal.exists(_.contains("healTickBaseMs（600）要大于 healTickMaxCutMs（600）"))
      )
    },
    test("每级攻防表：职业×属性×上下限必须全写，每一级下限 ≤ 上限（长远看下限也不能涨得比上限快）") {
      val missing = errs(setLine(LevelStats.File, "法师\t防御\t下限", ""))
      val at1     = errs(setLine(LevelStats.File, "战士\t攻击\t下限", "战士\t攻击\t下限\t5\t向下\t-1\t1\t9\t"))
      val faster  = errs(setLine(LevelStats.File, "道士\t魔防\t下限", "道士\t魔防\t下限\t3\t向下\t0\t1\t0\t"))
      // 1000 级以内还没交叉（下限 1000 级才 1、上限恒 2），但下限会涨、上限不涨
      val slope   = errs(good.updated(LevelStats.File, good(LevelStats.File).split("\n", -1).map {
        case l if l.startsWith("战士\t魔法\t下限") => "战士\t魔法\t下限\t1000\t向下\t0\t1\t0\t"
        case l if l.startsWith("战士\t魔法\t上限") => "战士\t魔法\t上限\t\t\t0\t1\t2\t"
        case l                                 => l
      }.mkString("\n")))
      assertTrue(
        missing.exists(_.contains("缺 法师防御下限")),
        at1.exists(_.contains("战士攻击：1 级下限 9 大于上限 1")),
        faster.exists(_.contains("道士魔防：")),
        slope.exists(_.contains("战士魔法：下限随等级涨、上限不涨"))
      )
    },
    test("极品属性表（#1656）每种属性一行、部位格只写「出」或空着、没有强度这一行；持久表每个部位一行") {
      val noRow    = errs(setLine(UpgradeStatTable.File, "幸运\t", ""))
      val badCell  = errs(setLine(UpgradeStatTable.File, "防御\t", "防御\t1\t10\t\t是\t\t\t\t\t\t\t\t\t"))
      val strength = errs(good.updated(UpgradeStatTable.File, good(UpgradeStatTable.File) + "强度\t1\t3\t\t出\t\t\t\t\t\t\t\t\t\n"))
      val badJob   = errs(setLine(UpgradeStatTable.File, "敏捷\t", "敏捷\t2\t3\t刺客\t出\t出\t出\t出\t出\t出\t出\t出\t出\t"))
      val noDura   = errs(setLine(UpgradeDuraTable.File, "戒指(22)\t", ""))
      val stats    = Tables.builtin.upgradeStats
      assertTrue(
        stats(UpgradeStat.Luck).price == 2, stats(UpgradeStat.Dc).price == 1,
        noRow.exists(_.contains("缺 幸运")),
        badCell.exists(_.contains("「是」要写「出」或空着")),
        strength.exists(_.contains("「属性」是「强度」")), // 强度不是极品属性（12-04 15:27）
        badJob.exists(_.contains("「职业」：「刺客」要写 战士、法师、道士 之一或空着")),
        stats(UpgradeStat.Hit).job.contains(mir.model.Job.Warrior), stats(UpgradeStat.Agility).job.isEmpty,
        noDura.exists(_.contains("缺 戒指(22)"))
      )
    },
    test("死亡掉落表：试炼房、带 FIGHT 的图（竞技场和整张安全区的店铺等，#1587）每类凶手都要单写到那张图") {
      val noArena = errs(setLine(DeathDropTable.File, "0137\t", ""))
      val partial = errs(setLine(DeathDropTable.File, "0137\t", "0137\t竞技场\t玩家 怪\t0\t0\t"))
      val all     = errs(setLine(DeathDropTable.File, "0137\t", "0137\t竞技场\t玩家 怪 守卫 人机 自己\t0\t0\t"))
      val noRooms = errs(setLine(DeathDropTable.File, "SL01 ", ""))
      val noShops = errs(setLine(DeathDropTable.File, "1001 ", ""))
      assertTrue(
        noArena.exists(_.contains("「竞技场」（0137）是试炼房或带 FIGHT 的图，要单写一行")),
        partial.exists(e => e.contains("（0137）") && e.contains("守卫、人机、自己")),
        all.isEmpty,
        noRooms.count(_.contains("是试炼房或带 FIGHT 的图")) == 20,
        noShops.count(_.contains("是试炼房或带 FIGHT 的图")) == 7 && noShops.exists(_.contains("「虎卫堂」（1002）")),
        noArena.size == 1
      )
    },
    test("新角色快捷栏不许同名物品写两行") {
      val dup = errs(append(StarterKitTable.File, "道士\t*\t快捷栏\t金创药(小量)\t2\t\t"))
      assertTrue(dup.exists(_.contains("道士男的快捷栏「金创药(小量)」写了 2 行")), dup.exists(_.contains("道士女的快捷栏")))
    }
  )
