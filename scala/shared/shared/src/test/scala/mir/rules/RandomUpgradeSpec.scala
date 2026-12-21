package mir.rules

import mir.core.*
import mir.data.*
import mir.model.*
import mir.testkit.TestFiles
import mir.tuning.{Builtin, EconomyParams, Tables, Tuning, UpgradePart, UpgradeStat}
import zio.json.*
import zio.test.*

object RandomUpgradeSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  private def item(n: String) = catalog.item(ItemName(n)).get
  /** 不是场所的图（用「普通」列） */
  private val Town = MapId("0")

  def spec = suite("极品（#1191、#1656）")(
    test("附加属性叠在物品表那项上：防御魔防攻魔道加上限，其余直接相加") {
      val sword = item("铁剑")
      val armor = item("重盔甲(男)")
      val w     = ItemEffects.of(sword, Some(ItemBonus(dc = 2, hit = 1, attackSpeed = -1, strength = 3)))
      val a     = ItemEffects.of(armor, Some(ItemBonus(ac = 2, mac = 1)))
      val base  = ItemEffects.of(sword)
      assertTrue(
        w.dc == Span(sword.effects.dc.lo, sword.effects.dc.hi + 2),
        w.hit == base.hit + 1,
        w.attackSpeed == base.attackSpeed - 1,
        a.ac == Span(armor.effects.ac.lo, armor.effects.ac.hi + 2),
        a.mac == Span(armor.effects.mac.lo, armor.effects.mac.hi + 1),
        ItemEffects.of(sword, None) == base
      )
    },
    test("#1656 总点数照 upgrade-points.tsv：约 20% 出极品、+5 及以上约 0.2%，点数全花在属性上（名字里的 N 就是掷出的点数）") {
      given Rng = Rng.seeded(1656)
      val n     = 400_000
      val armor = item("重盔甲(男)")
      val pts   = (1 to n).map(_ => RandomUpgrade.rollPoints(Town))
      val share = (p: Int => Boolean) => pts.count(p).toDouble / n
      // 衣服能出的属性里有价格 1 的，点数总能花光
      val spent = (1 to 10).forall(k => (1 to 300).forall(_ => RandomUpgrade.points(RandomUpgrade.spread(k, RandomUpgrade.eligible(armor, UpgradePart.Dress))) == k))
      val drops = (1 to 100_000).map(i => RandomUpgrade.monsterDrop(ItemInstance.fresh(ItemUid(i.toLong), armor), armor, Town))
      val rate  = drops.count(_.special).toDouble / drops.size
      assertTrue(
        share(_ >= 1) > 0.195 && share(_ >= 1) < 0.205,
        share(_ == 1) > 0.137 && share(_ == 1) < 0.143,
        share(_ == 2) > 0.038 && share(_ == 2) < 0.042,
        share(_ >= 5) > 0.0014 && share(_ >= 5) < 0.0027,
        pts.max <= 10,
        spent,
        rate > 0.195 && rate < 0.205,
        drops.forall(i => i.dura == i.duraMax && i.duraMax >= armor.dura),
        drops.exists(_.duraMax > armor.dura)
      )
    },
    test("#2216 烧钱图（manor.tsv 的场所）里按 upgrade-points.tsv「烧钱图」列掷：约 40% 出极品，11～15 点合计约 0.05%，最多 15 点；别的图照「普通」列") {
      given Rng = Rng.seeded(2216)
      val n     = 400_000
      val burn  = mir.rules.ManorRules.venues.find(_.toll.isDefined).get.map
      val pts   = (1 to n).map(_ => RandomUpgrade.rollPoints(burn))
      val share = (p: Int => Boolean) => pts.count(p).toDouble / n
      assertTrue(
        share(_ >= 1) > 0.395 && share(_ >= 1) < 0.406,
        share(_ == 1) > 0.276 && share(_ == 1) < 0.284,
        share(_ >= 11) > 0.0004 && share(_ >= 11) < 0.0006,
        pts.max == 15
      )
    },
    test("#1656 职业属性只出本职业的：战士装只出攻击（和准确）、法师装只出魔法、道士装只出道术，谁都算的看本身加什么、都不加的三项都能出；不出强度，攻速只加不减") {
      given Rng = Rng.seeded(42)
      def got(name: String): Set[UpgradeStat] =
        val d    = item(name)
        val part = UpgradePart.ofMode(d.mode).get
        (1 to 2000).map(_ => RandomUpgrade.spread(6, RandomUpgrade.eligible(d, part))).flatMap { b =>
          UpgradeStat.values.filter(s => s match
            case UpgradeStat.Dc => b.dc > 0
            case UpgradeStat.Mc => b.mc > 0
            case UpgradeStat.Sc => b.sc > 0
            case UpgradeStat.Speed => b.attackSpeed > 0
            case UpgradeStat.Luck => b.luck > 0
            case UpgradeStat.Hit => b.hit > 0
            case _ => false)
        }.toSet
      val job = Set(UpgradeStat.Dc, UpgradeStat.Mc, UpgradeStat.Sc)
      val swords = (1 to 2000).map(_ => RandomUpgrade.spread(10, RandomUpgrade.eligible(item("铁剑"), UpgradePart.Weapon)))
      val speeds = swords.map(_.attackSpeed)
      assertTrue(
        (got("骑士手镯") & job) == Set(UpgradeStat.Dc),       // 要求攻击：战士
        (got("魔杖") & job) == Set(UpgradeStat.Mc),           // 只加魔法：法师
        (got("白色虎齿项链") & job) == Set(UpgradeStat.Sc),   // 要求道术：道士
        (got("死神手套") & job) == Set(UpgradeStat.Dc),       // 只加攻击：战士
        (got("凤天魔甲") & job) == job,                       // 三项都加：谁都算
        (got("重盔甲(男)") & job) == job,                     // 三项都不加：三项都能出
        // 准确算战士的职业属性（用户 12-04 15:26 定）：法师道士装不出，战士装和谁都算的出
        got("骑士手镯")(UpgradeStat.Hit), !got("魔杖")(UpgradeStat.Hit), !got("白色虎齿项链")(UpgradeStat.Hit), got("重盔甲(男)")(UpgradeStat.Hit),
        got("重盔甲(男)")(UpgradeStat.Luck), got("重盔甲(男)")(UpgradeStat.Speed),
        speeds.forall(_ >= 0), speeds.exists(_ > 0),
        swords.forall(_.strength == 0) // 极品不出强度（用户 12-04 15:27 定）
      )
    },
    test("#2218 谁都能穿的装备先定一个职业：一件里攻击/准确、魔法、道术只出一个职业的，三个职业约各三分之一；economy.tsv 写「混出」照 #1656 会混") {
      given Rng = Rng.seeded(2218)
      def jobsIn(b: ItemBonus): Set[Job] =
        Set(Job.Warrior -> (b.dc + b.hit), Job.Wizard -> b.mc, Job.Taoist -> b.sc).collect { case (j, n) if n > 0 => j }
      def roll(name: String): Seq[Set[Job]] =
        val d = item(name)
        (1 to 3000).map(_ => jobsIn(RandomUpgrade.spread(8, RandomUpgrade.eligible(d, UpgradePart.ofMode(d.mode).get))))
      val shared = List("道士头盔", "金戒指", "降妖除魔戒指", "魔法手镯", "重盔甲(男)")
      val rolled = shared.map(n => n -> roll(n)).toMap
      def share(js: Seq[Set[Job]], j: Job): Double = js.count(_ == Set(j)).toDouble / js.count(_.nonEmpty)
      val files  = Builtin.files
      val mixed = Tables.decode(files.updated(EconomyParams.File, files(EconomyParams.File).replace("upgradeSharedGearJobs\t先定一个", "upgradeSharedGearJobs\t混出")))
        .fold(e => throw new AssertionError(e.mkString("；")), identity)
      val mixedRolls = Tuning.withTables(mixed)(roll("金戒指"))
      assertTrue(
        rolled.values.forall(_.forall(_.size <= 1)),
        rolled.values.forall(js => Job.values.forall(j => share(js, j) > 0.28 && share(js, j) < 0.39)),
        roll("骑士手镯").forall(_.subsetOf(Set(Job.Warrior))), // 只算战士的照旧
        mixedRolls.exists(_.size > 1)
      )
    },
    test("#1656 剩下的点数付不起就停：3 点只能出幸运（1 点花 2）时加 1 点幸运、剩 1 点作废") {
      given Rng = Rng.seeded(7)
      assertTrue(
        RandomUpgrade.spread(3, List(UpgradeStat.Luck)) == ItemBonus(luck = 1),
        RandomUpgrade.spread(1, List(UpgradeStat.Luck)).isEmpty,
        RandomUpgrade.points(RandomUpgrade.spread(4, List(UpgradeStat.Luck, UpgradeStat.Ac))) == 4
      )
    },
    test("强度让武器少磨：强度 0 每刀 1/3，越高越少，6 起不磨") {
      val cs = (0 to 6).map(Durability.weaponWearChance)
      assertTrue(
        math.abs(cs(0) - 1.0 / 3) < 1e-9,
        cs.sliding(2).forall(p => p(1) < p(0) || p(1) == 0),
        cs(6) == 0.0
      )
    },
    test("存档：旧物品没有 bonus 照常读，带 bonus 的存取一致，普通物品不写这个字段") {
      val old   = """{"uid":1,"name":"铁剑","dura":9000,"duraMax":9000}""".fromJson[ItemInstance]
      val jp    = ItemInstance(ItemUid(2L), ItemName("铁剑"), 9000, 11000, 1, Some(ItemBonus(dc = 1)))
      val plain = ItemInstance(ItemUid(3L), ItemName("铁剑"), 9000, 9000)
      assertTrue(
        old.map(_.bonus) == Right(None),
        jp.toJson.fromJson[ItemInstance] == Right(jp),
        !plain.toJson.contains("bonus")
      )
    },
    test("#1655 前的存档：防具首饰附加按物品的原版类型换成真实属性，武器附加照字段搬；存回去是新写法、只写不为 0 的") {
      def old(name: String, bonus: String) = s"""{"uid":7,"name":"$name","dura":1000,"duraMax":1000,"count":1,"bonus":$bonus}"""
      def read(name: String, bonus: String) = old(name, bonus).fromJson[ItemInstance].toOption.flatMap(_.bonus)
      val necklace = read("魔鬼项链", """{"Gear":{"ac":0,"mac":1,"dc":0,"mc":0,"sc":0}}""") // #1628 那件：原版魔防栏 = 敏捷
      val again    = old("魔鬼项链", """{"Gear":{"mac":1}}""").fromJson[ItemInstance].map(_.toJson)
      assertTrue(
        necklace.contains(ItemBonus(agility = 1)),
        ItemEffects.of(item("魔鬼项链"), necklace).agility == item("魔鬼项链").effects.agility + 1,
        ItemEffects.of(item("魔鬼项链"), necklace).mac == item("魔鬼项链").effects.mac,
        read("灯笼项链", """{"Gear":{"ac":1,"mac":2}}""").contains(ItemBonus(magicAvoid = 1, luck = 2)),
        read("狂风项链", """{"Gear":{"ac":1,"mac":1,"dc":1}}""").contains(ItemBonus(hpRegen = 1, mpRegen = 1, dc = 1)),
        read("狂风戒指", """{"Gear":{"ac":2,"mac":1}}""").contains(ItemBonus(poisonAvoid = 2, poisonRegen = 1)),
        read("铁手镯", """{"Gear":{"ac":1,"mac":1}}""").contains(ItemBonus(hit = 1, agility = 1)),
        read("重盔甲(男)", """{"Gear":{"ac":2,"mac":1,"sc":1}}""").contains(ItemBonus(ac = 2, mac = 1, sc = 1)),
        read("没有这件", """{"Gear":{"ac":1}}""").contains(ItemBonus(ac = 1)), // 认不出的物品别让整份存档读不开
        read("铁剑", """{"Weapon":{"dc":1,"mc":0,"sc":0,"hit":2,"attackSpeed":-1,"strength":3,"luck":1,"curse":0}}""")
          .contains(ItemBonus(dc = 1, hit = 2, attackSpeed = -1, strength = 3, luck = 1)),
        read("铁剑", """{"Weapon":{"dc":0}}""").isEmpty, // 全 0 的不留空附加
        again.exists(j => j.contains(""""bonus":{"agility":1}""")),
        again.flatMap(_.fromJson[ItemInstance]).toOption.flatMap(_.bonus).contains(ItemBonus(agility = 1)),
        ItemBonus(hit = 1).toJson == """{"hit":1}"""
      )
    }
  )
