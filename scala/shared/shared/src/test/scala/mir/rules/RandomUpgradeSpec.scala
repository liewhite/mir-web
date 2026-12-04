package mir.rules

import mir.core.*
import mir.data.*
import mir.model.*
import mir.testkit.TestFiles
import zio.json.*
import zio.test.*

object RandomUpgradeSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  private def item(n: String) = catalog.item(ItemName(n)).get

  def spec = suite("极品（#1191）")(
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
    test("概率照原版：爆出的武器约 3% 带附加、衣服约 1.4%，药不会；高档越来越少") {
      given Rng = Rng.seeded(1191)
      val n      = 200_000
      val sword  = item("铁剑")
      val armor  = item("重盔甲(男)")
      val potion = item("金创药(小量)")
      def drops(d: ItemDef) = (1 to n).map(i => RandomUpgrade.monsterDrop(ItemInstance.fresh(ItemUid(i.toLong), d), d))
      val sw    = drops(sword)
      val ar    = drops(armor)
      val rate  = (xs: Seq[ItemInstance]) => xs.count(_.special).toDouble / n
      val dcs   = sw.flatMap(_.bonus).collect { case b: ItemBonus => b.dc }.filter(_ > 0)
      // 武器：1/10 × (1 − (14/15)³ × (1 − P攻速) × 23/24 × 9/10) ≈ 3.0%；衣服：1/10 × (1 − (29/30)² × (39/40)³) ≈ 1.4%
      assertTrue(
        rate(sw) > 0.027 && rate(sw) < 0.033,
        rate(ar) > 0.012 && rate(ar) < 0.016,
        drops(potion).forall(_.bonus.isEmpty),
        dcs.count(_ == 1) > dcs.count(_ == 2) * 8,
        sw.forall(i => i.dura == i.duraMax && i.duraMax >= sword.dura),
        sw.exists(_.duraMax > sword.dura)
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
