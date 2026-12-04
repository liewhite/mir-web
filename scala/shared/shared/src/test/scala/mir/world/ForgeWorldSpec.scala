package mir.world

import mir.core.*
import mir.data.*
import mir.model.*
import mir.protocol.*
import mir.rules.{Forge, Rng}
import mir.tuning.UpgradeStat
import mir.terrain.Terrain
import mir.testkit.TestFiles
import zio.test.*

/** 世界里的挖矿（#1286）和铁匠强化装备（#1661）。 */
object ForgeWorldSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  private final class Sim(map: MapDef, terrain: Terrain, seed: Long = 1):
    val w = World(catalog, map, terrain, Rng.seeded(seed), UidSource.counter(1_000_000), Millis(0))
    var t = 0L

    def cmd(p: Player, c: GameCmd): Vector[ServerMsg] =
      w.handle(p.id, c)
      w.flush().messages.getOrElse(p.id, Vector.empty)

    def join(name: String, at: Cell): Player =
      val d = CharacterData.newbie(catalog, name, Job.Warrior, Sex.Male, UidSource.counter(name.hashCode.abs.toLong * 1000))
      w.player(w.join(d.copy(place = Place(w.mapId, at)))).get

    def item(n: String): ItemInstance = w.newItem(ItemName(n)).get

    def bagItems(p: Player): Vector[ItemInstance] = p.bag.flatten.toVector

  private def refused(r: Vector[ServerMsg]): Boolean = r.exists { case ServerMsg.Refused(_, _) => true; case _ => false }

  // ---------------- 武器店 ----------------

  /** 盟重（沙巴克铁匠在这张图上） */
  private def town(seed: Long = 1) =
    val md = catalog.map(MapId("3")).get
    Sim(md, Terrain.open(md.width, md.height), seed)

  private def smith(s: Sim): Npc =
    s.w.actorsNow.collectFirst { case n: Npc if n.defn.service == MerchantService.WeaponUpgrade => n }.get

  /** 站在铁匠旁边、手拿炼狱，包裹里有力量戒指、绿色项链、又一个力量戒指（攻击合计 17）、死神手套、骷髅头盔、一瓶药，100 万金币 */
  private def ready(s: Sim): (Player, Npc, ItemInstance, Vector[ItemInstance]) =
    val n = smith(s)
    val p = s.join("甲", n.cell.step(Dir.Down))
    p.bag.indices.foreach(p.bag(_) = None)
    val sword = s.item("炼狱")
    p.worn(EquipSlot.Weapon) = sword
    val stuff = Vector(s.item("力量戒指"), s.item("绿色项链"), s.item("力量戒指"), s.item("死神手套"), s.item("骷髅头盔"), s.item("金创药(小量)"))
    stuff.zipWithIndex.foreach((it, i) => p.bag(i) = Some(it))
    p.gold = Gold(1_000_000)
    (p, n, sword, stuff)

  private def ask(s: Sim, p: Player, n: Npc, target: ItemInstance, st: UpgradeStat, q: Forge.Quote) =
    s.cmd(p, GameCmd.Forge(n.id, target.uid, st, q.uids, q.gold, q.chance, q.back))

  def spec = suite("挖矿、铁匠强化（#1286、#1661）")(
    test("强化穿着的武器：收金币和攻击最高的 3 件首饰（头盔、药、攻击最低的不收），成功攻击 +1、失败武器原样，都不碎") {
      val results = (1L to 40L).map { seed =>
        val s                    = town(seed)
        val (p, n, sword, stuff) = ready(s)
        val q                    = Forge.quote(sword, UpgradeStat.Dc, p.bag.flatten, s.w.catalog.item)
        val r                    = ask(s, p, n, sword, UpgradeStat.Dc, q)
        val left                 = s.bagItems(p).map(_.name.value)
        val now                  = p.worn.get(EquipSlot.Weapon)
        val ok = !refused(r) && p.gold == Gold(1_000_000 - q.gold) && left == Vector("死神手套", "骷髅头盔", "金创药(小量)") &&
          now.exists(_.uid == sword.uid)
        (ok, now.flatMap(_.bonus).map(_.dc))
      }
      assertTrue(
        results.forall(_._1),
        results.exists(_._2 == Some(1)), // 成功过
        results.exists(_._2.isEmpty)     // 失败过（武器原样）
      )
    },
    test("已有附加的再强化：成功 +1、倒退 −1（用户 12-04 21:19 定）、不进不退三种都会出，武器不碎") {
      val results = (1L to 80L).map { seed =>
        val s            = town(seed)
        val (p, n, _, _) = ready(s)
        val sword        = p.worn(EquipSlot.Weapon).copy(bonus = Some(ItemBonus(dc = 1)))
        p.worn(EquipSlot.Weapon) = sword
        p.gold = Gold(10_000_000)
        val q = Forge.quote(sword, UpgradeStat.Dc, p.bag.flatten, s.w.catalog.item)
        val r = ask(s, p, n, sword, UpgradeStat.Dc, q)
        (q.chance, q.back, refused(r), p.worn.get(EquipSlot.Weapon).map(_.bonus.fold(0)(_.dc)))
      }
      assertTrue(
        // 攻击第 2 点：门槛 14 点 20%、满额 23 点 80%，首饰 17 点 → 20% + 60% × 3/9 = 40%；倒退两端都是 10%
        results.head._1 == 4000, results.head._2 == 1000,
        results.forall(!_._3),
        results.exists(_._4 == Some(2)), results.exists(_._4 == Some(0)), results.exists(_._4 == Some(1))
      )
    },
    test("只强化手上的武器（用户 12-04 20:44 定）：包裹里的武器、头盔不行，没拿武器提示先拿上，什么都不收") {
      val s            = town()
      val (p, n, _, _) = ready(s)
      val spare        = s.item("木剑")
      p.bag(6) = Some(spare)
      val helmet       = p.bag.flatten.find(_.name.value == "骷髅头盔").get
      val before       = s.bagItems(p)
      def try1(it: ItemInstance) = ask(s, p, n, it, UpgradeStat.Dc, Forge.quote(it, UpgradeStat.Dc, p.bag.flatten, s.w.catalog.item))
      val r1 = try1(spare)
      val r2 = try1(helmet)
      val sword = p.worn.remove(EquipSlot.Weapon).get
      val r3 = try1(sword)
      val why = r3.collect { case ServerMsg.Refused(m, _) => m }
      assertTrue(
        refused(r1), refused(r2), refused(r3), why.exists(_.contains("手上没有武器")),
        p.gold == Gold(1_000_000), s.bagItems(p) == before
      )
    },
    test("确认时看到的首饰、金币、成功率和此刻不一样、装备不在身上、离太远（也没首饰）、钱不够、不是装备：都拒绝，什么都不收") {
      val s                    = town()
      val (p, n, sword, stuff) = ready(s)
      val before               = s.bagItems(p)
      val q                    = Forge.quote(sword, UpgradeStat.Dc, p.bag.flatten, s.w.catalog.item)
      val r1 = s.cmd(p, GameCmd.Forge(n.id, sword.uid, UpgradeStat.Dc, q.uids.drop(1), q.gold, q.chance, q.back))
      val r2 = s.cmd(p, GameCmd.Forge(n.id, sword.uid, UpgradeStat.Dc, q.uids, q.gold - 1, q.chance, q.back))
      val r3 = s.cmd(p, GameCmd.Forge(n.id, sword.uid, UpgradeStat.Dc, q.uids, q.gold, q.chance + 1, q.back))
      val r4 = s.cmd(p, GameCmd.Forge(n.id, ItemUid(42), UpgradeStat.Dc, q.uids, q.gold, q.chance, q.back))
      val potion = stuff.last
      val qp     = Forge.quote(potion, UpgradeStat.Dc, p.bag.flatten, s.w.catalog.item)
      val r5 = ask(s, p, n, potion, UpgradeStat.Dc, qp)
      val far = s.join("乙", n.cell.step(Dir.Down, 10))
      far.worn(EquipSlot.Weapon) = s.item("木剑")
      far.gold = Gold(1_000_000)
      val farSword = far.worn(EquipSlot.Weapon)
      val r6 = ask(s, far, n, farSword, UpgradeStat.Dc, Forge.quote(farSword, UpgradeStat.Dc, Vector.empty, s.w.catalog.item))
      p.gold = Gold(q.gold - 1)
      val r7 = ask(s, p, n, sword, UpgradeStat.Dc, q)
      assertTrue(
        refused(r1), refused(r2), refused(r3), refused(r4), refused(r5), refused(r6), refused(r7),
        p.gold == Gold(q.gold - 1), far.gold == Gold(1_000_000),
        p.worn.get(EquipSlot.Weapon).contains(sword),
        before == s.bagItems(p)
      )
    },
    // ---------------- 挖矿 ----------------
    test("矿区拿鹤嘴锄朝矿壁一直挖：黑铁矿石带纯度进包裹，别的矿当场按收购价换金币（#1559），锄头磨损；别的图挥空") {
      def mine(flags: Set[MapFlag], fullBag: Boolean = false) =
        val md   = MapDef(MapId("MT"), "MT", "测试矿区", flags, 20, 20)
        val grid = new Array[Byte](20 * 20)
        grid(10 * 20 + 11) = 1 // (11,10) 是矿壁
        val s = Sim(md, Terrain.fromFlags(20, 20, grid))
        val p = s.join("甲", Cell(10, 10))
        p.bag.indices.foreach(i => p.bag(i) = Option.when(fullBag)(s.item("木剑")))
        p.gold = Gold(0)
        val pick = s.item("鹤嘴锄")
        p.worn(EquipSlot.Weapon) = pick
        (1 to 3000).foreach { _ =>
          s.t += 1000
          s.w.tick(Millis(s.t))
          s.cmd(p, GameCmd.Attack(Dir.Right, None))
        }
        (p, pick)
      val (p, pick)  = mine(Set(MapFlag.Mine))
      val (q, pick2) = mine(Set.empty)
      val (f, _)     = mine(Set(MapFlag.Mine), fullBag = true)
      val ores       = p.bag.flatten.toVector
      // 换钱的几种矿收购价：铜 750、铁 1500、银 3000、金 5000（表价一半），都是 750 的倍数
      val cashUnit   = 750
      assertTrue(
        ores.nonEmpty,
        ores.forall(o => o.name.value == "黑铁矿石" && o.dura >= 3000 && o.dura < 26000),
        p.gold.value > 0, p.gold.value % cashUnit == 0,
        p.worn(EquipSlot.Weapon).dura < pick.dura,
        q.bag.flatten.isEmpty, q.gold.value == 0,
        q.worn(EquipSlot.Weapon).dura == pick2.dura,
        f.bag.flatten.forall(_.name.value == "木剑"), f.gold.value > 0
      )
    }
  )
