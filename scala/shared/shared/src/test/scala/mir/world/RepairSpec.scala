package mir.world

import mir.core.*
import mir.data.*
import mir.model.*
import mir.protocol.*
import mir.rules.{Repair, Rng}
import mir.terrain.Terrain
import mir.testkit.TestFiles
import zio.test.*

/** NPC 修理、特殊修理（#1411）。 */
object RepairSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  private def itemDef(n: String): ItemDef = catalog.item(ItemName(n)).get
  private def merchant(name: String): MerchantDef = catalog.data.merchants.find(_.name == name).get

  private final class Sim(map: MapId):
    private val md = catalog.map(map).get
    val w          = World(catalog, md, Terrain.open(md.width, md.height), Rng.seeded(1), UidSource.counter(1_000_000), Millis(0))

    def cmd(p: Player, c: GameCmd): Vector[ServerMsg] =
      w.handle(p.id, c)
      w.flush().messages.getOrElse(p.id, Vector.empty)

    def join(name: String, at: Cell): Player =
      val d = CharacterData.newbie(catalog, name, Job.Warrior, Sex.Male, UidSource.counter(name.hashCode.abs.toLong * 1000))
      w.player(w.join(d.copy(place = Place(w.mapId, at)))).get

    def item(n: String): ItemInstance = w.newItem(ItemName(n)).get

    def npc(name: String): Npc = w.actorsNow.collectFirst { case n: Npc if n.defn.name == name => n }.get

  private def refused(r: Vector[ServerMsg]): Boolean = r.exists { case ServerMsg.Refused(_, _) => true; case _ => false }

  /** 裁决之杖：表价 5 万、持久 32 点；磨到 20/32 */
  private val worn = ItemInstance(ItemUid(1), ItemName("裁决之杖"), dura = 20_000, duraMax = 32_000)

  def spec = suite("NPC 修理（#1411）")(
    test("价钱照原版：值 = 表价按缺的持久打折，修理费 = 值 ÷3 × 缺的 ÷ 上限，特殊修理 ×3") {
      val d = itemDef("裁决之杖")
      // 值 = 50000 − 50000/2 × 12000/32000 = 40625；普通 = (40625 div 3 = 13541) × 12000/32000 = 5077.875 → 5078
      // 特殊 = (40625×3 div 3 = 40625) × 12000/32000 = 15234.375 → 15234
      assertTrue(
        Repair.worth(d, worn) == 40625,
        Repair.cost(RepairKind.Normal, d, worn) == 5078,
        Repair.cost(RepairKind.Special, d, worn) == 15234,
        Repair.cost(RepairKind.Normal, d, worn.copy(dura = 32_000)) == 0
      )
    },
    test("普通修理持久上限减 缺的 ÷30，特殊修理上限不减；都补满") {
      val n = Repair.repaired(RepairKind.Normal, worn)
      val s = Repair.repaired(RepairKind.Special, worn)
      assertTrue(
        n.duraMax == 32_000 - 12_000 / 30, n.dura == n.duraMax,
        s.duraMax == 32_000, s.dura == 32_000
      )
    },
    test("谁会修：收装备的店会修理，名字带铁匠/修理的另会特殊修理；只修自己收的种类，药店、仓库不修") {
      val weapons = merchant("卫家店")
      val smith   = merchant("铁匠铺老板")
      val dress   = merchant("安家布衣")
      val armor   = ItemInstance(ItemUid(2), ItemName("重盔甲(男)"), dura = 1_000, duraMax = 20_000)
      assertTrue(
        Repair.offered(weapons) == List(RepairKind.Normal),
        Repair.offered(smith) == List(RepairKind.Normal, RepairKind.Special),
        Repair.offered(merchant("封魔修理师")) == List(RepairKind.Normal, RepairKind.Special),
        Repair.offered(catalog.data.merchants.find(m => m.itemModes == List(0)).get).isEmpty,
        Repair.offered(catalog.data.merchants.find(_.service == MerchantService.Storage).get).isEmpty,
        Repair.refusal(weapons, RepairKind.Normal, itemDef("裁决之杖"), worn).isEmpty,
        Repair.refusal(weapons, RepairKind.Special, itemDef("裁决之杖"), worn).isDefined,
        Repair.refusal(dress, RepairKind.Normal, itemDef("裁决之杖"), worn).isDefined,
        Repair.refusal(dress, RepairKind.Normal, itemDef("重盔甲(男)"), armor).isEmpty
      )
    },
    test("在铁匠铺修手上和包裹里的武器：收钱、补满持久；持久 0 的武器修好后攻击回来") {
      val s     = Sim(MapId("0159"))
      val n     = s.npc("铁匠铺老板")
      val p     = s.join("甲", n.cell.step(Dir.Down))
      p.bag.indices.foreach(p.bag(_) = None)
      val sword = s.item("炼狱")
      p.worn(EquipSlot.Weapon) = sword.copy(dura = 0)
      s.w.vitals.recalc(p)
      val dcBroken = p.stats.dc.hi
      val spare    = s.item("裁决之杖").copy(dura = 20_000, duraMax = 32_000)
      p.bag(0) = Some(spare)
      p.gold = Gold(100_000)
      val d   = itemDef("炼狱")
      val c1  = Repair.cost(RepairKind.Special, d, p.worn(EquipSlot.Weapon))
      val r1  = s.cmd(p, GameCmd.Repair(n.id, sword.uid, RepairKind.Special))
      val r2  = s.cmd(p, GameCmd.Repair(n.id, spare.uid, RepairKind.Normal))
      val fixed = p.worn(EquipSlot.Weapon)
      assertTrue(
        !refused(r1), !refused(r2),
        fixed.dura == d.dura, fixed.duraMax == d.dura,
        p.stats.dc.hi > dcBroken,
        p.bag(0).exists(b => b.dura == b.duraMax && b.duraMax == 32_000 - 400),
        p.gold == Gold(100_000 - c1 - 5078)
      )
    },
    test("金币不够、持久满、这家不修、离太远、不会特殊修理：都拒绝，什么都不变") {
      val s     = Sim(MapId("0103"))
      val n     = s.npc("卫家店")
      val p     = s.join("甲", n.cell.step(Dir.Down))
      p.bag.indices.foreach(p.bag(_) = None)
      val sword = s.item("裁决之杖").copy(dura = 20_000, duraMax = 32_000)
      val full  = s.item("裁决之杖")
      val ring  = s.item("力量戒指").copy(dura = 0)
      p.bag(0) = Some(sword)
      p.bag(1) = Some(full)
      p.bag(2) = Some(ring)
      p.gold = Gold(5000)
      val r1 = s.cmd(p, GameCmd.Repair(n.id, sword.uid, RepairKind.Normal))
      p.gold = Gold(100_000)
      val r2 = s.cmd(p, GameCmd.Repair(n.id, full.uid, RepairKind.Normal))
      val r3 = s.cmd(p, GameCmd.Repair(n.id, ring.uid, RepairKind.Normal))
      val r4 = s.cmd(p, GameCmd.Repair(n.id, sword.uid, RepairKind.Special))
      val far = s.join("乙", n.cell.step(Dir.Down, 10))
      far.bag(0) = Some(sword.copy(uid = ItemUid(77)))
      far.gold = Gold(100_000)
      val r5 = s.cmd(far, GameCmd.Repair(n.id, ItemUid(77), RepairKind.Normal))
      assertTrue(
        refused(r1), refused(r2), refused(r3), refused(r4), refused(r5),
        p.gold == Gold(100_000), far.gold == Gold(100_000),
        p.bag(0).contains(sword), p.bag(2).contains(ring)
      )
    },
    test("修复油、战神油（#1412）：修复油减上限 缺的÷30、最多补 5 点；战神油补满不减上限") {
      val n  = Repair.oiled(RepairKind.Normal, worn).get
      val n2 = Repair.oiled(RepairKind.Normal, worn.copy(dura = 30_000)).get
      val sp = Repair.oiled(RepairKind.Special, worn).get
      assertTrue(
        n.duraMax == 32_000 - 400, n.dura == 25_000,
        n2.duraMax == 32_000 - 66, n2.dura == 32_000 - 66,
        sp.duraMax == 32_000, sp.dura == 32_000,
        Repair.oiled(RepairKind.Normal, worn.copy(dura = 32_000)).isEmpty,
        Repair.oiled(RepairKind.Special, worn.copy(dura = 32_000)).isEmpty
      )
    },
    test("双击战神油、修复油修手上武器；没武器、持久满不消耗") {
      val s = Sim(MapId("0103"))
      val p = s.join("甲", s.npc("卫家店").cell.step(Dir.Down))
      p.bag.indices.foreach(p.bag(_) = None)
      val god    = s.item("战神油")
      val oil    = s.item("修复油")
      p.bag(0) = Some(god)
      p.bag(1) = Some(oil)
      p.worn.remove(EquipSlot.Weapon)
      val r0 = s.cmd(p, GameCmd.UseItem(god.uid))
      p.worn(EquipSlot.Weapon) = s.item("裁决之杖").copy(dura = 0, duraMax = 32_000)
      s.w.vitals.recalc(p)
      val dcBroken = p.stats.dc.hi
      val r1 = s.cmd(p, GameCmd.UseItem(god.uid))
      val afterGod = p.worn(EquipSlot.Weapon)
      val r2 = s.cmd(p, GameCmd.UseItem(oil.uid))
      p.worn(EquipSlot.Weapon) = afterGod.copy(dura = 20_000)
      val r3 = s.cmd(p, GameCmd.UseItem(oil.uid))
      assertTrue(
        refused(r0), !refused(r1), refused(r2), !refused(r3),
        afterGod.dura == 32_000, afterGod.duraMax == 32_000,
        p.stats.dc.hi > dcBroken,
        p.worn(EquipSlot.Weapon).dura == 25_000, p.worn(EquipSlot.Weapon).duraMax == 32_000 - 400,
        p.bag(0).isEmpty, p.bag(1).isEmpty
      )
    }
  )
