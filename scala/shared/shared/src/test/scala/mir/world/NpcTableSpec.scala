package mir.world

import mir.core.*
import mir.data.*
import mir.rules.Rng
import mir.terrain.Terrain
import mir.testkit.TestFiles
import mir.tuning.{Builtin, NpcTable, Tables, Tuning}
import zio.test.*

/**
 * NPC 表 npcs.tsv（#1829）：内置表和搬表前的游戏数据一样（90 个，按「地图 + 名字」认）；写错整份不要；
 * 不重启换表：位置没变的就地换新行（同一个对象），挪了的换到新格子，删了的消失，新加的站出来。
 */
object NpcTableSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  private lazy val town: MapDef = catalog.map(MapId("3")).get

  private def world(): World =
    World(catalog, town, Terrain.open(town.width, town.height), Rng.seeded(1), UidSource.counter(1_000_000), Millis(0))

  private def npcs(w: World): Vector[Npc] = w.actorsNow.collect { case n: Npc => n }

  /** 内置 NPC 表按行改（f 拿到一行的格子，返回 None 删掉这行） */
  private def edit(f: Vector[String] => Option[Vector[String]], extra: String*): Map[String, String] =
    val text = Builtin.files(NpcTable.File).split("\n", -1).toVector.flatMap { l =>
      if l.startsWith("#") || l.startsWith("地图\t") || l.isEmpty then Some(l)
      else f(l.split("\t", -1).toVector).map(_.mkString("\t"))
    }
    Builtin.files.updated(NpcTable.File, (text.filter(_.nonEmpty) ++ extra).mkString("", "\n", "\n"))

  private def decoded(files: Map[String, String]): Tables = Tables.decode(files).fold(e => throw new AssertionError(e.mkString("；")), identity)

  private def row(name: String)(c: Vector[String]): Boolean = c(0) == "3" && c(4) == name

  def spec = suite("NPC 表（#1829）")(
    test("内置表：90 个 NPC、同图不重名、和游戏数据对得上；开图时站上本图的 NPC") {
      val t = Tables.builtin.npcs
      val w = world()
      assertTrue(
        t.rows.size == 90,
        t.rows.map(_.ref).distinct.size == 90,
        Tables.check(Tables.builtin, catalog).isEmpty,
        npcs(w).map(n => n.ref -> n.cell).toSet == catalog.merchantsOn(town.id).map(d => d.ref -> d.at).toSet,
        catalog.goods(MerchantRef(MapId("3"), "药店老板")).nonEmpty,
        catalog.goods(MerchantRef(MapId("3"), "试炼使者")).isEmpty
      )
    },
    test("写错整份不要：功能不认得、同图重名、占位不认得或是别的功能的、非商店写收购种类、改了卖货商店的名字") {
      def errs(files: Map[String, String]): String = Tables.load(files, catalog).left.toOption.map(_.mkString("；")).getOrElse("")
      val badService = errs(edit(c => Some(if row("流浪汉")(c) then c.updated(6, "卖艺") else c)))
      val dupName    = errs(edit(c => Some(if row("流浪汉")(c) then c.updated(4, "药店老板") else c)))
      val badSlot    = errs(edit(c => Some(if row("流浪汉")(c) then c.updated(8, "{门票}元") else c)))
      val strange    = errs(edit(c => Some(if row("流浪汉")(c) then c.updated(8, "{天气}") else c)))
      val modes      = errs(edit(c => Some(if row("行会管理员")(c) then c.updated(7, "5") else c)))
      val renamed    = errs(edit(c => Some(if row("药店老板")(c) then c.updated(4, "药铺掌柜") else c)))
      assertTrue(
        badService.contains("功能「卖艺」不认得"),
        dupName.contains("图「3」上「药店老板」写了 2 行"),
        badSlot.contains("占位「{门票}」是门票场所的，商店用不了"),
        strange.contains("不认得的占位「{天气}」"),
        modes.contains("只有商店写「收购种类」，行会不收东西"),
        renamed.contains("游戏数据里有图「3」上「药店老板」的货单，表里没有这个 NPC")
      )
    },
    test("不重启换表：改开场白的还是同一个 NPC、话当场变；挪了的换到新格子；删了的消失；新加的站出来") {
      val w     = world()
      val drug0 = npcs(w).find(_.defn.name == "药店老板").get
      val tramp = npcs(w).find(_.defn.name == "流浪汉").get
      val t = decoded(edit(
        c =>
          if row("沙巴克铁匠")(c) then None
          else if row("药店老板")(c) then Some(c.updated(8, "\\今天打折。"))
          else if row("流浪汉")(c) then Some(c.updated(2, "350").updated(3, "336"))
          else Some(c),
        "3\t\t340\t336\t新来的仓库\t9\t仓库\t\t我替你保管。\t"
      ))
      val (drug, moved, smith, added, greet) = Tuning.withTables(t) {
        w.retune()
        val all = npcs(w)
        (
          all.find(_.defn.name == "药店老板").get,
          all.find(_.defn.name == "流浪汉").get,
          all.exists(_.defn.name == "沙巴克铁匠"),
          all.find(_.defn.name == "新来的仓库"),
          catalog.merchant(MerchantRef(MapId("3"), "药店老板")).map(_.greeting.render(_ => ""))
        )
      }
      assertTrue(
        drug eq drug0, drug.cell == Cell(361, 335), greet.contains("\\今天打折。"),
        drug.defn.greeting.render(_ => "") == "\\今天打折。",
        !(moved eq tramp), moved.cell == Cell(350, 336), !w.present(tramp), w.grid.occupant(Cell(346, 334)).isEmpty,
        !smith,
        added.exists(n => n.cell == Cell(340, 336) && n.defn.service == MerchantService.Storage)
      )
    }
  )
