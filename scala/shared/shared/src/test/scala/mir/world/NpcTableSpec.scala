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
 * 同格、站门上、外观号、开场白行数也查（#1832）；不重启换表：位置没变的就地换新行（同一个对象），挪了的换到新格子，删了的消失，新加的站出来。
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
    test("内置表：92 个 NPC（#2095 加盟重理发师，#2216 加藏宝图）、同图不重名、和游戏数据对得上；开图时站上本图的 NPC") {
      val t = Tables.builtin.npcs
      val w = world()
      assertTrue(
        t.rows.size == 92,
        t.rows.map(_.ref).distinct.size == 92,
        Tables.check(Tables.builtin, catalog).isEmpty,
        npcs(w).map(n => n.ref -> n.cell).toSet == catalog.merchantsOn(town.id).map(d => d.ref -> d.at).toSet,
        catalog.goods(MerchantRef(MapId("3"), "药店老板")).nonEmpty,
        catalog.goods(MerchantRef(MapId("3"), "试炼使者")).isEmpty
      )
    },
    test("写错整份不要：功能不认得、同图重名、占位不认得或是别的功能的、非商店写收购种类、改了卖货商店的名字") {
      def errs(files: Map[String, String]): String = Tables.load(files, catalog).left.toOption.map(_.mkString("；")).getOrElse("")
      val badService = errs(edit(c => Some(if row("流浪汉")(c) then c.updated(7, "卖艺") else c)))
      val dupName    = errs(edit(c => Some(if row("流浪汉")(c) then c.updated(4, "药店老板") else c)))
      val badSlot    = errs(edit(c => Some(if row("流浪汉")(c) then c.updated(9, "{门票}元") else c)))
      val strange    = errs(edit(c => Some(if row("流浪汉")(c) then c.updated(9, "{天气}") else c)))
      val modes      = errs(edit(c => Some(if row("行会管理员")(c) then c.updated(8, "5") else c)))
      val renamed    = errs(edit(c => Some(if row("药店老板")(c) then c.updated(4, "药铺掌柜") else c)))
      // #1832：同格两个、站在门上、外观号原版不认得、开场白太长放不下按钮
      val gate       = catalog.data.routes.find(_.from == MapId("3")).get
      val sameCell   = errs(edit(c => Some(if row("流浪汉")(c) then c.updated(2, "361").updated(3, "335") else c)))
      val onGate     = errs(edit(c => Some(if row("流浪汉")(c) then c.updated(2, gate.x.toString).updated(3, gate.y.toString) else c)))
      val badLook    = errs(edit(c => Some(if row("流浪汉")(c) then c.updated(6, (NpcLook.MaxAppearance + 1).toString) else c)))
      val blankLook  = errs(edit(c => Some(if row("流浪汉")(c) then c.updated(6, "24") else c)))
      val longTalk   = errs(edit(c => Some(if row("药店老板")(c) then c.updated(9, "\\第一行\\第二行") else c)))
      val manorFile  = mir.tuning.ManorParams.file
      val longIntro  = errs(edit(Some(_)).updated(manorFile, Builtin.files(manorFile).replace("最里面是庄主本人。", "最里面是庄主本人。\\再多\\两行")))
      assertTrue(
        badService.contains("功能「卖艺」不认得"),
        dupName.contains("图「3」上「药店老板」写了 2 行"),
        badSlot.contains("占位「{门票}」是门票场所的，商店用不了"),
        strange.contains("不认得的占位「{天气}」"),
        modes.contains("只有商店写「收购种类」，行会不收东西"),
        renamed.contains("游戏数据里有图「3」上「药店老板」的货单，表里没有这个 NPC"),
        sameCell.contains("图「3」(361,335) 站了 2 个 NPC"),
        onGate.contains(s"「流浪汉」站的 (${gate.x},${gate.y}) 是图 3 的门"),
        badLook.contains("外观"),
        blankLook.contains("24 号在 npc 图库里没有画"),
        longTalk.contains("开场白连「名字：」占 3 行，商店的对话框还要放按钮，开场白最多 2 行"),
        longIntro.contains("「卧龙笔记」（图 3）的开场白连「名字：」占 8 行，门票场所的对话框还要放按钮，开场白最多 7 行")
      )
    },
    test("显示名（#1832）：空着写名字；比奇东边的肉店老板认作「肉店老板(东)」、显示「肉店老板」") {
      val east = catalog.merchant(MerchantRef(MapId("0"), "肉店老板(东)"))
      val west = catalog.merchant(MerchantRef(MapId("0"), "肉店老板"))
      assertTrue(
        east.map(_.title).contains("肉店老板"), east.map(_.at).contains(Cell(650, 592)),
        west.map(_.title).contains("肉店老板"), west.flatMap(_.shown).isEmpty,
        Tables.builtin.npcs.rows.count(_.shown.isDefined) == 1
      )
    },
    test("不重启换表：改开场白的还是同一个 NPC、话当场变；挪了的换到新格子；删了的消失；新加的站出来") {
      val w     = world()
      val drug0 = npcs(w).find(_.defn.name == "药店老板").get
      val tramp = npcs(w).find(_.defn.name == "流浪汉").get
      val t = decoded(edit(
        c =>
          if row("沙巴克铁匠")(c) then None
          else if row("药店老板")(c) then Some(c.updated(9, "\\今天打折。"))
          else if row("流浪汉")(c) then Some(c.updated(2, "350").updated(3, "336"))
          else Some(c),
        "3\t\t340\t336\t新来的仓库\t\t9\t仓库\t\t我替你保管。\t"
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
