package mir.tuning

import mir.core.{Cell, MapId}
import mir.data.{Catalog, DrugRule}

/**
 * 花钱进的场所（#1570 卧龙山庄，用户 12-02 定，简化版：去掉挖尸体收费；#1759 火龙神殿，用户 12-08 定「和卧龙山庄一样花钱进，门票走现成的表和机制」）：
 * 宽表 manor.tsv（读法见 StyledKeySchema）：一个场所一列，列名就是场所的名字（给玩家看），第一列「卧龙山庄」每格都写，别的列空格子照它。
 * 每个场所：开关和放行账号、哪个 NPC 收门票、哪张图、入口、门票、进门等级、图里的规矩（随机传送、诱惑宝宝、许喝的药）、NPC 那里的介绍。
 * 规则在 mir.rules.ManorRules。图里的人机（#1626 起和别的图一样）：站哪在人机站点表 bot-spots.tsv，各档在 bot-ranks.tsv，穿什么在 bot-outfits.tsv。
 * 规则代码现查 `Tuning.current(ManorParams)`，换表即生效。
 */
object ManorParams extends StyledKeySchema("manor.tsv", "卧龙山庄"):
  /** 开着谁都能进（够等级、交门票）；关着只有 testers 里的账号能进 */
  val open      = flag("manorOpen")
  /** 关着时放行的账号（账号名，不是角色名） */
  val testers   = names("manorTesters", 0)
  /** 收门票的 NPC（npcs.tsv 里的名字，功能「门票场所」） */
  val npc       = word("manorNpc")
  val map       = word("manorMap")
  val entry     = cell("manorEntry")
  val fee       = long("manorFee", 0, 2_000_000_000L)
  val minLevel  = int("manorMinLevel", 1, 1000)
  /** 图里许不许随机传送（随机卷、卷包、挂机自动随机、瞬息移动） */
  val randomMove = flag("manorRandomMove")
  /** 诱惑来的宝宝许不许进：0 进图时寄存在身上（出来到下一张图放回），图里也不能放诱惑之光 */
  val tamedPets = flag("manorTamedPets")
  val drugs     = choice("manorDrugs", DrugRule.values.toSeq, _.label)
  /** NPC 对话框里的介绍（「\」换行） */
  val intro     = text("manorIntro")
  /**
   * 在图里每秒扣多少金币（#2216 烧钱图，用户 12-21 定）：0 = 不扣。活着的在线玩家每满一秒扣一次，
   * 钱不够扣就送回收门票的 NPC 所在的城（maps.tsv「城」那一点）。
   */
  val toll      = long("manorTollGold", 0, 2_000_000_000L)
  /** 隔多少毫秒扣一次（manorTollGold 是每次扣的数） */
  val tollMs    = int("manorTollMs", 100, 3_600_000)

  def mapId(v: Values): MapId = MapId(v(map))

  /** 每个场所（名字、它那一列的值），按列的先后 */
  def venues(s: Styles): Vector[(String, Values)] = (baseColumn -> s.base) +: s.variants

  /** 一份表里各场所要能走的格子（说明，图，格）：入口；地形由服务端换表时查（#1591） */
  def landings(t: Tables): List[(String, MapId, Cell)] =
    venues(t(this)).toList.map((name, v) => (s"$file「$name」：manorEntry", mapId(v), v(entry)))

  override def verify(t: Tables, catalog: Catalog): List[String] =
    val all = venues(t(this))
    val perVenue = all.toList.flatMap { (name, v) =>
      val mapErrs = catalog.map(mapId(v)) match
        case None    => List(s"$file「$name」：manorMap「${v(map)}」游戏数据里没有这张图")
        case Some(m) => Option.when(v(entry).x >= m.width || v(entry).y >= m.height)(s"$file「$name」：manorEntry ${v(entry).x},${v(entry).y} 超出 ${m.id.value}（${m.width}×${m.height}）").toList
      val npcErrs = Option.when(!t.npcs.rows.exists(m => m.name == v(npc) && m.service == mir.data.MerchantService.Manor))(
        s"$file「$name」：manorNpc「${v(npc)}」NPC 表 ${NpcTable.File} 里没有这个收门票的 NPC（功能「${mir.data.MerchantService.Manor.label}」）")
      // 扣钱的场所要能把钱不够的人送回去：收门票的 NPC 所在的图要是城（#2216）
      val tollErrs = Option.when(v(toll) > 0 && !t.npcs.rows.exists(m => m.name == v(npc) && t.maps.town(m.map).isDefined))(
        s"$file「$name」：manorTollGold 不是 0 时，manorNpc「${v(npc)}」要站在城里（${MapTable.File} 写了「城」的图），钱不够的人送回那座城")
      mapErrs ++ npcErrs ++ tollErrs
    }
    def dup(what: String, of: Values => String): List[String] =
      all.groupBy((_, v) => of(v)).collect { case (k, vs) if vs.size > 1 => s"$file：${vs.map(_._1).mkString("、")} 的 $what 都是「$k」，每个场所要不一样" }.toList
    perVenue ++ dup("manorNpc", _(npc)) ++ dup("manorMap", _(map))
