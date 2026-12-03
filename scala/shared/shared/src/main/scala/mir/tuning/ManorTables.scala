package mir.tuning

import mir.core.{Cell, MapId}
import mir.data.{Catalog, DrugRule}

/**
 * 卧龙山庄（#1570，用户 12-02 定，简化版：去掉挖尸体收费）的规矩：键值表 manor.tsv（读法见 KeyValueSchema）。
 * 开关和放行账号、哪张图、入口、门票、进门等级、图里的规矩（随机传送、诱惑宝宝、许喝的药）。规则在 mir.rules.ManorRules。
 * 图里的人机（#1626 起和别的图一样）：站哪在人机站点表 bot-spots.tsv，各档在 bot-ranks.tsv，穿什么在 bot-outfits.tsv，另掉的火龙珠在 bot-drops.tsv。
 * 规则代码现查 `Tuning.current(ManorParams)(ManorParams.键)`，换表即生效。
 */
object ManorParams extends KeyValueSchema("manor.tsv"):
  /** 开着谁都能进（够等级、交门票）；关着只有 testers 里的账号能进 */
  val open      = flag("manorOpen")
  /** 关着时放行的账号（账号名，不是角色名） */
  val testers   = names("manorTesters", 0)
  val map       = word("manorMap")
  val entry     = cell("manorEntry")
  val fee       = long("manorFee", 0, 2_000_000_000L)
  val minLevel  = int("manorMinLevel", 1, 1000)
  /** 图里许不许随机传送（随机卷、卷包、挂机自动随机、瞬息移动） */
  val randomMove = flag("manorRandomMove")
  /** 诱惑来的宝宝许不许进：0 进图时寄存在身上（出来到下一张图放回），图里也不能放诱惑之光 */
  val tamedPets = flag("manorTamedPets")
  val drugs     = choice("manorDrugs", DrugRule.values.toSeq, _.label)

  def mapId(v: Values): MapId = MapId(v(map))

  /** 一份表里山庄要能走的格子（说明，图，格）：入口；地形由服务端换表时查（#1591） */
  def landings(t: Tables): List[(String, MapId, Cell)] =
    List((s"$file：manorEntry", mapId(t(this)), t(this)(entry)))

  override def verify(t: Tables, catalog: Catalog): List[String] =
    val v = t(this)
    val mapErrs = catalog.map(mapId(v)) match
      case None    => List(s"$file：manorMap「${v(map)}」游戏数据里没有这张图")
      case Some(m) => Option.when(v(entry).x >= m.width || v(entry).y >= m.height)(s"$file：manorEntry ${v(entry).x},${v(entry).y} 超出 ${m.id.value}（${m.width}×${m.height}）").toList
    mapErrs
