package mir.rules

import mir.core.{Cell, Exp, MapId, MonsterName}
import mir.data.{Behavior, Catalog, ItemDef, ItemKind, MapDef, MonsterDef, Span}
import mir.tuning.SpawnDef
import mir.model.{GearTier, MonsterRank}

/**
 * 怪物图鉴（#1384，用户 11-27 定）：沃玛寺庙及更高级地图里的每种怪，身板、刷在哪、多久刷、掉什么装备和书。
 * 全部从 game.json 和本服规则现算（爆率表 drops.tsv、boss 刷新封顶和走路加快、Behavior 的出招），
 * 改了倍率或数据表图鉴自动跟着变，不另抄数字。客户端 ui.BestiaryWindow 只负责画。
 */
object Bestiary:
  /** 一栏列哪些怪 */
  enum MonsterPick:
    case All
    /** 只列 boss（城外野地里只有 boss 够格，如封魔谷的千年树妖） */
    case Bosses

  /** 图鉴的一栏：哪些图归这一栏写在地图表 tables/maps.tsv 的「图鉴」列（#1544），按表里的先后 */
  final case class Shelf(label: String, monsters: MonsterPick = MonsterPick.All):
    def maps: List[MapId] = mir.tuning.Tuning.current.maps.shelf(label)

  /**
   * 图鉴的栏目，按难度大致排（用户 11-27 定范围「沃玛寺庙及更高级」：沃玛、祖玛、赤月、牛魔、魔龙、幻境等）。
   * 没收的地区：几座城外的野地（封魔谷只收千年树妖）、骷髅洞、天然洞穴、毒蛇山谷、废矿、地牢、香石古墓、虎卫堂、封魔皇宫。
   * 加一栏：这里加一行，再在地图表的「图鉴」列写上它的图；栏目名对不上表、或一张图都没有时换表校验（MapTable.check）报错。
   */
  val Shelves: List[Shelf] = List(
    Shelf("沃玛寺庙"),
    Shelf("石墓（猪洞）"),
    Shelf("祖玛寺庙"),
    Shelf("赤月"),
    Shelf("封魔殿"),
    Shelf("尸魔洞"),
    Shelf("骨魔洞"),
    Shelf("牛魔寺庙"),
    Shelf("魔龙"),
    Shelf("幻境"),
    Shelf("圣域"),
    Shelf("暗殿·不归路"),
    Shelf("暗之教主"),
    Shelf("封魔谷", MonsterPick.Bosses)
  )

  /** 整理好的一栏 */
  final case class Section(label: String, entries: List[Entry])

  /** 一种怪在这一栏里的全部信息 */
  final case class Entry(
      monster: MonsterDef,
      /** 显示的名字（僵尸10 显示成僵尸1） */
      name: MonsterName,
      rank: MonsterRank,
      stats: Body,
      behavior: Behavior,
      haunts: List[Haunt],
      loot: List[Loot]
  )

  /**
   * 服务端实际用的身板：数据表原值，走路间隔照查怪时套上的怪物表（boss 加快 #1333 写在 monsters.tsv），原地不动的怪 walkMs 为空；
   * 经验已乘 Rates.exp。宝宝的道术加成不算（图鉴只看野怪）。
   */
  final case class Body(
      level: Int,
      undead: Boolean,
      hp: Int,
      attack: Span,
      ac: Span,
      mac: Span,
      hit: Int,
      agility: Int,
      walkMs: Option[Int],
      attackMs: Int,
      exp: Exp
  )

  /** 刷怪点散在哪 */
  enum Spread:
    /** 整张图随机位置 */
    case Anywhere
    /** 都在一处附近 */
    case Around(at: Cell)
    /** 分散在几处 */
    case Spots(n: Int)

  /** 一张图里刷这种怪：一共保持几只、补怪间隔（分钟，几个刷怪点不同时是区间；刷怪表 spawns.tsv 的数） */
  final case class Haunt(map: MapDef, count: Int, minutes: Span, spread: Spread)

  /**
   * 打死一只掉这件装备或技能书的概率：爆率表 drops.tsv 里这只怪在这张图上的掉率，算上每只最多掉 10 件的挤占（DropRules.keptOdds）；
   * 掷几次的按各次独立合起来算（近似）。这一栏里各图掉率不同时，chance 是最高的、lowest 是最低的，相同时两者相等。
   */
  final case class Loot(item: ItemDef, tier: Option[GearTier], chance: Double, lowest: Double):
    /** 大约几只出一件（按最高的概率） */
    def oneIn: Int = Loot.oneIn(chance)
    /** 按最低的概率大约几只出一件 */
    def oneInAtMost: Int = Loot.oneIn(lowest)
    def isBook: Boolean = item.kind match
      case ItemKind.Book(_, _) => true
      case _                   => false

  object Loot:
    private def oneIn(p: Double): Int = math.max(1, math.round(1 / p).toInt)

  /** 按 Shelves 整理全部栏目 */
  def build(c: Catalog): List[Section] =
    Shelves.map(shelf => Section(shelf.label, entries(c, shelf.maps, shelf.monsters)))

  /** 这些图里刷的怪：守卫不算；boss 在前，其余按等级从高到低 */
  def entries(c: Catalog, maps: List[MapId], pick: MonsterPick): List[Entry] =
    val order  = maps.zipWithIndex.toMap
    val spawns = maps.flatMap(mir.tuning.Tuning.current.spawns.on(_))
    val byMonster = spawns.groupBy(_.monster).toList.flatMap { (name, ss) =>
      c.monster(name).filterNot(_.isGuard).map(d => d -> ss)
    }
    val picked = pick match
      case MonsterPick.All    => byMonster
      case MonsterPick.Bosses => byMonster.filter((d, _) => Rates.rankOf(d.name) == MonsterRank.Boss)
    picked
      .map((d, ss) => entry(c, d, ss.sortBy(s => order(s.map))))
      .sortBy(e => (e.rank != MonsterRank.Boss, -e.stats.level, e.name.value))

  private def entry(c: Catalog, d: MonsterDef, spawns: List[SpawnDef]): Entry =
    val behavior = d.behavior
    Entry(d, c.displayName(d.name), Rates.rankOf(d.name), body(d, behavior), behavior, haunts(c, spawns), loot(c, d, spawns.map(_.map).distinct))

  def body(d: MonsterDef, b: Behavior): Body =
    val walks = !b.rooted && d.walkSpeed > 0
    Body(
      level = d.level,
      undead = SpellRules.kindOf(d) == mir.model.MonsterKind.Undead,
      hp = d.hp,
      attack = d.dc,
      ac = d.ac,
      mac = d.mac,
      hit = d.hit,
      agility = d.speed,
      walkMs = Option.when(walks)(d.walkSpeed),
      attackMs = d.attackSpeed,
      exp = Rates.killExp(d.exp, 1.0)
    )

  /** 每张图一条，按 spawns 里图的先后 */
  private def haunts(c: Catalog, spawns: List[SpawnDef]): List[Haunt] =
    spawns.map(_.map).distinct.flatMap { id =>
      c.map(id).map { m =>
        val here    = spawns.filter(_.map == id)
        val minutes = here.map(_.minutes)
        Haunt(m, here.map(_.count).sum, Span(minutes.min, minutes.max), spread(m, here))
      }
    }

  /** 半径盖住整张图（直径不小于图的短边）的算整图随机 */
  private def spread(m: MapDef, here: List[SpawnDef]): Spread =
    if here.exists(s => s.radius * 2 + 1 >= math.min(m.width, m.height)) then Spread.Anywhere
    else
      here.map(_.at).distinct match
        case List(one) => Spread.Around(one)
        case many      => Spread.Spots(many.size)

  /**
   * 装备和技能书（药、金币、杂物不列）：有档位的装备在前（高档在前），再其余装备、书，各自常见的在前。
   * maps 是这一栏里刷这种怪的图。
   */
  def loot(c: Catalog, d: MonsterDef, maps: List[MapId]): List[Loot] =
    // 多数图查出来是同一份（都走 * 行），同样的只算一次
    maps.map(m => mir.tuning.Tuning.current.drops.on(d.name, m)).distinct.flatMap(lootOf(c, _)).groupMap(_._1)(_._2).toList
      .map((i, ps) => Loot(i, GearTiers.of(i.name), ps.max, ps.min))
      .sortBy(l => (l.isBook, l.tier.fold(1)(_ => 0), -l.tier.fold(-1)(_.ordinal), -l.chance, l.item.name.value))

  /** 按这些行（一张图上查出来的）打死一只，列出的各件掉的概率 */
  private def lootOf(c: Catalog, on: List[mir.tuning.DropLine]): List[(ItemDef, Double)] =
    val lines = DropRules.rolls(on).filterNot(_.isGold)
    val rows  = lines.flatMap(l => c.item(l.item).map(l -> _))
    rows.zip(DropRules.keptOdds(rows))
      .collect { case ((_, i), p) if listed(i) && p > 0 => i -> p }
      .groupMap(_._1)(_._2)
      .toList
      .map((i, ps) => i -> (1 - ps.map(1 - _).product))

  /** 图鉴列的物品：装备（不含没有属性的照明物）和技能书 */
  private def listed(i: ItemDef): Boolean = i.kind match
    case ItemKind.Book(_, _) => true
    case ItemKind.Equip(_)   => List(i.ac, i.mac, i.dc, i.mc, i.sc).exists(s => s.lo != 0 || s.hi != 0) || i.requirement.value > 0
    case _                   => false
