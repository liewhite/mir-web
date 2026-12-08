package mir.client.ui

import mir.model.MonsterRank
import mir.data.{Behavior, Extra, Hiding, Strike, Venom, Ward}
import mir.rules.Bestiary.{Entry, Haunt, Loot, Section, Spread}
import mir.tuning.MonsterAiParams as Ai

/**
 * 怪物图鉴（#1384）的文字：把 Bestiary 算好的数据写成玩家看的话，纯函数，不碰画布。
 * 数字都来自 Bestiary（数据表 + 本服规则），这里不抄公式。
 */
object BestiaryText:
  /** 一万只以上才出一件的不列（多是 boss 表里被每只 10 件的上限挤掉的低级货；有档位的装备最稀有约 4500 只一件），末尾说一句有几件 */
  val RareCutoff = 10_000

  /** 列表里的名字：同一栏里有两种怪显示名相同（数据表的变种，如未知暗殿的弱沃玛教主「沃玛教主1」），变种的加「（变种）」 */
  def label(section: Section, e: Entry): String =
    val twin = section.entries.exists(o => (o ne e) && o.name == e.name)
    if twin && e.monster.name != e.name then s"${e.name.value}（变种）" else e.name.value

  /** 左栏：身板、出招、本领、刷新 */
  def profile(section: Section, e: Entry): List[Line] =
    val b = e.stats
    val tags = List(
      Option.when(e.rank == MonsterRank.Boss)("boss"),
      Option.when(b.undead)("不死系")
    ).flatten
    val head = Line(s"${label(section, e)}  ${b.level} 级${tags.map(t => s"  $t").mkString}", Tint.Title)
    val walk = b.walkMs.fold("不走动")(ms => s"走一格 ${secs(ms)} 秒")
    List(
      head,
      Line(s"血 ${b.hp}　攻击 ${span(b.attack.lo, b.attack.hi)}"),
      Line(s"防御 ${span(b.ac.lo, b.ac.hi)}　魔防 ${span(b.mac.lo, b.mac.hi)}"),
      Line(s"准确 ${b.hit}　敏捷 ${b.agility}"),
      Line(s"$walk　出手间隔 ${secs(b.attackMs)} 秒"),
      Line(s"经验 ${b.exp.value}", Tint.Good),
      Line(s"出招：${strike(e.behavior.strike)}")
    ) ++ (traits(e.behavior) ++ wards(e.monster.wards)).map(t => Line(t, Tint.Dim)) ++
      (Line("刷新", Tint.Gold) :: e.haunts.map(h => Line(haunt(h))))

  /** 右栏：掉的装备和书 */
  def loot(e: Entry): List[Line] =
    val (shown, rare) = e.loot.partition(_.oneIn <= RareCutoff)
    val head = Line("掉落（打死一只）", Tint.Gold)
    val body =
      if shown.isEmpty then List(Line("不掉装备和书", Tint.Dim))
      else shown.map(l => Line(s"${l.item.name.value}${tier(l)}　${odds(l)}", if l.tier.isDefined then Tint.Special else Tint.Plain))
    val foot = List(
      Option.when(rare.nonEmpty)(Line(s"另有 ${rare.size} 件一万只以上才出一件，不列", Tint.Dim)),
      Option.when(shown.exists(spread))(Line("同种怪在这一栏几张图上的爆率不一样，所以是个范围", Tint.Dim)),
      Option.when(shown.nonEmpty)(Line(s"按本服爆率表，已算每只最多 ${mir.rules.Rates.maxDropsPerKill} 件", Tint.Dim))
    ).flatten
    head :: body ++ foot

  private def tier(l: Loot): String = l.tier.fold(if l.isBook then "（书）" else "")(t => s"［${t.label}］")

  private def odds(l: Loot): String =
    if spread(l) then s"约 ${l.oneIn}-${l.oneInAtMost} 只出一件"
    else if l.oneIn <= 1 then "每只都掉"
    else s"约 ${l.oneIn} 只出一件"

  /** 这一栏里各图的掉率不同，几只出一件是个范围 */
  private def spread(l: Loot): Boolean = l.oneIn != l.oneInAtMost

  private def haunt(h: Haunt): String =
    val where = h.spread match
      case Spread.Anywhere   => "整图随机"
      case Spread.Around(at) => s"(${at.x},${at.y}) 附近"
      case Spread.Spots(n)   => s"$n 处"
    val every = if h.minutes.lo == h.minutes.hi then s"${h.minutes.lo}" else s"${h.minutes.lo}-${h.minutes.hi}"
    s"${h.map.title} $where　${h.count} 只　每 $every 分钟补满"

  /** 出招方式（照 MonsterAi 的结算：物理扣防御、魔法扣魔防） */
  def strike(s: Strike): String = s match
    case Strike.Melee                => "贴身物理攻击"
    case Strike.Split(p) if p <= 0   => "贴身魔法攻击"
    case Strike.Split(_)             => "贴身攻击，一半物理一半魔法"
    case Strike.Magic                => "贴身魔法攻击"
    case Strike.Gas                  => "贴身喷毒气（魔法），可能麻痹"
    case Strike.Spit(poison)         => s"朝前方 ${ai(Ai.spitReach)} 格喷（魔法）" + (if poison then "，可能中绿毒" else "")
    case Strike.Hold                 => "不出手"
    case Strike.Missile(r, _, poison) => s"远程 $r 格（物理）" + (if poison then "，可能中绿毒" else "")
    case Strike.Lightning            => s"放 ${ai(Ai.boltLength)} 格电光（魔法），一条线上都挨打"
    case Strike.Area(r, venom, _)    => s"打周围 ${r - 1} 格内所有人（魔法）" + venom.fold("") {
        case Venom.Green => "，可能中毒、麻痹"
        case Venom.Red   => "，可能中红毒（挨打加深）"
      }
    case Strike.Bolt(r, _, splash, power) =>
      s"远程 ${r - 1} 格内放魔法" + (if splash > 0 then s"，打目标和他身边 $splash 格的人" else "，只打一个") +
        (if power != 1.0 then s"，威力是攻击的 ${num(power * 100)}%" else "")
    case Strike.Mix(usual, rare, k, n) => s"${strike(usual)}；每次出手有 ${num(k * 100.0 / n)}% 改成：${strike(rare)}"
    case Strike.Explode              => "贴身自爆"
    case Strike.Warp                 => "瞬移过去砍"
    case Strike.Spawn(child, _)      => s"不攻击，放出${child.value}"

  /** 藏身、不主动、附加本领 */
  def traits(b: Behavior): List[String] =
    val hiding = b.hiding match
      case Hiding.Never           => None
      case Hiding.Burrow(_, _)    => Some("埋在地下，人走近才钻出")
      case Hiding.DigOut          => Some("埋在地下，人走近钻出后不再钻回")
      case Hiding.Centipede       => Some("埋在地下，人走近钻出，钻出时回满血")
      case Hiding.Statue(all)     => Some("石像，人走近才醒" + (if all then "，附近的石像一起醒" else ""))
    val passive = Option.when(b.passive)("不主动打人")
    val extras = b.extras.flatMap {
      case Extra.Revive           => Some(s"死后可能原地复活（每复活一次血上限 ÷${ai(Ai.reviveHpDiv)}、经验 ×${num(ai(Ai.reviveExpFactor))}）")
      case Extra.SummonZuma       => Some(s"血每掉 ${num(100.0 / ai(Ai.zumaHpSteps))}% 召一批祖玛怪")
      case Extra.CowKing          => Some("被围住时瞬移到目标身后，血越少越狂暴")
      case Extra.Shapeshift(_)    => None
    }
    hiding.toList ++ passive ++ extras

  /** 免疫（怪物表「免疫」列，#1759） */
  def wards(ws: Set[Ward]): List[String] =
    Option.when(ws.nonEmpty)(s"${Ward.values.filter(ws).map(_.label).mkString("、")}对它无效").toList

  /** 怪物行为表 monster-ai.tsv 的当前值（换表后图鉴跟着变） */
  private def ai[A](k: Ai.Key[A]): A = mir.tuning.Tuning.current.monsterAi(k)

  /** 最多一位小数，去掉多余的 0（0.5、20、33.3） */
  private def num(x: Double): String =
    BigDecimal(x).setScale(1, BigDecimal.RoundingMode.HALF_UP).bigDecimal.stripTrailingZeros.toPlainString

  private def span(lo: Int, hi: Int): String = if lo == hi then lo.toString else s"$lo-$hi"

  /** 毫秒 → 秒，最多两位小数 */
  private def secs(ms: Int): String =
    BigDecimal(ms / 1000.0).setScale(2, BigDecimal.RoundingMode.HALF_UP).bigDecimal.stripTrailingZeros.toPlainString
