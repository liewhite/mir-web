package mir.data

import mir.core.*

/**
 * NPC 做什么（数值表 npcs.tsv 的「功能」列写 label）：卖东西、仓库、武器升级、试炼房（#1515，本服加）、花钱进的场所（卧龙笔记 #1570、火龙将军 #1759，本服加）、
 * 行会管理员（#1603，原版比奇国王 TGuildOfficial）、雇佣兵头领（#1712，本服加）、赏金使者（#1723，本服加，悬赏和公告板）、
 * 赌桌（#1774，本服加，德州扑克）、交易所（#1776，本服加，各城一个）、理发师（#2095，本服加，花金币换发型）。对话框里有哪些按钮、按了做什么由代码按功能定。
 * greetingLines：开场白（连开头的「名字：」）最多占几行——对话框放 9 行，减去这种功能代码拼的按钮和说明最多占的行
 * （商店按裁缝铺连修理算、交易所按有待领金币算）；客户端 ClientSpec 对着 MerchantPanel.talk 核这个数（#1832）。
 */
enum MerchantService(val label: String, val greetingLines: Int):
  case Shop          extends MerchantService("商店", 2)
  case Storage       extends MerchantService("仓库", 5)
  case WeaponUpgrade extends MerchantService("武器升级", 7)
  case Trial         extends MerchantService("试炼", 6)
  case Manor         extends MerchantService("门票场所", 7)
  case Guild         extends MerchantService("行会", 5)
  case Hire          extends MerchantService("雇佣", 6)
  case Bounty        extends MerchantService("悬赏", 6)
  case Poker         extends MerchantService("赌桌", 4) // 4 档桌子（#2046 加超大桌）+ 离开占 5 行
  case Exchange      extends MerchantService("交易所", 6)
  case Barber        extends MerchantService("理发", 6)

/**
 * 开场白里的占位（npcs.tsv 写成 `{label}`，#1829）：由界面换成别的表里的数，免得文案和数值两处写。
 * 每个占位只属于一种功能（别的功能的 NPC 写了它，换表时报错）；换成什么见 mir.client.ui.MerchantPanel。
 */
enum TalkSlot(val label: String, val service: MerchantService):
  /** 花钱进的场所：manor.tsv 的介绍、门票金币、几级能进、限制（另起一行「里面不能随机传送、……。」，没有为空） */
  case VenueIntro  extends TalkSlot("场所介绍", MerchantService.Manor)
  case VenueFee    extends TalkSlot("门票", MerchantService.Manor)
  case VenueLevel  extends TalkSlot("进场等级", MerchantService.Manor)
  case VenueRules  extends TalkSlot("场所规矩", MerchantService.Manor)
  /** 行会：建会交的物品、金币，行会战的金币、分钟（guild.tsv） */
  case GuildItem   extends TalkSlot("建会物品", MerchantService.Guild)
  case GuildGold   extends TalkSlot("建会金币", MerchantService.Guild)
  case WarGold     extends TalkSlot("行会战金币", MerchantService.Guild)
  case WarMinutes  extends TalkSlot("行会战分钟", MerchantService.Guild)
  /** 雇佣：开了哪几档、能雇多久、最多几个 */
  case HireTiers   extends TalkSlot("雇佣档次", MerchantService.Hire)
  case HireTerms   extends TalkSlot("雇佣时长", MerchantService.Hire)
  case HireMax     extends TalkSlot("雇佣上限", MerchantService.Hire)
  /** 赌桌：凑够几人开局 */
  case PokerQuorum extends TalkSlot("开局人数", MerchantService.Poker)
  /** 交易所：手续费、挂单时长那一句 */
  case LotRules    extends TalkSlot("交易所规矩", MerchantService.Exchange)
  /** 试炼：门票交几件装备、打赢得什么、会不会掉高一档、房里能不能喝药 */
  case TrialPieces extends TalkSlot("门票件数", MerchantService.Trial)
  case TrialPrize  extends TalkSlot("试炼奖励", MerchantService.Trial)
  case TrialHigher extends TalkSlot("高档提示", MerchantService.Trial)
  case TrialDrugs  extends TalkSlot("房里用药", MerchantService.Trial)

/** 开场白（npcs.tsv 的一格，#1829）：一段段原文和占位，「\」照原版 NPC 脚本是换行，原样留在原文里。 */
final case class Greeting(parts: List[Greeting.Part]):
  /** 用 fill 换掉占位后的话 */
  def render(fill: TalkSlot => String): String = parts.map {
    case Greeting.Part.Text(s) => s
    case Greeting.Part.Slot(t) => fill(t)
  }.mkString

  def slots: List[TalkSlot] = parts.collect { case Greeting.Part.Slot(t) => t }

  /** 拼上开头的「名字：」后最多占几行：原文里的「\\」各换一行，占位最多换几行由 breaks 给（占位的内容在别的表里） */
  def maxLines(breaks: TalkSlot => Int): Int = 1 + parts.map {
    case Greeting.Part.Text(s) => Greeting.breaksIn(s)
    case Greeting.Part.Slot(t) => breaks(t)
  }.sum

object Greeting:
  enum Part:
    case Text(s: String)
    case Slot(t: TalkSlot)

  private val SlotRe = "\\{([^{}]*)\\}".r

  /** 一段话里换几行（「\\」照原版 NPC 脚本是换行） */
  def breaksIn(s: String): Int = s.count(_ == '\\')

  /** 读一格：占位要是 service 认得的；不认得的、属于别的功能的、花括号没配对的都列出来。 */
  def parse(raw: String, service: MerchantService): Either[List[String], Greeting] =
    val found = SlotRe.findAllMatchIn(raw).toList
    val bad = found.flatMap { m =>
      TalkSlot.values.find(_.label == m.group(1)) match
        case None                                => List(s"不认得的占位「{${m.group(1)}}」")
        case Some(t) if t.service != service     => List(s"占位「{${t.label}}」是${t.service.label}的，${service.label}用不了")
        case Some(_)                             => Nil
    }
    val stray = Option.when(SlotRe.replaceAllIn(raw, "").exists(c => c == '{' || c == '}'))("花括号没配对")
    val parts = found.foldLeft((List.empty[Part], 0)) { case ((acc, last), m) =>
      val text = Option.when(m.start > last)(Part.Text(raw.substring(last, m.start))).toList
      (acc ++ text ++ TalkSlot.values.find(_.label == m.group(1)).map(Part.Slot(_)).toList, m.end)
    }
    val tail = Option.when(parts._2 < raw.length)(Part.Text(raw.substring(parts._2))).toList
    if bad.nonEmpty || stray.nonEmpty then Left(bad ++ stray.toList) else Right(Greeting(parts._1 ++ tail))

/**
 * 一个 NPC（数值表 npcs.tsv 的一行，#1829）：站在哪、长什么样、做什么、开场白。按「地图 + 名字」认（ref）。
 * 商店卖的货在游戏数据里（ShopGoods，Catalog.goods 按 ref 查）。会不会强化装备见 mir.rules.Forge.offeredBy（哪些商店算铁匠铺在 economy.tsv，#1582、#1661）。
 */
final case class MerchantDef(
    map: MapId,
    x: Int,
    y: Int,
    name: String,
    /** 头顶、对话框、地图上写的名字（npcs.tsv「显示名」，#1832）；None 写 name。认 NPC 只用 name */
    shown: Option[String],
    appearance: Int,
    service: MerchantService,
    /** 收购哪些种类（StdMode）的物品；空 = 什么都收（只有商店写） */
    itemModes: List[Int],
    greeting: Greeting
):
  def at: Cell          = Cell(x, y)
  def ref: MerchantRef = MerchantRef(map, name)
  /** 给玩家看的名字 */
  def title: String    = shown.getOrElse(name)
