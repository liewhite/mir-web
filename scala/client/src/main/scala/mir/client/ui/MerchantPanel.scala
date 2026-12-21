package mir.client.ui

import mir.client.input.Pt
import mir.core.*
import mir.data.{ItemDef, ItemKind, MerchantDef, MerchantService, TalkSlot}
import mir.model.{EquipSlot, GearTier, ItemInstance, ItemPlace, Job, RepairKind}
import mir.protocol.{ExchangeView, GameCmd, LotView, StorageAccess, Tone}
import mir.tuning.UpgradeStat
import mir.rules.{Barber, Barter, BountyRules, ExchangeRules, Charges, DressSwap, Durability, GuildRules, HireRules, ManorRules, Pricing, Purchase, RandomUpgrade, Repair, TrialRules, Forge}

/**
 * 商人对话的哪一页：说话、买、卖、修理（#1411）、裁缝铺给衣服换性别（#1703）（仓库 NPC 的存取 #1961 起在仓库窗 StorageWindow）；
 * 交易所（#1776）的购买（Market）、我的挂单（MyLots）、挂单出售（Consign）；理发师挑发型（Hair，#2095）。
 */
enum MerchantMode:
  case Talk, Buy, Sell, Swap, Market, MyLots, Consign
  /** 理发师（#2095）挑发型 */
  case Hair
  case Fix(kind: RepairKind)

/**
 * 商人（照 FState.pas DMerchantDlg / DMenuDlg / DSellDlg）：
 * 对话框里点「购买 / 出售」，买在物品列表（ItemList）里双击（手机点一下弹菜单），再问买几个；
 * 卖把物品放进出售框再点确定（手机在包裹里点物品选「卖出」）。全部发指令给服务端。
 * 仓库 NPC 的「打开仓库」（#1961）打开和随身仓库同一个仓库窗（StorageWindow，带分页），不在这里存取。
 * 修理（#1411，原版 dmRepair）同样用这个框：放进去显示修理费，点确定修；身上穿着的也能放。
 * 手机在包裹或装备里点物品选「修理」。强化武器（#1661）直接强化手上拿的武器：先选属性，再看确认框。
 * 裁缝铺换性别（#1703）也用这个框：放进衣服显示价钱，点确定换；手机在包裹里点衣服选「换成…」。
 * 交易所（#1776）：购买、我的挂单用物品列表（对话框里是分类、搜索、排序的链接，在页面上筛），挂单出售用出售框（手机在包裹里点物品选「挂到交易所」），
 * 再问个数、总价，弹确认框；买、撤回也先弹确认框。在卖的列表由服务端发（ExchangeView），打开这几页、做完一件事都会收到新的。
 */
final class MerchantPanel(ui: ClassicUi) extends Window:
  import MerchantPanel.*
  import ui.{catalog, g}

  /** 开着哪个 NPC 的对话框：defn 现查生效的 NPC 表（#1829：换表后开场白等当场变），表里已没有它时用打开时的那行 */
  private final case class Session(npc: ActorId, opened: MerchantDef):
    def defn: MerchantDef = catalog.merchant(opened.ref).getOrElse(opened)

  private var session   = Option.empty[Session]
  private var mode      = MerchantMode.Talk
  private val list      = ItemList(ui)
  /** 出售/保管框里放着的物品（只是界面状态，物品还在包裹里） */
  private var sellSpot  = Option.empty[Hand]
  private var links     = List.empty[(Rect, String)]
  /** 交易所：服务端最近发来的在卖列表（没收到为空）、购买页的筛选 */
  private var market    = Option.empty[ExchangeView]
  private var filter    = LotFilter()

  def isOpen: Boolean = session.isDefined

  /** 出售/保管框里放的是这一格的东西（包裹里就不画它）。 */
  def holds(place: ItemPlace): Boolean = sellSpot.exists(_.from == place)

  /** 开着商店的出售页（这时包裹里的物品用商店的「卖出」，不再另列随时出售） */
  def selling: Boolean = session.isDefined && mode == MerchantMode.Sell

  def open(npc: ActorId, d: MerchantDef): Unit =
    session = Some(Session(npc, d))
    mode = MerchantMode.Talk
    list.reset()
    sellSpot = None
    market = None
    if d.service == MerchantService.Exchange then ui.send(GameCmd.ExchangeOpen(npc))

  /** 服务端发来交易所的在卖列表（#1776） */
  def exchangeArrived(v: ExchangeView): Unit =
    if session.exists(_.defn.service == MerchantService.Exchange) then market = Some(v)

  def close(): Unit =
    session = None
    sellSpot = None

  private def origin: Pt = Pt(ui.safe.left, 0)

  /** 对话框的字：说话页是 MerchantPanel.talk（交易所的另外几页另拼）。一行一段（「\\」换行）。 */
  private def text(d: MerchantDef): String = (d.service, mode) match
    case (MerchantService.Exchange, MerchantMode.Market)  => ExchangeInfo.browse(d.title, market, filter, shownLots.size)
    case (MerchantService.Exchange, MerchantMode.MyLots)  => ExchangeInfo.mine(d.title, market, ui.me.fold("")(_.name))
    case (MerchantService.Exchange, MerchantMode.Consign) => ExchangeInfo.sell(d.title, ui.touch)
    case _                                               => talk(d, market)

  def draw(m: Me): Unit = session.foreach { s =>
    // NPC 不在视野里了（走远、换图）：关掉
    if !ui.client.view.actors.contains(s.npc) then close()
    else
      sellSpot = sellSpot.filter(Hand.valid(m.view, _))
      val o = origin
      ui.area(Rect(o.x, o.y, 416, 176))
      g.img(Gfx.Main, 384, o.x, o.y)
      links = Nil
      text(s.defn).split("\\\\").zipWithIndex.foreach { (raw, li) =>
        val ly = o.y + 20 + li * 16
        val sx = LinkRe.findAllMatchIn(raw).foldLeft((o.x + 30, 0)) { case ((sx, last), mt) =>
          val before = raw.substring(last, mt.start)
          val x1     = sx + (if before.nonEmpty then g.textW(before, sx, ly, "#fff", bold = true) else 0)
          val label  = mt.group(1)
          val cmd    = mt.group(2)
          val w      = g.textW(label, x1, ly, if lit(cmd) then "#f00" else "#ff0", bold = true)
          g.rect(x1, ly + 13, w, 1, "#ff0")
          links = (Rect(x1, ly, w, 14), cmd) :: links
          (x1 + w, mt.end)
        }
        val rest = raw.substring(sx._2)
        if rest.nonEmpty then g.text(rest, sx._1, ly, "#fff", bold = true)
      }
      links.foreach((r, cmd) => ui.hit(r)(runLink(cmd)))
      ui.button(Button(Rect(o.x + 399, o.y + 1, 16, 23), () => close(), img = Some(64)))
      mode match
        case MerchantMode.Buy | MerchantMode.Market | MerchantMode.MyLots => drawMenu(m, s)
        case MerchantMode.Sell | MerchantMode.Fix(_) | MerchantMode.Swap | MerchantMode.Consign => drawSell(m, s, o)
        case MerchantMode.Hair                       => BarberPicker.draw(ui, m, listOrigin.x, listOrigin.y, () => mode = MerchantMode.Talk, hairConfirm(s, _))
        case MerchantMode.Talk                       => ()
  }

  private def modeOf(cmd: String): Option[MerchantMode] = cmd match
    case "@buy"      => Some(MerchantMode.Buy)
    case "@sell"     => Some(MerchantMode.Sell)
    case "@repair"   => Some(MerchantMode.Fix(RepairKind.Normal))
    case "@s_repair" => Some(MerchantMode.Fix(RepairKind.Special))
    case SwapLink    => Some(MerchantMode.Swap)
    case ExchangeInfo.BuyLink  => Some(MerchantMode.Market)
    case ExchangeInfo.MineLink => Some(MerchantMode.MyLots)
    case ExchangeInfo.SellLink => Some(MerchantMode.Consign)
    case HairLink    => Some(MerchantMode.Hair)
    case _           => None

  /** 对话里的链接画成红字（选中）：当前这一页，交易所购买页里选着的分类 */
  private def lit(cmd: String): Boolean =
    modeOf(cmd).contains(mode) || (mode == MerchantMode.Market && ExchangeInfo.shelfOf(cmd).contains(filter.shelf))


  private def runLink(cmd: String): Unit =
    sellSpot = None
    list.reset()
    modeOf(cmd) match
      case None if ExchangeInfo.shelfOf(cmd).isDefined => ExchangeInfo.shelfOf(cmd).foreach(sh => filter = filter.copy(shelf = sh))
      case None if cmd == ExchangeInfo.FindLink =>
        ui.ask("搜索物品名（留空看全部）", filter.query) { q =>
          filter = filter.copy(query = q.trim)
          list.reset()
        }
      case None if cmd == ExchangeInfo.ClearLink => filter = filter.copy(query = "")
      case None if cmd == ExchangeInfo.SortLink  => filter = filter.copy(sort = filter.sort.next)
      case None if cmd == StorageLink => session.foreach(s => ui.openStorage(StorageAccess.AtNpc(s.npc)))
      case None if cmd == "@forge" => session.foreach(forgeHand)
      case None if cmd == "@buildguild" =>
        session.foreach(s => ui.ask("建立行会：输入行会名（建好不能改）", "")(n => ui.send(GameCmd.FoundGuild(s.npc, n))))
      case None if cmd == "@guildwar" =>
        session.foreach(s => ui.ask("申请行会战：输入对方的行会名", "")(n => ui.send(GameCmd.DeclareWar(s.npc, n))))
      case None if cmd == "@manor" =>
        session.foreach(s => ui.send(GameCmd.EnterManor(s.npc)))
        close()
      case None if cmd == BoardLink =>
        session.foreach(s => ui.send(GameCmd.ViewBounties(s.npc)))
      case None if cmd.startsWith(BountyLink) =>
        cmd.stripPrefix(BountyLink).toIntOption.flatMap(GearTier.values.lift).foreach(t => session.foreach(bounty(_, t)))
      case None if cmd.startsWith(BarterLink) =>
        for
          s <- session
          o <- cmd.stripPrefix(BarterLink).toIntOption.flatMap(Barter.offers(s.defn.name).lift)
        do ui.send(GameCmd.Barter(s.npc, o.give, o.get))
      case None if cmd.startsWith(HireLink) =>
        cmd.stripPrefix(HireLink).toIntOption.flatMap(GearTier.values.lift).foreach(t => session.foreach(hire(_, t)))
      case None if cmd.startsWith(PokerLink) =>
        cmd.stripPrefix(PokerLink).toIntOption.flatMap(PokerInfo.stakes.lift).foreach(st => session.foreach(poker(_, st)))
      case None if cmd.startsWith(TrialLink) =>
        cmd.stripPrefix(TrialLink).toIntOption.flatMap(GearTier.values.lift).foreach(t => session.foreach(trial(_, t)))
      case None => close()
      case Some(md) =>
        mode = md
        // 交易所的购买、我的挂单：每次进来取一份最新的
        if md == MerchantMode.Market || md == MerchantMode.MyLots then session.foreach(s => ui.send(GameCmd.ExchangeOpen(s.npc)))
        if ui.touch then
          md match
            case MerchantMode.Sell  => ui.message("点包裹里的物品，选「卖出」")
            case MerchantMode.Fix(k) => ui.message(s"点包裹里或身上的装备，选「${k.label}」")
            case MerchantMode.Swap  => ui.message("点包裹里的衣服，选「换成…」（身上穿着的先脱下来）")
            case MerchantMode.Consign => ui.message("点包裹里的物品，选「挂到交易所」")
            case _                  => ()

  /** 理发师（#2095）：点了一款，不能换（已是这款、钱不够）就提示原因，否则弹确认框写价钱，点「确定换」才发（带上看到的价钱） */
  private def hairConfirm(s: Session, st: mir.tuning.Hairstyle): Unit = ui.me.foreach { m =>
    Barber.check(st.id, m.hair, m.stats.gold) match
      case Left(why) => ui.message(why, Tone.Bad)
      case Right(ok) =>
        val lines = List(Line(s"换成${ok.name}", Tint.Title), Line(s"花费 ${Gfx.gold(ok.price.value.toLong)} 金币，当场换上", Tint.Plain))
        val go    = MenuAction("确定换", () => ui.send(GameCmd.ChangeHair(s.npc, ok.id, ok.price.value.toInt)))
        ui.itemMenu.show(ItemMenu(lines, List(go, MenuAction("取消", () => ())), dialogRect))
  }

  /** 强化手上的武器（#1661，用户 12-04 20:44 定不用另选）：没拿武器就提示 */
  private def forgeHand(s: Session): Unit = ui.me.foreach { m =>
    m.view.worn.get(EquipSlot.Weapon).fold(ui.message(Forge.NoWeapon, Tone.Bad))(forgePick(s, _))
  }

  /** 强化（#1661）第一步：列出各项属性的成功率和金币，点一项进确认框。 */
  private def forgePick(s: Session, it: ItemInstance): Unit = ui.me.foreach { m =>
    val lines = ForgeInfo.pickLines(catalog, m.view, it)
    val picks = UpgradeStat.values.toList.map(st => MenuAction(st.label, () => forgeConfirm(s, it.uid, st)))
    ui.itemMenu.show(ItemMenu(lines, picks :+ MenuAction("取消", () => ()), Rect(origin.x, origin.y, 416, 176)))
  }

  /** 强化第二步：确认框列出会收走的首饰、金币和成功率，点「确定强化」才发；「返回」回去重选属性。 */
  private def forgeConfirm(s: Session, uid: ItemUid, st: UpgradeStat): Unit = ui.me.foreach { m =>
    m.view.worn.get(EquipSlot.Weapon).filter(_.uid == uid) match
      case None => ui.message("手上的武器换了", Tone.Bad)
      case Some(it) =>
        val (lines, quote) = ForgeInfo.confirm(catalog, m.view, m.stats.gold.value, it, st)
        val go   = quote.map(q => MenuAction("确定强化", () => ui.send(GameCmd.Forge(s.npc, uid, st, q.uids, q.gold, q.chance, q.back))))
        val back = MenuAction("返回", () => forgePick(s, it))
        ui.itemMenu.show(ItemMenu(lines, go.toList ++ List(back, MenuAction("取消", () => ())), Rect(origin.x, origin.y, 416, 176)))
  }

  /** 试炼使者（#1515）：选了一档，弹确认框列门票、会收走的装备、奖励，下面三个键选对手职业；门票不够只有「取消」。 */
  private def trial(s: Session, tier: GearTier): Unit = ui.me.foreach { m =>
    val (lines, jewels) = TrialInfo(catalog, m.view, m.stats.gold, m.sex, tier)
    val go = jewels.toList.flatMap(js => Job.values.toList.map(j => MenuAction(s"挑战${j.label}", () => ui.send(GameCmd.EnterTrial(s.npc, tier, j, js)))))
    ui.itemMenu.show(ItemMenu(lines, go :+ MenuAction("取消", () => ()), Rect(origin.x, origin.y, 416, 176)))
  }

  /**
   * 雇佣兵头领（#1712）：选了一档，弹框列每小时价钱、各职业的打法和规矩，下面每个时长一个键（写总价，#1744）；满了只有「取消」。
   * 选了时长再选职业（hireJob）。
   */
  private def hire(s: Session, tier: GearTier): Unit = ui.me.foreach { m =>
    val (lines, terms) = HireInfo(m.view.status.hirelings.size, tier)
    // 总价超过金币上限的时长照列（表里写了），按钮标出来免得以为只是自己钱不够（#1747）
    val go = terms.map { (minutes, cost) =>
      val price = if HireRules.overCap(cost) then "超过金币上限" else HireInfo.money(cost)
      MenuAction(s"${HireRules.termText(minutes)} $price", () => hireJob(s, tier, minutes))
    }
    ui.itemMenu.show(ItemMenu(lines, go :+ MenuAction("取消", () => ()), Rect(origin.x, origin.y, 416, 176)))
  }

  /** 雇佣兵选了时长：写总价，钱够下面三个键选职业；钱不够（含超过金币上限）写金币不足、只有「返回」「取消」。 */
  private def hireJob(s: Session, tier: GearTier, minutes: Int): Unit = ui.me.foreach { m =>
    val (lines, cost) = HireInfo.term(m.stats.gold, tier, minutes)
    val go   = cost.toList.flatMap(c => Job.values.toList.map(j => MenuAction(s"雇${j.label}", () => ui.send(GameCmd.Hire(s.npc, tier, j, minutes, c)))))
    val back = MenuAction("返回", () => hire(s, tier))
    ui.itemMenu.show(ItemMenu(lines, go ++ List(back, MenuAction("取消", () => ())), Rect(origin.x, origin.y, 416, 176)))
  }

  /**
   * 赏金使者（#1723）：选了一档，先问目标的角色名，再弹确认框列这一档的说明和规矩、选职业，最后选个数（金币不够的不列）。
   * 目标在不在、几级、身上满没满由服务端查。
   */
  private def bounty(s: Session, tier: GearTier): Unit =
    ui.ask(s"悬赏（${tier.label}档猎人）：输入要追杀的角色名", "")(name => bountyJob(s, tier, name.trim))

  private def bountyJob(s: Session, tier: GearTier, target: String): Unit =
    val go = if BountyRules.open(tier).isRight then Job.values.toList.map(j => MenuAction(s"派${j.label}", () => bountyCount(s, tier, j, target))) else Nil
    ui.itemMenu.show(ItemMenu(BountyInfo.tierLines(tier, target), go :+ MenuAction("取消", () => ()), Rect(origin.x, origin.y, 416, 176)))

  private def bountyCount(s: Session, tier: GearTier, job: Job, target: String): Unit = ui.me.foreach { m =>
    val gold = m.stats.gold
    val go   = BountyInfo.counts(tier, gold).map((n, cost) => MenuAction(s"$n 个 ${TrialInfo.wan(cost)}", () => ui.send(GameCmd.Bounty(s.npc, target, tier, job, n, cost.toInt))))
    val back = MenuAction("返回", () => bountyJob(s, tier, target))
    ui.itemMenu.show(ItemMenu(BountyInfo.countLines(tier, job, target, gold), go ++ List(back, MenuAction("取消", () => ())), Rect(origin.x, origin.y, 416, 176)))
  }

  /**
   * 赌桌（#1774）：选了一档，弹框写盲注、带入范围和规矩，下面几个键选带入多少（最少、一半、最多，都不超过身上的金币）和「自己填」；
   * 钱不够最少带入只有「取消」。
   */
  private def poker(s: Session, st: mir.tuning.PokerStake): Unit = ui.me.foreach { m =>
    val (lines, amounts) = PokerInfo.buyIns(st, m.stats.gold)
    val sit  = (n: Long) => ui.send(GameCmd.PokerSit(s.npc, st.name, n))
    val go   = amounts.map(n => MenuAction(s"带入 ${PokerInfo.money(n)}（付 ${PokerInfo.money(st.cost(n))}）", () => sit(n)))
    val own  = Option.when(amounts.nonEmpty)(MenuAction("自己填", () =>
      ui.ask(s"${st.name}带入多少金币（${st.minBuyIn} 到 ${st.maxBuyIn}，另付 ${PokerInfo.pct(st)} 抽水）", amounts.last.toString)(t => t.trim.replace(",", "").toLongOption.fold(ui.message("要填一个数", Tone.Bad))(sit))
    ))
    ui.itemMenu.show(ItemMenu(lines, go ++ own.toList :+ MenuAction("取消", () => ()), Rect(origin.x, origin.y, 416, 176)))
  }

  // ---------------- 物品列表（买、交易所） ----------------

  private def listOrigin: Pt = Pt(origin.x, origin.y + 176)

  private def rows(m: Me, s: Session): Vector[MenuRow] = mode match
    case MerchantMode.Market  => shownLots.toVector.flatMap(l => lotRow(m, s, l, if l.seller == m.name then "（我的）" else l.seller))
    case MerchantMode.MyLots  =>
      val now = ui.client.serverNow
      market.toVector.flatMap(_.lots).filter(_.seller == m.name).flatMap(l => lotRow(m, s, l, ExchangeInfo.leftText(l, now)))
    case _ =>
      catalog.goods(s.defn.ref).toVector.flatMap { gd =>
        catalog.item(gd.name).map { d =>
          val dura = d.kind match
            case ItemKind.Amulet(_) => s"${Charges.perPiece(d)} 次"
            case _                  => if d.dura > 100 then Durability.shown(d.dura).toString else "-"
          val price = s"${Pricing.buy(d)} 金币"
          MenuRow(d.name.value, price, dura, d, None, MenuAction(s"购买 $price", () => buy(m, s, d)))
        }
      }

  /**
   * 买（#1304）：弹数量框问买几个（默认 1，最多 = 金币、格子、一次上限取小）；只买得了 1 个就直接买，
   * 一个也买不了就提示原因（和服务端同一套 Purchase 规则）。
   */
  private def buy(m: Me, s: Session, d: ItemDef): Unit =
    val gold = m.stats.gold
    val send = (n: Int) => ui.send(GameCmd.Buy(s.npc, d.name, n))
    Purchase.most(d, gold, m.view.belt, m.view.bag) match
      case 0 => Purchase.refusal(d, 1, gold, m.view.belt, m.view.bag).foreach(ui.message(_, Tone.Bad))
      case 1 => send(1)
      case most =>
        ui.itemMenu.close()
        ui.quantity.show(QuantityAsk(s"购买 ${d.name.value}", most, n => Some(s"共 ${Purchase.cost(d, n)} 金币"), send, start = Some(1), maxLabel = "最多"))

  // ---------------- 交易所（#1776） ----------------

  /** 购买页筛出来的（按筛选排好） */
  private def shownLots: List[LotView] = market.fold(Nil)(v => filter(catalog, v.lots))

  /** 列表一行：名字（一叠带个数、装备带极品）、标价、第二列；自己挂的点了是撤回，别人的是购买 */
  private def lotRow(m: Me, s: Session, l: LotView, col2: String): Option[MenuRow] =
    catalog.item(l.item.name).map { d =>
      val act =
        if l.seller == m.name then MenuAction("撤回", () => withdrawLot(s, l))
        else MenuAction(s"购买 ${ExchangeInfo.money(l.price.toLong)} 金币", () => buyLot(s, l))
      MenuRow(ExchangeRules.label(l.item), ExchangeInfo.money(l.price.toLong), col2, d, Some(l.item), act)
    }

  private def dialogRect: Rect = Rect(origin.x, origin.y, 416, 176)

  /** 买一单：弹确认框（物品说明、卖家、标价），钱不够只有「取消」 */
  private def buyLot(s: Session, l: LotView): Unit = ui.me.foreach { m =>
    catalog.item(l.item.name).foreach { d =>
      val lines = ExchangeInfo.buyLines(Describe.itemLines(catalog, d, Some(l.item), m.job, m.stats, None), l, m.stats.gold)
      val go    = Option.when(m.stats.gold.value >= l.price)(MenuAction("确定购买", () => ui.send(GameCmd.ExchangeBuy(s.npc, l.id, l.price))))
      ui.itemMenu.show(ItemMenu(lines, go.toList :+ MenuAction("取消", () => ()), dialogRect))
    }
  }

  /** 撤回自己挂的一单（回包裹）：先确认 */
  private def withdrawLot(s: Session, l: LotView): Unit =
    val lines = List(Line(s"撤回 ${ExchangeRules.label(l.item)}", Tint.Title), Line("东西回到你的包裹（包裹满了撤不回）", Tint.Plain))
    ui.itemMenu.show(ItemMenu(lines, List(MenuAction("确定撤回", () => ui.send(GameCmd.ExchangeWithdraw(s.npc, l.id))), MenuAction("取消", () => ())), dialogRect))

  /** 挂单：一叠先问几个，再问总价，最后弹确认框（标价、手续费、实得、多久退回） */
  private def consign(s: Session, it: ItemInstance): Unit =
    if ui.deal.offers(it.uid) then ui.message("交易栏里的东西先拿回来再挂", Tone.Bad)
    else ui.askCount(it, s"挂卖 ${RandomUpgrade.shownName(it)}", _ => None, n => askPrice(s, it, n))

  private def askPrice(s: Session, it: ItemInstance, n: Int): Unit =
    ui.ask(s"挂卖 ${ExchangeRules.label(it.copy(count = n))}：输入总价（金币，可写 12万）", "") { raw =>
      ui.me.foreach { m =>
        val listed = market.fold(0)(_.lots.count(_.seller == m.name))
        ExchangeInfo.parsePrice(raw) match
          case None => ui.message("价钱要写数字，比如 50000 或 5万", Tone.Bad)
          case Some(price) =>
            ExchangeRules.refusal(price, n, it.count, listed) match
              case Some(why) => ui.message(why, Tone.Bad)
              case None =>
                val go = MenuAction("确定挂卖", () => ui.send(GameCmd.ExchangeList(s.npc, it.uid, n, price)))
                ui.itemMenu.show(ItemMenu(ExchangeInfo.listLines(it, n, price), List(go, MenuAction("取消", () => ())), dialogRect))
      }
    }

  private def drawMenu(m: Me, s: Session): Unit =
    val heads = mode match
      case MerchantMode.Market  => ListHeads(market.fold("在卖的")(_ => s"在卖的（${shownLots.size}）"), "价格", Some("卖家"))
      case MerchantMode.MyLots  => ListHeads("我的挂单", "价格", Some("剩余"))
      case _                    => ListHeads("物品列表", "价格", Some("持久"))
    val keep = mode == MerchantMode.Buy
    list.draw(m, listOrigin, heads, rows(m, s), keepOpen = keep, () => mode = MerchantMode.Talk)

  /** 电脑上鼠标停在物品列表某行：说明。 */
  override def hover(m: Me, p: Pt): Option[List[Line]] =
    for
      s <- session
      if mode == MerchantMode.Buy || mode == MerchantMode.Market || mode == MerchantMode.MyLots
      lines <- list.hover(m, p, listOrigin, rows(m, s))
    yield lines

  // ---------------- 出售框（出售、修理、换性别、挂卖） ----------------

  private def drawSell(m: Me, s: Session, o: Pt): Unit =
    val x = o.x + 260
    val y = o.y + 176
    ui.area(Rect(x, y, 140, 181))
    g.img(Gfx.Main, 392, x, y)
    val title = mode match
      case MerchantMode.Fix(k) => s"放入要${k.label}的物品"
      case MerchantMode.Swap   => "放入要换性别的衣服"
      case MerchantMode.Consign => "放入要挂卖的物品"
      case _                   => "放入要出售的物品"
    g.text(title, x + 12, y + 30)
    val spot = Rect(x + 27, y + 67, 61, 52)
    ui.itemHit(spot)(clickSpot())
    sellSpot.foreach { h =>
      val it = Hand.at(m.view, h.from).filter(_.uid == h.item.uid).getOrElse(h.item)
      catalog.item(it.name).foreach { d =>
        g.item(d.look, it.count, spot)
        mode match
          case MerchantMode.Consign => ()
          case MerchantMode.Fix(k) =>
            quote(s, k, it).fold(_ => g.text("修不了", x + 30, y + 128, "#f66"), c => g.text(s"$c 金币", x + 30, y + 128, "#ff0"))
          case MerchantMode.Swap =>
            DressSwap.quote(it).fold(_ => g.text("换不了", x + 30, y + 128, "#f66"), q => g.text(s"${TrialInfo.wan(q.gold.value.toLong)}金币", x + 30, y + 128, "#ff0"))
          case _ => g.text(s"${Pricing.sell(d, it.count)} 金币", x + 30, y + 128, "#ff0")
      }
    }
    ui.button(Button(Rect(x + 85, y + 150, 24, 13), () => confirm(s), img = Some(393), always = true))
    ui.button(Button(Rect(x + 115, y, 16, 23), () => { sellSpot = None; mode = MerchantMode.Talk }, img = Some(64)))

  /** 拿着物品点出售框：放进去（身上穿着的只有修理收）；空手点：拿回手上。 */
  private def clickSpot(): Unit = (ui.hand, sellSpot) match
    case (Some(Hand(ItemPlace.Worn(_), _)), _) if !repairing => ui.message("先把装备脱下来放进包裹", mir.protocol.Tone.Bad)
    case (Some(h), _) =>
      ui.clink(h.item)
      sellSpot = Some(h)
      ui.hand = None
    case (None, Some(h)) =>
      ui.apply(HandStep(Some(h), clink = Some(h.item)))
      sellSpot = None
    case (None, None) => ()

  private def repairing: Boolean = mode match
    case MerchantMode.Fix(_) => true
    case _                   => false

  private def confirm(s: Session): Unit = sellSpot.foreach { h =>
    sellSpot = None
    mode match
      case MerchantMode.Fix(k) => ui.me.flatMap(m => Hand.at(m.view, h.from)).filter(_.uid == h.item.uid).foreach(repair(s, k, _))
      case MerchantMode.Swap   => ui.me.flatMap(m => Hand.at(m.view, h.from)).filter(_.uid == h.item.uid).foreach(swap(s, _))
      case MerchantMode.Consign => ui.me.flatMap(m => Hand.at(m.view, h.from)).filter(_.uid == h.item.uid).foreach(consign(s, _))
      case _                   => sell(s, h.item)
  }

  /** 手机上点包裹里的物品：在卖、修理、换性别、挂卖页时加「卖出」「修理」「换成…」「挂到交易所」。 */
  def bagActions(it: ItemInstance, d: ItemDef): List[MenuAction] =
    session.toList.flatMap { s =>
      mode match
        case MerchantMode.Sell =>
          List(MenuAction(if it.count > 1 then s"卖出（${Pricing.sellUnit(d)} 金币）" else s"卖出 ${Pricing.sell(d, 1)} 金币", () => sell(s, it)))
        case MerchantMode.Fix(k) => repairAction(s, k, it)
        case MerchantMode.Swap  =>
          List(MenuAction(DressSwap.quote(it).fold(_ => "换性别", q => s"换成${q.to.value} ${TrialInfo.wan(q.gold.value.toLong)}金币"), () => swap(s, it)))
        case MerchantMode.Consign => List(MenuAction("挂到交易所", () => consign(s, it)))
        case _                  => Nil
    }

  /** 手机上点身上穿着的装备：在修理页时加「修理」（#1411，本服不用先脱下）。 */
  def wornActions(it: ItemInstance): List[MenuAction] =
    session.toList.flatMap { s =>
      mode match
        case MerchantMode.Fix(k) => repairAction(s, k, it)
        case _                   => Nil
    }

  /** 「修理 N 金币」按钮；修不了的按钮只写「修理」，点了提示原因（持久满了、这家不修这种）。 */
  private def repairAction(s: Session, k: RepairKind, it: ItemInstance): List[MenuAction] =
    List(MenuAction(quote(s, k, it).fold(_ => k.label, c => s"${k.label} $c 金币"), () => repair(s, k, it)))

  /** 修理费，修不了的给原因（和服务端同一套 Repair 规则）。 */
  private def quote(s: Session, k: RepairKind, it: ItemInstance): Either[String, Int] =
    for
      d <- catalog.item(it.name).toRight("数据表里没有这件物品")
      _ <- Repair.refusal(s.defn, k, d, it).toLeft(())
    yield Repair.cost(k, d, it)

  private def repair(s: Session, k: RepairKind, it: ItemInstance): Unit =
    quote(s, k, it) match
      case Left(why) => ui.message(why, Tone.Bad)
      case Right(_)  => ui.send(GameCmd.Repair(s.npc, it.uid, k))

  /** 换性别（#1703）：不能换、金币不够就提示原因（和服务端同一套 DressSwap 规则），否则把看到的价钱一起发给服务端 */
  private def swap(s: Session, it: ItemInstance): Unit = ui.me.foreach { m =>
    DressSwap.check(it, m.stats.gold) match
      case Left(why) => ui.message(why, Tone.Bad)
      case Right(q)  => ui.send(GameCmd.SwapDress(s.npc, it.uid, q.gold.value.toInt))
  }

  /** 卖出：一叠先问数量（默认全部）。 */
  private def sell(s: Session, it: ItemInstance): Unit =
    val price = (n: Int) => catalog.item(it.name).fold(0L)(Pricing.sell(_, n))
    ui.askCount(it, s"卖出 ${RandomUpgrade.shownName(it)}", n => Some(s"得到 ${price(n)} 金币"), n => ui.send(GameCmd.Sell(s.npc, it.uid, Some(n))))

object MerchantPanel:
  /** 对话框高 176、行高 16，最多放得下几行 */
  val MaxLines = 9

  /**
   * 对话框的字：「名字：」接开场白（npcs.tsv，#1829，占位换成表里的数，见 slot），后面按功能接按钮和随按钮的说明（代码定）。
   * 一行一段（「\」换行），对话框高 176、行高 16，最多放得下 9 行。
   */
  def talk(d: MerchantDef, market: Option[ExchangeView]): String =
    val head = MerchantPanel.head(d)
    d.service match
      case MerchantService.Storage       => s"$head\\ \\<打开仓库/$StorageLink>\\ \\<离开/@exit>"
      case MerchantService.WeaponUpgrade => s"$head\\ \\<强化武器/@forge>   <离开/@exit>"
      case MerchantService.Shop if Forge.offeredBy(d) =>
        s"$head\\<购买物品/@buy>   <出售物品/@sell>   <强化武器/@forge>${repairText(d)}\\<离开/@exit>"
      case MerchantService.Shop =>
        s"$head\\ \\<购买物品/@buy>   <出售物品/@sell>${swapLinkText(d)}${repairText(d)}${swapNote(d)}\\ \\<离开/@exit>"
      // 花钱进的场所（#1570 卧龙山庄、#1759 火龙神殿）：这个 NPC 收哪个场所的门票、介绍都在 manor.tsv 那一列
      case MerchantService.Manor =>
        ManorRules.venueOf(d.name).fold(s"${d.title}：\\现在不收门票。\\ \\<离开/@exit>") { v =>
          // 对话框最多 9 行：有换物入口时省掉入口前的空行（#1775 火龙将军 10 行压边框）
          val links = barterLinks(d)
          val gap   = if links.isEmpty then "\\ " else ""
          s"$head$gap\\<进入${v.name}/@manor>   <离开/@exit>$links"
        }
      // 行会管理员（#1603，原版比奇国王 TGuildOfficial 的对话）
      case MerchantService.Guild  => s"$head\\ \\<建立行会/@buildguild>   <申请行会战/@guildwar>\\ \\<离开/@exit>"
      case MerchantService.Hire   => HireInfo.talk(head, t => s"$HireLink${t.ordinal}")
      case MerchantService.Bounty => BountyInfo.talk(head, t => s"$BountyLink${t.ordinal}", BoardLink)
      case MerchantService.Poker  => PokerInfo.talk(head, i => s"$PokerLink$i")
      case MerchantService.Exchange => ExchangeInfo.talk(head, market)
      // 理发师（#2095）：挑发型的面板画在对话框下面
      case MerchantService.Barber => s"$head\\ \\<挑选发型/$HairLink>   <离开/@exit>"
      case MerchantService.Trial =>
        // 只列 trial.tsv 开了的档（星王档没开，#1705）
        val tiers = TrialRules.offered.map((t, _) => s"<${t.label}/${TrialLink}${t.ordinal}>").mkString("  ")
        s"$head\\$tiers\\ \\<离开/@exit>"

  /**
   * 会修理的店在对话里加修理入口，并写清两种修理的差别（#1411）；不会修的为空。
   * 一行一段，对话框高 176、行高 16，最多放得下 9 行。
   */
  private def repairText(d: MerchantDef): String = Repair.offered(d) match
    case Nil => ""
    case kinds =>
      val links = kinds.map(k => s"<${k.label}/${linkOf(k)}>").mkString("   ")
      val normal = s"修理：补满持久，持久上限减少缺口的 1/${Repair.MaxLossDivisor}"
      val note = kinds match
        case List(_) => normal
        case _       => s"$normal\\特殊修理：价钱 ${Repair.SpecialPriceRate} 倍，持久上限不减"
      s"\\$links\\$note"

  /**
   * 裁缝铺（#1703）：换性别入口跟在买卖后面，说明单占一行在修理说明下面（价钱范围查 dress-swap.tsv）；不是裁缝铺的为空。
   * 服装店连修理一共 9 行，正好放得下。
   */
  /** 这个 NPC 那里能换的物品（兑换表 barter.tsv，#1759），一项一个链接 */
  private def barterLinks(d: MerchantDef): String =
    Barter.offers(d.name).zipWithIndex.map((o, i) => s"\\<${o.label}/$BarterLink$i>").mkString

  private def swapLinkText(d: MerchantDef): String =
    if DressSwap.offeredBy(d) then s"   <衣服换性别/$SwapLink>" else ""

  private def swapNote(d: MerchantDef): String =
    if !DressSwap.offeredBy(d) then ""
    else
      val price = DressSwap.prices.map(g => TrialInfo.wan(g.value.toLong)) match
        case Vector()  => ""
        case Vector(x) => s"，${x}金币"
        case v         => s"，${v.head}～${v.last}金币"
      s"\\衣服换性别：极品、持久不变$price"

  /** 修理入口的链接命令（原版脚本标签 @repair / @s_repair） */
  private def linkOf(k: RepairKind): String = k match
    case RepairKind.Normal  => "@repair"
    case RepairKind.Special => "@s_repair"

  /** 烧钱图扣钱的说法（#2216）：「每秒扣 1 万金币（不够就送回城）」 */
  def tollText(t: ManorRules.Tolls): String =
    val every = t.everyMs match
      case 1000                  => "每秒"
      case ms if ms % 1000 == 0 => s"每 ${ms / 1000} 秒"
      case ms                    => s"每 $ms 毫秒"
    s"${every}扣 ${TrialInfo.wan(t.gold.value)}金币（不够就送回城）"

  /** 对话框开头：「名字：」接开场白（npcs.tsv，#1829），占位换成表里的数 */
  def head(d: MerchantDef): String = s"${d.title}：${d.greeting.render(slot(d))}"

  /** 开场白里的占位换成什么（#1829）：数都从别的表现算。每个占位只属于一种功能（表里校验过），门票场所不收门票时那几个为空。 */
  private def slot(d: MerchantDef)(t: TalkSlot): String =
    lazy val venue = ManorRules.venueOf(d.name)
    t match
      case TalkSlot.VenueIntro => venue.fold("")(_.intro)
      case TalkSlot.VenueFee   => venue.fold("")(_.fee.value.toString)
      case TalkSlot.VenueLevel => venue.fold("")(_.minLevel.toString)
      case TalkSlot.VenueRules =>
        val rules = venue.toList.flatMap(v =>
          List(Option.when(v.randomMoveBarred)("不能随机传送"), Option.when(v.drugs != mir.data.DrugRule.Any)(v.drugs.label), v.toll.map(tollText)).flatten
        )
        if rules.isEmpty then "" else rules.mkString("\\里面", "、", "。")
      case TalkSlot.GuildItem  => s"${GuildRules.foundItem}"
      case TalkSlot.GuildGold  => s"${GuildRules.foundGold}"
      case TalkSlot.WarGold    => s"${GuildRules.warGold}"
      case TalkSlot.WarMinutes => s"${GuildRules.warMs / 60_000}"
      case TalkSlot.HireTiers  => HireInfo.tierSpan
      case TalkSlot.HireTerms  => HireInfo.termsText
      case TalkSlot.HireMax    => s"${HireRules.max}"
      case TalkSlot.PokerQuorum => s"${PokerInfo.minPlayers}"
      case TalkSlot.LotRules   => ExchangeInfo.rulesText
      // 件数按 trial.tsv（#1522）：各档一样就写几件，不一样写「几件」，选了档的确认框里有准数
      case TalkSlot.TrialPieces =>
        TrialRules.offered.map(_._2.pieces).distinct match
          case List(n) => s" $n 件"
          case _       => "几件"
      case TalkSlot.TrialPrize  => TrialInfo.prizeText
      case TalkSlot.TrialHigher => TrialInfo.upgradeHint
      case TalkSlot.TrialDrugs  => TrialInfo.drugsText(long = false)

  /** 试炼使者对话里选档的链接：@trial0（沃玛）…@trial4（终极），数字是 GearTier 的序号（只列 trial.tsv 开了的档） */
  private val TrialLink = "@trial"
  /** 雇佣兵头领对话里各档的链接（#1712），后面接档位序号 */
  private val HireLink = "@hire"
  private val BarterLink = "@barter"
  /** 赌桌对话里各档桌子的链接（#1774），后面接 poker.tsv 里第几档 */
  private val PokerLink = "@poker"
  /** 赏金使者对话里各档的链接（#1723），后面接档位序号；看公告板的链接 */
  private val BountyLink = "@bounty"
  private val BoardLink  = "@bountyboard"
  /** 理发师挑发型的链接（#2095） */
  private val HairLink = "@hair"
  /** 裁缝铺换性别的链接（#1703） */
  private val SwapLink = "@dressswap"
  /** 仓库 NPC 的「打开仓库」（#1961：打开带分页的仓库窗，原版的「保管物品 / 取回物品」两页并成一个） */
  private val StorageLink = "@storage"
  private val LinkRe = """<([^/>]+)/(@\w+)>""".r
