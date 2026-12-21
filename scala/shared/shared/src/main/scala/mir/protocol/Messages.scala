package mir.protocol

import mir.core.*
import mir.model.*
import zio.json.*

/**
 * 客户端 → 服务端的指令。客户端只表达意图，一切结果由服务端判定（服务端权威）。
 * 清单见 #1148 21:19 评论；参考原版 Grobal2.pas 的 CM_* 消息。
 * 分三类：会话指令（登录、选人、对时）由服务端连接处理；游戏指令交给角色所在地图的世界（mir.world.World）；
 * 社交指令（组队等跨地图的事）交给服务端的 mir.social。
 * JSON 里三类一样是「分支名作外层键」，分支名不重复。
 */
type ClientCmd = SessionCmd | GameCmd | SocialCmd

/** 会话指令：还没进游戏也能发。 */
enum SessionCmd:
  case Login(account: String, password: String)
  case ListChars
  case CreateChar(name: String, job: Job, sex: Sex)
  case DeleteChar(id: CharId)
  case EnterGame(id: CharId)
  /** 对时：clientMs 是客户端发出时的本地时钟，服务端原样带回 */
  case Ping(clientMs: Long)
  /**
   * 页面马上要刷新换新版（#1289）或收到坏消息要断开重连重新同步（#1393）：这个连接接着断开时先不下线角色（宝宝、状态、小组都留着），
   * 等刷新后的页面再进这个角色时接上；掉线超时（30 秒）前没回来再按下线处理。
   */
  case Reloading
  /**
   * 这一页的设备和加载耗时（#1327）：服务端只记日志，查新人是卡在加载还是进来就走了。
   * 每页各报一次连上服务器（Connected）和第一次进图可玩（Playable）。
   */
  case Loaded(device: Device, stage: LoadStage)
  /**
   * 这一页的网络和页面状况（#1401）：服务端只记日志，分清卡是网络（往返慢、对时没回应）还是设备（页面卡住、切到后台）。
   * 每分钟报一次，断线重连上后再报一次断线经过。
   */
  case Net(device: Device, report: NetReport)

object SessionCmd:
  given JsonCodec[SessionCmd] = DeriveJsonCodec.gen

  /**
   * ClientCmd（三类的并）的编解码。放在这里是因为并类型的隐式作用域是各边的伴生对象，用的地方不用额外 import。
   */
  given clientCmd: JsonCodec[ClientCmd] =
    val encoder = new JsonEncoder[ClientCmd]:
      def unsafeEncode(a: ClientCmd, indent: Option[Int], out: zio.json.internal.Write): Unit = a match
        case s: SessionCmd => JsonEncoder[SessionCmd].unsafeEncode(s, indent, out)
        case g: GameCmd    => JsonEncoder[GameCmd].unsafeEncode(g, indent, out)
        case s: SocialCmd  => JsonEncoder[SocialCmd].unsafeEncode(s, indent, out)
    val decoder = JsonDecoder[SessionCmd].widen[ClientCmd]
      .orElse(JsonDecoder[GameCmd].widen[ClientCmd])
      .orElse(JsonDecoder[SocialCmd].widen[ClientCmd])
    JsonCodec(encoder, decoder)

/** 玩家用的设备（客户端按浏览器标识和触屏判断，#1327）。 */
enum Device(val label: String):
  case Phone   extends Device("手机")
  case Tablet  extends Device("平板")
  case Desktop extends Device("电脑")

object Device:
  given JsonCodec[Device] = EnumCodec.byName(values, _.toString)

  /**
   * 按浏览器标识（User-Agent）和是不是触屏判断：iPad（标识里也带 Mobile，所以先看）、不带 Mobile 的安卓是平板，
   * iPadOS 的 Safari 默认冒充 Mac，所以「Mac 又是触屏」也算平板；其余带 Mobile/iPhone 的是手机，都不带的是电脑。
   */
  def of(userAgent: String, touch: Boolean): Device =
    val ua     = userAgent.toLowerCase
    val mobile = ua.contains("mobile") || ua.contains("iphone") || ua.contains("ipod")
    if ua.contains("ipad") || (ua.contains("android") && !mobile) || (ua.contains("macintosh") && touch) then Tablet
    else if mobile then Phone
    else Desktop

/** 加载到了哪一步、各段花了多少毫秒（客户端本地时钟，从打开页面算起）。 */
enum LoadStage:
  /** 连上服务器：怎么登录的（#1345 把人输入的时间和下载分开）、登录好到读完游戏数据和素材索引 */
  case Connected(login: LoginPath, dataMs: Long)
  /**
   * 第一次进图可玩：pickMs 在选人画面停留（含建角色起名；刷新后直接接着玩、没经过选人的为空，#1345）、
   * enterMs 点进游戏到地图和周围画面下完、pageMs 打开页面到可玩（含输密码、选人）
   */
  case Playable(pickMs: Option[Long], enterMs: Long, pageMs: Long)

object LoadStage:
  given JsonCodec[LoadStage] = DeriveJsonCodec.gen

/** 这一页是怎么登录的（#1345，时长都是毫秒）。 */
enum LoginPath:
  /** 带着有效 cookie 回来，没出登录框：打开页面到确认已登录 */
  case Remembered(checkMs: Long)
  /**
   * 出了登录框（新人第一次打开、cookie 过期、退出过）：formMs 打开页面到登录框出现（下载脚本和登录画面，不含人操作）、
   * typingMs 登录框出现到点下成功的那次提交（人在输账号密码）、openMs 提交到服务器回话且石门开完；register 是注册新号
   */
  case Typed(formMs: Long, typingMs: Long, openMs: Long, register: Boolean)

object LoginPath:
  given JsonCodec[LoginPath] = DeriveJsonCodec.gen

/** 页面报的网络和页面状况（#1401，时长都是毫秒，客户端本地时钟）。 */
enum NetReport:
  /**
   * 每分钟一次：spanMs 这份统计了多久；rtt 对时往返（这段里收到回应的，一次都没有为空）；
   * unanswered 发出超过 NetReport.AnswerWithinMs 还没回应的对时次数；
   * stalls / longestStallMs 页面在前台时卡住（两帧间隔超过 NetReport.StallMs）的次数和最长一次；hiddenMs 页面在后台的时长；
   * frames 这段里在前台画的帧（#1905，一帧都没画为空）；display 画面环境，每次连上后的第一份才带（#1905）
   */
  case Minute(
    spanMs: Long,
    rtt: Option[RttStats],
    unanswered: Int,
    stalls: Int,
    longestStallMs: Long,
    hiddenMs: Long,
    frames: Option[FrameStats] = None,
    display: Option[DisplayInfo] = None
  )
  /**
   * 断线重连上后报一次断线经过：silentMs 断开前最后收到服务端消息到发现断开隔了多久，这段里页面在后台 hiddenMs、
   * 在前台时最长卡住 stallMs；hiddenAtDrop 发现断开时页面在不在后台；outageMs 发现断开到重新连上；closeCode 连接的关闭码
   */
  case Rejoined(silentMs: Long, hiddenMs: Long, stallMs: Long, hiddenAtDrop: Boolean, outageMs: Long, closeCode: Int)

object NetReport:
  given JsonCodec[NetReport] = DeriveJsonCodec.gen
  /** 对时发出后这么久还没回应算「没回应」 */
  val AnswerWithinMs = 10_000L
  /** 两帧间隔超过这么久算页面卡住 */
  val StallMs = 1_000L
  /** 两帧间隔超过这么久算掉帧（看得出一顿，#1905；超过 StallMs 的同时也算卡住） */
  val HitchMs = 50L

/** 一段时间里对时往返的分布（毫秒）：count 次数，p50 中位，p90，max 最慢一次。 */
final case class RttStats(count: Int, p50: Long, p90: Long, max: Long)

object RttStats:
  given JsonCodec[RttStats] = DeriveJsonCodec.gen

  /** 由一组往返算分布（按名次取：排第 ⌈p×次数⌉ 的那次，不插值）；空的给 None */
  def of(samples: Seq[Long]): Option[RttStats] =
    Option.when(samples.nonEmpty) {
      val s = samples.toVector.sorted
      def pct(p: Double) = s(math.min(s.size - 1, math.ceil(p * s.size).toInt - 1).max(0))
      RttStats(s.size, pct(0.5), pct(0.9), s.last)
    }

/**
 * 一段时间里页面在前台画的帧（#1905）：count 帧数，fps 平均每秒几帧（帧数 ÷ 在前台的时长），
 * workP50Ms / workP90Ms / workMaxMs 每帧耗时（脚本算一帧画面用的时间，不含浏览器合成）中位、九成、最慢；
 * hitches 两帧间隔超过 NetReport.HitchMs 的次数；refreshHz 估计的屏幕刷新率（画得快的那一成帧间隔折算，画不满时偏低）
 */
final case class FrameStats(count: Int, fps: Double, workP50Ms: Double, workP90Ms: Double, workMaxMs: Double, hitches: Int, refreshHz: Int)

object FrameStats:
  given JsonCodec[FrameStats] = DeriveJsonCodec.gen

/**
 * 画面环境（#1905）：canvasW / canvasH 画布实际像素，pixelRatio 设备像素比（画布按它放大，最多 2），
 * gpu 浏览器报的显卡（WebGL 的渲染器名；含 SwiftShader、llvmpipe、Software、Basic Render 是软件渲染 = 没开硬件加速；取不到写「无 WebGL」）
 */
final case class DisplayInfo(canvasW: Int, canvasH: Int, pixelRatio: Double, gpu: String)

object DisplayInfo:
  given JsonCodec[DisplayInfo] = DeriveJsonCodec.gen

/** 游戏指令：进了游戏后对世界的操作。 */
enum GameCmd:
  // ---- 移动（原版做法：带上起点格，服务端回 MoveOk / MoveDenied；回之前客户端不再发下一个动作） ----
  case Walk(from: Cell, dir: Dir)
  case Run(from: Cell, dir: Dir)
  case Turn(dir: Dir)

  // ---- 战斗 ----
  /** 普通攻击：服务端按剑术开关算成攻杀、刺杀、半月或烈火；target 是锁定的目标（按住攻击用） */
  case Attack(dir: Dir, target: Option[ActorId])
  /**
   * 放技能：目标对象（没有为空）和目标格。quiet：放不出来不回「为什么」（客户端挂机自动放的辅助技能，#1483：
   * 没符、没蓝时隔一会儿再试，不刷提示）
   */
  case Cast(skill: SkillId, target: Option[ActorId], cell: Cell, quiet: Boolean = false)
  /** 开关刺杀、半月 */
  case SetSword(art: SwordArt, on: Boolean)
  /** 宝宝模式：进攻或休息（#1386，原版 Ctrl+A / @Rest） */
  case SetPetMode(mode: PetMode)
  /** 攻击模式换下一档（#1438，原版 Ctrl+H / @AttackMode：服务端按 全体→和平→编组→善恶 循环） */
  case CycleAttackMode

  // ---- 交互 ----
  /** 点 NPC：打开对话 */
  case TalkTo(npc: ActorId)
  /** 捡起脚下的东西 */
  case PickUp
  /** 只捡脚下的这几件（客户端自动捡物挑好的，#1483：同一格叠着没勾的种类留在地上，#1235） */
  case PickUpOnly(items: Set[GroundId])
  /** 死后复活回城 */
  case Revive
  /** 用传送菜单传送：dest 是传送菜单表 teleports.tsv 里的「分组 + 名字」（#1532） */
  case Teleport(dest: TeleportRef)
  /** 传送戒指定点传送到本图这一格（#1975，大地图上点）；站不了就在周围几格内找，见 mir.rules.PositionMove */
  case PositionMove(to: Cell)
  /** 探测项链查某个在线玩家在哪张图哪一格（#2092，原版 CmdSearchHuman）；结果是一条系统提示，见 mir.rules.Probe */
  case Probe(name: String)

  // ---- 物品 ----
  /** 使用或吃（装备类等于穿上）。quiet：用不了不回「为什么」（客户端自动喝药，#1483） */
  case UseItem(uid: ItemUid, quiet: Boolean = false)
  /** 穿上；slot 指定左右手镯/戒指位，空则自动选 */
  case Equip(uid: ItemUid, slot: Option[EquipSlot])
  case Unequip(slot: EquipSlot)
  /** 在包裹、快捷栏之间挪位置（目标格有东西就互换） */
  case MoveItem(uid: ItemUid, to: ItemPlace)
  /** 扔到地上 */
  case DropItem(uid: ItemUid)
  /** 随时出售（#1178，不用找 NPC）：包裹或快捷栏里的一件换成金币，价钱同商店收购；count 同 Sell */
  case QuickSell(uid: ItemUid, count: Option[Int] = None)

  // ---- NPC ----
  /** 买 count 个（#1304 批量买，1–Purchase.maxPerBuy） */
  case Buy(npc: ActorId, item: ItemName, count: Int = 1)
  /** 卖出；count 是一叠里卖几个，空为整叠（#1159） */
  case Sell(npc: ActorId, uid: ItemUid, count: Option[Int] = None)
  /** 存进仓库（在仓库 NPC 处或随身仓库，#1487）；count 同上；shelf：存进哪一页（#1961，空 = 默认页） */
  case Deposit(at: StorageAccess, uid: ItemUid, count: Option[Int] = None, shelf: Option[String] = None)
  /** 从仓库取；at、count 同上 */
  case Withdraw(at: StorageAccess, uid: ItemUid, count: Option[Int] = None)
  /** 整理仓库的页（#1961）：建页、改名、删页、把东西挪到别的页。东西不出仓库，不用在仓库 NPC 旁、打架后也能做 */
  case Shelve(op: ShelfOp)
  /**
   * 铁匠强化手上武器的一项属性（#1661，规则见 mir.rules.Forge，取代 #1286 的武器升级）：item 是玩家确认时手上拿的武器，换了就拒绝。
   * jewels、gold、chance、back（成功率、倒退率，万分之）是玩家确认时看到的要收走的首饰、金币和成功率：和服务端此刻算出的不一样（包裹变了、换了表）就拒绝，
   * 免得收走玩家没看到的东西。
   */
  case Forge(npc: ActorId, item: ItemUid, stat: mir.tuning.UpgradeStat, jewels: Set[ItemUid], gold: Int, chance: Int, back: Int)
  /**
   * 修理包裹里或身上穿着的一件装备（#1411，原版 CM_USERREPAIRITEM；价钱客户端按同一套 Repair 规则自己算出来给玩家看，
   * 服务端按此刻的持久重算、照实收）。
   */
  case Repair(npc: ActorId, uid: ItemUid, kind: RepairKind)
  /**
   * 裁缝铺把包裹里一件衣服换成异性款（#1703，规则见 mir.rules.DressSwap）：gold 是玩家确认时看到的价钱，和服务端此刻查表的不一样（换了表）就拒绝。
   */
  case SwapDress(npc: ActorId, uid: ItemUid, gold: Int)
  /**
   * 理发师给自己换成 style 款发型（#2095，hairstyles.tsv 的编号，规则见 mir.rules.Barber）：gold 是玩家确认时看到的价钱，
   * 和服务端此刻查表的不一样（换了表）就拒绝。
   */
  case ChangeHair(npc: ActorId, style: Int, gold: Int)
  /**
   * 盟重试炼使者：交门票进试炼房，单挑一个 tier 档、foe 职业的人机（#1515，规则 TrialRules）。jewels 是玩家确认时看到的要收走的装备（字段名沿用 #1515 初版的首饰门票）：
   * 和服务端此刻算出的不一样（包裹变了）就拒绝，免得收走玩家没看到的东西。
   */
  case EnterTrial(npc: ActorId, tier: GearTier, foe: Job, jewels: Set[ItemUid])
  /** 收门票的 NPC（卧龙笔记、火龙将军）：交门票进它管的场所（#1570、#1759，规则见 ManorRules） */
  case EnterManor(npc: ActorId)
  /** 在 NPC 那里交物品换物品（#1759，兑换表 barter.tsv 的一项，按交的、换的物品名认，规则见 Barter） */
  case Barter(npc: ActorId, give: ItemName, get: ItemName)
  /**
   * 雇佣兵头领：交金币雇一个 tier 档、job 职业、跟 minutes 分钟的雇佣兵（#1712，规则见 mir.rules.HireRules；时长 #1744）。
   * gold 是玩家确认时看到的总价（Long：每小时单价 × 小时数可能超过金币上限），和服务端此刻查表的不一样（换了表）就拒绝。
   */
  case Hire(npc: ActorId, tier: GearTier, job: Job, minutes: Int, gold: Long)
  /**
   * 赏金使者：交金币悬赏 target（角色名），雇 count 个 tier 档、job 职业的赏金猎人追杀他（#1723，规则见 mir.rules.BountyRules）。
   * gold 是玩家确认时看到的总价，和服务端此刻查表的不一样（换了表）就拒绝。
   */
  case Bounty(npc: ActorId, target: String, tier: GearTier, job: Job, count: Int, gold: Int)
  /** 赏金使者：看公告板（#1723），回 ServerMsg.Bounties */
  case ViewBounties(npc: ActorId)
  /** 交易所 NPC：看全服在卖的东西（#1776），回 ServerMsg.Exchange；下面三个做完也回一份新的 */
  case ExchangeOpen(npc: ActorId)
  /** 交易所：把包裹（或快捷栏）里一件的 count 个挂出去卖，标价 price 金币（总价，#1776，规则见 mir.rules.ExchangeRules） */
  case ExchangeList(npc: ActorId, uid: ItemUid, count: Int, price: Int)
  /** 交易所：买第 lot 单；price 是玩家确认时看到的标价，对不上就拒绝 */
  case ExchangeBuy(npc: ActorId, lot: Long, price: Int)
  /** 交易所：卖家撤回自己挂的第 lot 单（回包裹） */
  case ExchangeWithdraw(npc: ActorId, lot: Long)
  /** 行会管理员：交建会的物品和金币建一个行会，自己当掌门人（#1603，原版 @@buildguildnow） */
  case FoundGuild(npc: ActorId, name: String)
  /** 行会管理员：掌门人交金币和另一个行会开行会战（#1603，原版 @@guildwar） */
  case DeclareWar(npc: ActorId, guild: String)

  // ---- 交易（#1222，原版 CM_DEALTRY / DEALADDITEM / DEALDELITEM / DEALCHGGOLD / DEALEND / DEALCANCEL） ----
  /** 请求和相邻的玩家交易；对方 30 秒内也对我点「交易」就打开交易窗口 */
  case DealTry(partner: ActorId)
  /** 把包裹或快捷栏里的一件放进交易栏；count 是一叠里放几个，空为整叠 */
  case DealPut(uid: ItemUid, count: Option[Int] = None)
  /** 从交易栏拿回一件 */
  case DealTake(uid: ItemUid)
  /** 交易栏里放多少金币 */
  case DealGold(amount: Gold)
  /** 确认：双方都确认就成交 */
  case DealConfirm
  case DealCancel

  // ---- 德州扑克（#1774，本服加；规矩见 mir.poker 和 mir.world.Casino） ----
  /** 在赌桌 NPC 那里入座 stake 这一档（poker.tsv 的桌名），从包里拿 buyIn 金币换成筹码 */
  case PokerSit(npc: ActorId, stake: String, buyIn: Long)
  /** 两手之间（或等下一手时）从包里补 amount 金币的筹码，补完不超过带入上限 */
  case PokerTopUp(amount: Long)
  /** 轮到自己时的动作；hand 是看到的那一手的编号，和桌上的对不上（已经超时、换了一手）就不算 */
  case PokerAct(hand: Long, move: mir.poker.Move)
  /** 离座：在打的这一手当场弃牌，桌上的筹码换回金币 */
  case PokerLeave

  // ---- 其他 ----
  /** 设技能快捷键：key 1-8 对应 F1-F8，空为取消 */
  case SetSkillKey(skill: SkillId, key: Option[Int])
  /** 改挂在角色上的便利功能（自动喝药、自动捡物等） */
  case UpdateSettings(settings: CharSettings)
  /** 说话：「!」开头是全图喊话 */
  case Say(text: String)
  /** 查看视野里另一个玩家身上的装备（#1263，原版 CM_QUERYUSERSTATE）：服务端回 Inspected 或 Refused */
  case Inspect(target: ActorId)

object GameCmd:
  given JsonCodec[GameCmd] = DeriveJsonCodec.gen

/** 在哪存取仓库（#1487）：两处是同一个仓库，各自的条件不同。 */
enum StorageAccess:
  /** 在仓库 NPC 旁边（要够得着这个 NPC） */
  case AtNpc(npc: ActorId)
  /** 随身仓库：哪儿都能用，但刚打过架的不行（规则见 mir.rules.PocketStorage） */
  case Pocket

object StorageAccess:
  given JsonCodec[StorageAccess] = DeriveJsonCodec.gen

/** 整理仓库的页（#1961，规矩见 mir.rules.Shelves）：页按名字指（一个仓库里不重名）。 */
enum ShelfOp:
  /** 新建一页，排在最后 */
  case Add(name: String)
  /** 自建页改名（默认页不行） */
  case Rename(shelf: String, to: String)
  /** 删掉一个自建页，里面的东西退回默认页（同名可叠的并进默认页那一叠） */
  case Remove(shelf: String)
  /** 把仓库里的一件（整叠）挪到另一页（同名可叠的并进那页的一叠） */
  case Move(uid: ItemUid, to: String)

object ShelfOp:
  given JsonCodec[ShelfOp] = DeriveJsonCodec.gen

/**
 * 社交指令：牵涉别的在线玩家、不管在哪张图的事，由服务端的 mir.social 处理（不进某张图的世界）。
 * 人按角色名字指（全服唯一）。组队照原版 CM_GROUPMODE / CM_CREATEGROUP / CM_ADDGROUPMEMBER / CM_DELGROUPMEMBER（#1220）。
 */
enum SocialCmd:
  /** 允许别人拉我进组；队员关掉就是退出小组（队长关不掉，要「删除」自己解散全队） */
  case AllowGroup(on: Boolean)
  /** 和另一个人建一个小组（自己当队长） */
  case CreateGroup(name: String)
  /** 队长拉人进组 */
  case AddMember(name: String)
  /** 队长把人踢出组；删的是自己就解散全队 */
  case RemoveMember(name: String)
  /** 队伍聊天（原版「!!」开头）：发给全队 */
  case GroupSay(text: String)
  /** 私聊（#1221，原版「/名字 内容」）：对方不在线时回一句提示 */
  case Whisper(to: String, text: String)
  /** 加好友（#1221）：名字是已有的角色就行，不用在线、不用对方同意 */
  case AddFriend(name: String)
  case RemoveFriend(name: String)

  // ---- 行会（#1603，原版 CM_GUILD*；建会、宣战要找 NPC、花钱，是游戏指令 FoundGuild / DeclareWar） ----
  /** 掌门人邀请在线的人入会，对方同意才进（原版 CM_GUILDADDMEMBER 要面对面） */
  case GuildInvite(name: String)
  /** 回答行会发来的邀请、结盟提议 */
  case GuildReply(offer: GuildOffer, accept: Boolean)
  /** 掌门人把人踢出行会；踢的是自己、行会只剩他一个时就是解散（原版 CM_GUILDDELMEMBER） */
  case GuildExpel(name: String)
  /** 不是掌门人的自己退出行会（原版 @退出行会） */
  case GuildLeave
  /** 掌门人改公告：一行一条（原版 CM_GUILDUPDATENOTICE） */
  case GuildNotice(lines: List[String])
  /** 掌门人改职位和头衔：原版的职位文本（「#职位号 <头衔>」一行，下面写这个职位的人，原版 CM_GUILDUPDATERANKINFO） */
  case GuildRanks(text: String)
  /** 行会聊天（原版「!~」开头）：发给本会在线的人 */
  case GuildSay(text: String)
  /** 掌门人提议和另一个行会结盟，对方在线的掌门人同意才结（原版 @联盟 要两个掌门人面对面） */
  case GuildAlly(guild: String)
  /** 掌门人解除和某个行会的联盟（原版 @取消联盟） */
  case GuildBreakAlly(guild: String)

object SocialCmd:
  given JsonCodec[SocialCmd] = DeriveJsonCodec.gen

/**
 * 聊天框里打的一行字发成什么指令（原版 M2Server TPlayObject.ProcessUserLineMsg）：
 * 「/名字 内容」私聊，「!!」开头是队伍聊天，「!~」开头是行会聊天（#1603），其余交给世界（「!」开头全图喊话由世界认）。
 */
object Speech:
  val GroupPrefix   = "!!"
  val GuildPrefix   = "!~"
  val WhisperPrefix = "/"

  def command(text: String): ClientCmd =
    if text.startsWith(WhisperPrefix) then
      val (to, rest) = text.drop(WhisperPrefix.length).trim.span(!_.isWhitespace)
      SocialCmd.Whisper(to, rest.trim)
    else if text.startsWith(GroupPrefix) then SocialCmd.GroupSay(text.drop(GroupPrefix.length).trim)
    else if text.startsWith(GuildPrefix) then SocialCmd.GuildSay(text.drop(GuildPrefix.length).trim)
    else GameCmd.Say(text)

  /**
   * 聊天框里以 text 开头的一句最多能打几个字（含开头的符号、名字和空格；聊天框照它限字数，social.tsv）：
   * 「/名字 」开头按私聊的 whisperMaxChars；别的（说话、「!」喊话、「!!」队伍聊天）按 sayMaxChars，「!!」不算在内。
   * 服务端照样各自截断，这里只是让输入框别放多打的字。
   */
  def maxLength(text: String): Int =
    val t = mir.tuning.Tuning.current.social
    if text.startsWith(WhisperPrefix) then
      val rest = text.drop(WhisperPrefix.length)
      val lead = rest.takeWhile(_.isWhitespace).length
      val name = rest.drop(lead).takeWhile(!_.isWhitespace).length
      val gap  = rest.drop(lead + name).takeWhile(_.isWhitespace).length
      WhisperPrefix.length + lead + name + math.max(gap, 1) + t(mir.tuning.SocialParams.whisperMaxChars)
    else if text.startsWith(GroupPrefix) then GroupPrefix.length + t(mir.tuning.SocialParams.sayMaxChars)
    else if text.startsWith(GuildPrefix) then GuildPrefix.length + t(mir.tuning.SocialParams.sayMaxChars)
    else t(mir.tuning.SocialParams.sayMaxChars)

  /** 私聊某人时聊天框里预填的字 */
  def whisperTo(name: String): String = s"$WhisperPrefix$name "

/**
 * 服务端 → 客户端的事件。视野类消息只发给看得见的人；「自己」类消息变了才发。
 * 参考原版 Grobal2.pas 的 SM_* 消息。
 */
enum ServerMsg:
  // ---- 登录、选人 ----
  /**
   * 登录了（每次连上都发，含断线重连，是连上后的第一条消息）。build、wire、data 是服务端的 Release（构建提交、通讯格式、游戏数据摘要）：
   * 页面拿来和自己的比，决定照常、过会儿找机会刷新，还是马上刷新（#1242、#1289）。
   * 这条消息的字段以后只加不改：旧页面要靠它发现自己过时了（#1289 之前的页面只认 build，不同就马上刷新）。
   */
  case LoggedIn(account: String, build: String, wire: String, data: String)
  case CharList(chars: List[CharSummary])
  /** 被踢下线（同一角色在别处登录等） */
  case Kicked(reason: String)

  // ---- 进游戏、换图 ----
  /** 进入一张地图：我的对象编号、地图、位置、朝向、服务器此刻的时钟 */
  case EnterMap(you: ActorId, map: MapId, cell: Cell, dir: Dir, now: Millis)

  // ---- 视野 ----
  case Appear(actor: ActorView)
  case Disappear(id: ActorId)
  /** 对象开始做一个动作（走、跑、攻击、施法、被打、死亡、钻出钻回……），cell 是动作结束时所在格 */
  case Act(id: ActorId, cell: Cell, dir: Dir, action: ActionView)
  case HpChanged(id: ActorId, hp: Hp, maxHp: Hp)
  /** 外观变了（换武器衣服、怪物钻出/钻回、石像醒来） */
  case LookChanged(id: ActorId, look: Look)
  /** 身上看得见的中毒、麻痹变了 */
  case AfflictionsChanged(id: ActorId, afflictions: Set[Affliction])
  /** 身上看得见的光效（魔法盾）变了 */
  case AurasChanged(id: ActorId, auras: Set[Aura])
  /** 怪的归属者变了（#1483，客户端挂机不抢别人的怪） */
  case ClaimChanged(id: ActorId, claim: Option[ActorId])
  /** 治愈术待回治疗量变了（#1483，客户端自动治愈术用） */
  case MendingChanged(id: ActorId, left: Int)

  // ---- 地上的东西 ----
  case GroundAppear(item: GroundView)
  case GroundDisappear(id: GroundId)

  // ---- 地上持续的法术（火墙、困魔咒） ----
  case FieldAppear(field: FieldView)
  case FieldDisappear(id: FieldId)

  // ---- 特效、声音、飘字（只发给附近的人） ----
  case Effect(effect: EffectView)
  case Sound(id: Int, at: Option[Cell])
  case Damage(target: ActorId, amount: Int, source: Option[ActorId])
  case Miss(target: ActorId)
  case Heal(target: ActorId, amount: Int)

  // ---- 我自己（变了才发） ----
  case Stats(stats: SelfStats)
  /** 包裹 40 格、快捷栏 6 格（空格为 None） */
  case Bag(bag: Vector[Option[ItemInstance]], belt: Vector[Option[ItemInstance]])
  case Equipment(worn: Map[EquipSlot, ItemInstance])
  /** 仓库：按先后排好的各页，第一页是默认页（#1961） */
  case Storage(shelves: List[Shelf])
  case Skills(skills: List[LearnedSkill])
  /** 技能冷却：技能 → 可再用的时刻（服务端时钟；界面画技能键上的冷却遮罩） */
  case Cooldowns(ready: Map[SkillId, Millis])
  case Status(status: SelfStatus)
  case Sword(state: SwordState)
  /** 宝宝模式（#1386）：进图时和切换后发 */
  case PetMode(mode: mir.model.PetMode)
  /** 攻击模式（#1438）：进图时和切换后发 */
  case AttackMode(mode: mir.model.AttackMode)
  case Settings(settings: CharSettings)

  // ---- 动作结果 ----
  /** 这一步可以（客户端可以发下一个动作） */
  case MoveOk
  /** 这一步不行：拉回到 cell（原版 1 秒内不能再走） */
  case MoveDenied(cell: Cell, dir: Dir)
  /** 操作没成功的原因，如「金币不够」「需要等级 22」；kind 分缺东西和别的（#1492） */
  case Refused(reason: String, kind: RefuseKind = RefuseKind.Other)

  // ---- 个人消息 ----
  case Notice(text: String, tone: Tone)
  case LevelUp(level: Int)
  /** 身上扣了金币（#2216 烧钱图每秒扣钱）：页面在自己头上飘「-N」 */
  case Spent(gold: Gold)
  case Died
  /** 被 by 动了手但没当场掉血（下毒，#1513）：页面的自动还手据此记下是谁，和带来源的 Damage 一样 */
  case Assailed(by: ActorId)
  /** 打开 NPC 对话（商店、仓库）：npc 是对象编号，merchant 是 game.json merchants 下标 */
  case NpcOpened(npc: ActorId, merchant: MerchantRef)
  /** 查看别人装备的结果（#1263，原版 SM_SENDUSERSTATE）：客户端据此打开「他的装备」窗口 */
  case Inspected(view: InspectView)
  /** 赏金使者的公告板（#1723）：点「看公告板」时发，页面弹框列出来 */
  case Bounties(board: BountyBoardView)
  /** 交易所里在卖的东西（#1776）：打开、挂单、买、撤回后发，页面据此画列表 */
  case Exchange(view: ExchangeView)
  /** 交易窗口的样子（#1222）：打开、任一边改了、确认了都发整份；关掉（成交、取消）为空 */
  case Deal(deal: Option[DealView])
  /** 我坐的德州扑克桌（#1774）：任何一处变了都发整份；离座为空 */
  case Poker(table: Option[PokerView])

  // ---- 聊天、社交 ----
  case Chat(from: String, text: String, kind: ChatKind)
  /** 自己的组队状态变了（进游戏时也发一次，换图不变） */
  case Group(group: GroupView)
  /**
   * 队友在哪（#1621，原版没有）：组队期间每隔 social.tsv 的 matePlacesEveryMs 发一次全队别的在线成员的图和格子（不含自己，变了才发）。
   * 页面据此在小地图、大地图上画同图的队友（不论远近），组队窗口旁写每人在哪张图哪一格。
   */
  case MatePlaces(places: List[MatePlace])
  /** 私聊（#1221）：peer 是对方（收到时是发的人，发出时是收的人） */
  case Whisper(peer: String, text: String, way: WhisperWay)
  /** 好友名单和各自在线与否（进游戏、增删、好友上下线时发整份） */
  case Friends(friends: List[FriendView])
  /** 自己所在的行会（#1603）：上线、行会里任何一项变了都发整份；不在行会里（含刚被踢、解散）为空 */
  case Guild(guild: Option[GuildView])
  /** 行会发来等我回答的邀请、结盟提议（#1603）：页面弹框问同不同意，回 SocialCmd.GuildReply */
  case GuildOffered(offer: GuildOffer)
  /**
   * 全服公告（#1243）：管理员在服务器本机发（mir176ctl announce，如部署重启前通知），发给全部连接（选人画面的也发）。
   * 照原版 TUserEngine.SendBroadCastMsg(…, t_Notice)：聊天框里「〖公告〗内容」白字红底（调色板 $FF、$38）。
   */
  case Announce(text: String)
  /**
   * 本服数值表（#1452）的差量（#1529，见 mir.tuning.TablePatch）：只带改了的那几张表的原文（爆率表几百 KB，不再整份发）。
   * 选人、进游戏前每个连接发一次「和内置不同的表」，不重启换表后给收过的连接发「这次改了的表」。
   * 页面并上后整份解码换上（Tables.patched、Tuning.install），技能说明、图鉴、本地预测跟着变。
   */
  case Tables(patch: mir.tuning.TablePatch)

  /** 对时回应：带回客户端的 clientMs 和服务器此刻的时钟 */
  case Pong(clientMs: Long, server: Millis)

object ServerMsg:
  given JsonCodec[ServerMsg] = DeriveJsonCodec.gen

  def loggedIn(account: String, release: Release): ServerMsg =
    LoggedIn(account, release.commit, release.wire, release.data)
