package mir.client.game

import mir.core.*
import mir.protocol.{ChatKind, CharSummary, GuildOffer, InspectView, Tone, WhisperWay}

/**
 * 客户端核心告诉界面的事（界面 ui.ClassicUi 实现它）。
 * 视野、属性、背包这些状态界面直接读 GameClient.view，这里只有一次性的事。
 */
trait UiEvents:
  /** 连接状态变了：None 是正常，Some(说明) 是断开、正在重连等 */
  def link(problem: Option[String]): Unit
  def loggedIn(account: String): Unit
  def charList(chars: List[CharSummary]): Unit
  /** 进了一张图（地图数据已下载好、可以画了） */
  def entered(map: MapId): Unit
  def notice(text: String, tone: Tone): Unit
  def chat(from: String, text: String, kind: ChatKind): Unit
  /** 私聊（#1221）：peer 是对方 */
  def whisper(peer: String, text: String, way: WhisperWay): Unit
  /** 全服公告（#1243） */
  def announce(text: String): Unit
  def npcOpened(npc: ActorId, merchant: MerchantRef): Unit
  /** 交易窗口打开了（#1222） */
  def dealOpened(partner: String): Unit
  /** 刚在德州扑克桌入座（#1774） */
  def pokerOpened(): Unit
  /** 服务端回了别的玩家的装备（#1263） */
  def inspected(view: InspectView): Unit
  /** 服务端回了赏金使者的公告板（#1723）；now 是此刻的服务端时钟 */
  def bountyBoard(board: mir.protocol.BountyBoardView, now: mir.core.Millis): Unit
  /** 服务端发来交易所的在卖列表（#1776） */
  def exchange(view: mir.protocol.ExchangeView): Unit
  /** 行会发来等我回答的邀请、结盟提议（#1603） */
  def guildOffered(offer: GuildOffer): Unit
  def levelUp(level: Int): Unit
  def died(): Unit
  def kicked(reason: String): Unit

object UiEvents:
  /** 界面还没接上时：什么也不做 */
  object Ignore extends UiEvents:
    def link(problem: Option[String]): Unit                    = ()
    def loggedIn(account: String): Unit                        = ()
    def charList(chars: List[CharSummary]): Unit               = ()
    def entered(map: MapId): Unit                              = ()
    def notice(text: String, tone: Tone): Unit                 = ()
    def chat(from: String, text: String, kind: ChatKind): Unit = ()
    def whisper(peer: String, text: String, way: WhisperWay): Unit = ()
    def announce(text: String): Unit                           = ()
    def npcOpened(npc: ActorId, merchant: MerchantRef): Unit   = ()
    def dealOpened(partner: String): Unit                      = ()
    def pokerOpened(): Unit                                    = ()
    def inspected(view: InspectView): Unit                     = ()
    def bountyBoard(board: mir.protocol.BountyBoardView, now: mir.core.Millis): Unit = ()
    def exchange(view: mir.protocol.ExchangeView): Unit = ()
    def guildOffered(offer: GuildOffer): Unit                  = ()
    def levelUp(level: Int): Unit                              = ()
    def died(): Unit                                           = ()
    def kicked(reason: String): Unit                           = ()
