package mir.social

import mir.core.Millis
import mir.model.{GuildTie, SocialPrefs}
import mir.protocol.*
import mir.world.{Company, GuildHall}

import scala.collection.mutable

/** 一条要发的消息：发给哪个在线角色（名字全服唯一）。 */
final case class Letter(to: String, msg: ServerMsg)

/** 社交这边查得到的一个在线角色：规范的名字（大小写以角色名为准）、活着没有。 */
final case class Seen(name: String, alive: Boolean)

/** 社交这边查人的两种方式（由服务端接上）。 */
final case class Directory(
    /** 按名字（不分大小写）找在线角色 */
    online: String => Option[Seen],
    /** 按名字（不分大小写）找已有的角色（在不在线都算），给出规范的名字；加好友用 */
    known: String => Option[String]
)

object Directory:
  /** 只认在线的人（本机单人、测试） */
  def onlineOnly(online: String => Option[Seen]): Directory = Directory(online, n => online(n).map(_.name))

/**
 * 在线角色的社交偏好（存档里那份：允许组队、好友名单），组队、好友共用；上线时从存档读进来，存档时取当前值。
 * 有记录就是在线。只在一个线程里用。
 */
final class Book:
  private val prefs = mutable.LinkedHashMap.empty[String, SocialPrefs]

  /** 上线；已在线的（顶号、重连）保留现在的值 */
  def enter(name: String, saved: SocialPrefs): Unit = if !prefs.contains(name) then prefs(name) = saved
  def leave(name: String): Unit                     = prefs.remove(name): Unit
  def get(name: String): Option[SocialPrefs]        = prefs.get(name)
  def isOnline(name: String): Boolean               = prefs.contains(name)
  def update(name: String)(f: SocialPrefs => SocialPrefs): Unit = prefs.updateWith(name)(_.map(f)): Unit
  def all: Iterable[(String, SocialPrefs)]          = prefs

/**
 * 服务端的社交：牵涉别的在线玩家、不管在哪张图的事（组队、私聊、好友、行会 #1603）。人按角色名字认（全服唯一）。
 * 只在一个线程里用；每个操作返回要发出去的消息（Letter），由调用方送到连接。
 * 世界经 Company.mates 查队友来分经验、判敌我，经 GuildHall 问行会头衔、关系和建会、宣战。
 * 行会存在 ledger（服务端是 mir.db 的 guilds 表），开服时从 saved 读回来。
 */
final class Social(ledger: GuildLedger = GuildLedger.Off, saved: Seq[GuildRecord] = Nil) extends Company, GuildHall:
  private val book    = Book()
  private val groups  = Groups(book)
  private val friends = Friends(book)
  private val guilds  = Guilds(book, ledger, saved)
  private val radar   = MateRadar()

  def mates(name: String): Vector[String] = groups.mates(name)

  // ---- 行会（GuildHall，世界问的） ----
  def badge(name: String): Option[GuildTag]                          = guilds.badge(name)
  def tie(a: String, b: String): Option[GuildTie]                    = guilds.tie(a, b)
  def found(chief: String, name: String, now: Millis): Either[String, String]    = guilds.found(chief, name, now)
  def declareWar(chief: String, foe: String, now: Millis): Either[String, String] = guilds.declareWar(chief, foe, now)

  /** 自己所在的行会（测试、本机） */
  def guildView(name: String): Option[GuildView] = guilds.viewOf(name)

  /** 全部行会（测试、管理用） */
  def allGuilds: Iterable[GuildRecord] = guilds.all

  /** 每步调：行会的邀请过期、行会战到点，交出世界那边建会、宣战要发的消息 */
  def tick(now: Millis): Vector[Letter] = guilds.tick(now)

  /**
   * 每步调（#1621）：到点就把队友在哪发给小组里的每个人（变了才发）；where 查在线角色在哪张图哪一格，由服务端接上。
   * 放在世界推进之后调，报的是这一步走完、换完图的位置。
   */
  def mateRadar(now: Millis, where: String => Option[(mir.core.MapId, mir.core.Cell)]): Vector[Letter] =
    radar.sweep(now, groups.all, where)

  /** 删角色前（#1603）：行会掌门人不让删，成员从行会里去掉 */
  def forget(name: String): Either[String, Vector[Letter]] = guilds.forget(name)

  /** 在线角色的社交偏好；不在线为空 */
  def prefsOf(name: String): Option[SocialPrefs] = book.get(name)

  def groupView(name: String): GroupView         = groups.viewOf(name)
  def friendsView(name: String): List[FriendView] = friends.viewOf(name)

  /** 上线（已在线的再进一次，如顶号、重连，保留现在的状态）：告诉他自己的组队状态、好友名单；第一次上线告诉加了他的人。 */
  def online(name: String, saved: SocialPrefs): Vector[Letter] =
    val fresh = !book.isOnline(name)
    book.enter(name, saved)
    groups.online(name) ++ friends.online(name, announce = fresh) ++ guilds.online(name)

  /** 下线：退出小组（队长下线全队解散），告诉加了他的人，忘掉偏好。调用方要先存档（取 prefsOf）再调它。 */
  def offline(name: String): Vector[Letter] =
    val left = groups.offline(name)
    book.leave(name)
    (left ++ friends.offline(name) ++ guilds.offline(name)).filterNot(_.to == name)

  /** 全部小组（第一个是队长）：停服快照用（#1279） */
  def parties: Vector[Vector[String]] = groups.all

  /** 开服接上停服前的小组：队员重连上线时就在组里；过一会儿还没回来的用 dropAbsent 按下线处理。 */
  def restoreParties(parties: Seq[Vector[String]]): Unit = groups.restore(parties)

  /** 小组里不在线的人按下线处理（队员退出、队长不在全队解散）。 */
  def dropAbsent(): Vector[Letter] =
    groups.members.filterNot(book.isOnline).toVector.flatMap(groups.offline).filter(l => book.isOnline(l.to))

  /** 处理一个社交指令。 */
  def handle(me: String, cmd: SocialCmd, dir: Directory): Vector[Letter] = cmd match
    case SocialCmd.AllowGroup(on)      => groups.allow(me, on)
    case SocialCmd.CreateGroup(name)   => groups.create(me, name, dir.online)
    case SocialCmd.AddMember(name)     => groups.add(me, name, dir.online)
    case SocialCmd.RemoveMember(name)  => groups.remove(me, name)
    case SocialCmd.GroupSay(text)      => groups.say(me, text)
    case SocialCmd.Whisper(to, text)   => Whispers.send(me, to, text, dir.online)
    case SocialCmd.AddFriend(name)     => friends.add(me, name, dir.known)
    case SocialCmd.RemoveFriend(name)  => friends.remove(me, name)
    case g @ (_: SocialCmd.GuildInvite | _: SocialCmd.GuildReply | _: SocialCmd.GuildExpel | SocialCmd.GuildLeave |
        _: SocialCmd.GuildNotice | _: SocialCmd.GuildRanks | _: SocialCmd.GuildSay | _: SocialCmd.GuildAlly | _: SocialCmd.GuildBreakAlly) =>
      guilds.handle(me, g, dir)

object Social:
  def refuse(me: String, why: String): Vector[Letter] = Vector(Letter(me, ServerMsg.Refused(why)))

  /**
   * 在名单里按名字找人：不分大小写（原版习惯），但优先大小写完全一样的。
   * #1343 前建的角色可能只差大小写（线上有 yoyo / Yoyo），两个都在名单里时删好友、踢人别弄错（#1358）。
   */
  def pick(names: Iterable[String], raw: String): Option[String] =
    val n = raw.trim
    names.find(_ == n).orElse(names.find(_.equalsIgnoreCase(n)))
