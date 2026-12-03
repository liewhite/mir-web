package mir.social

import mir.core.Millis
import mir.model.GuildTie
import mir.rules.{GuildRank, GuildRules}
import mir.protocol.*
import zio.json.*

import scala.collection.mutable

/** 和一个行会的行会战打到什么时候（#1603，原版 TWarGuild：两边各记一份）。 */
final case class GuildWar(foe: String, endsAt: Millis)

object GuildWar:
  given JsonCodec[GuildWar] = DeriveJsonCodec.gen

/**
 * 一个行会存下来的样子（#1603，原版 GuildBase/<行会名>.txt：公告、行会战、联盟、职位和成员）：
 * 职位按职位号排，第一个是掌门人（职位 1）；联盟、行会战两边各记一份。
 */
final case class GuildRecord(
    name: String,
    notice: List[String],
    ranks: Vector[GuildRank],
    allies: List[String],
    wars: List[GuildWar],
    founded: Millis
):
  def members: Vector[String] = ranks.flatMap(_.members)
  def chiefs: Vector[String]  = ranks.filter(_.rank == GuildRules.ChiefRank).flatMap(_.members)
  def rankOf(who: String): Option[GuildRank] = ranks.find(_.members.contains(who))
  def isChief(who: String): Boolean = chiefs.contains(who)
  def atWarWith(guild: String): Boolean = wars.exists(_.foe == guild)

  /** 去掉一个人；空了的职位也去掉 */
  def without(who: String): GuildRecord =
    copy(ranks = ranks.map(r => r.copy(members = r.members.filterNot(_ == who))).filter(_.members.nonEmpty))

  /** 新人放进新成员的职位（没有就按表里的头衔新开一个），职位按职位号排 */
  def joined(who: String): GuildRecord =
    val no = GuildRules.memberRank
    val rs =
      if ranks.exists(_.rank == no) then ranks.map(r => if r.rank == no then r.copy(members = r.members :+ who) else r)
      else ranks :+ GuildRank(no, GuildRules.memberTitle, Vector(who))
    copy(ranks = rs.sortBy(_.rank))

  /** 和 foe 不再联盟、不再打仗（对方解散了） */
  def forget(foe: String): GuildRecord = copy(allies = allies.filterNot(_ == foe), wars = wars.filterNot(_.foe == foe))

object GuildRecord:
  given JsonCodec[GuildRecord] = DeriveJsonCodec.gen

/** 行会存到哪（#1603）：服务端是 mir.db 的 guilds 表（一个行会一行），测试和本机单人不存。每次改动当场存这个行会。 */
trait GuildLedger:
  def save(g: GuildRecord): Unit
  def remove(name: String): Unit

object GuildLedger:
  val Off: GuildLedger = new GuildLedger:
    def save(g: GuildRecord): Unit  = ()
    def remove(name: String): Unit = ()

/**
 * 行会（#1603，用户 12-03 定「原版全套，不含攻城」；照原版 M2Server Guild.pas、ObjPlay.pas ClientGuild*、ObjNpc.pas TGuildOfficial）。
 * 跨地图、存数据库，所以归服务端的 Social，世界经 GuildHall 问头衔、关系，建会和宣战由世界收完钱物再来这里登记。
 * 只在一个线程里用；人按角色名认（全服唯一），行会名不分大小写不许重。数在 tables/guild.tsv（GuildRules）。
 *
 * 和原版不同：原版加人、结盟要两人面对面当场成交，本服改成发邀请、对方在 GuildRules.offerMs 内点同意（手机上转向对准人不方便）；
 * 加人不看对方的「允许加入行会」开关（同意就是允许）。
 * 规则（原版）：
 * - 建会：在行会管理员那里交沃玛号角和 100 万金币（数在表里），不能已在行会里，行会名不重；建会的人是掌门人（职位 1）。
 * - 掌门人能：邀请、踢人（踢自己 = 解散，只有自己一人时才行）、改公告、改职位和头衔（原版职位文本，最多 2 个掌门人，可以借此让位）、
 *   提议和解除联盟、在行会管理员那里宣战（3 万金币、3 小时，已在打就重新计时；联盟的不能打）。
 * - 成员能：行会聊天（「!~」开头）、退出行会（掌门人不能退）。
 * - 行会战期间两会的人互杀不算 PK（Justice），名字变色（页面看 GuildView.wars）；行会攻击模式不打本会和联盟（Pk.allows）。
 */
final class Guilds(book: Book, ledger: GuildLedger, saved: Seq[GuildRecord]) extends mir.world.GuildHall:
  /** 行会名 → 行会 */
  private val guilds  = mutable.LinkedHashMap.empty[String, GuildRecord]
  /** 成员名 → 行会名 */
  private val guildOf = mutable.Map.empty[String, String]
  /** 收到入会邀请的人 → 邀请、作废时刻 */
  private val invites = mutable.Map.empty[String, (GuildOffer, Millis)]
  /** (被提议的行会, 提议的行会) → 提议、作废时刻 */
  private val allyOffers = mutable.Map.empty[(String, String), (GuildOffer, Millis)]
  /** 世界那边调的建会、宣战要发的消息：下一次 tick 一起交出去 */
  private val pending = mutable.ArrayBuffer.empty[Letter]
  /** 最近一次 tick 的时刻（邀请的作废时刻按它算） */
  private var now = Millis(0L)

  // 读存档：同名的、已在别的行会里的人跳过；联盟、行会战对着已有的行会清一遍
  saved.foreach { g =>
    if !guilds.contains(g.name) then
      val fresh = g.copy(ranks = g.ranks.map(r => r.copy(members = r.members.filterNot(guildOf.contains))).filter(_.members.nonEmpty))
      if fresh.chiefs.nonEmpty then
        guilds(fresh.name) = fresh
        fresh.members.foreach(guildOf(_) = fresh.name)
  }
  guilds.values.toVector.foreach(g => guilds(g.name) = g.copy(allies = g.allies.filter(guilds.contains), wars = g.wars.filter(w => guilds.contains(w.foe))))

  def all: Iterable[GuildRecord] = guilds.values

  def guildOfMember(who: String): Option[GuildRecord] = guildOf.get(who).flatMap(guilds.get)

  // ---------------- 世界问的（GuildHall） ----------------

  def badge(name: String): Option[GuildTag] =
    guildOfMember(name).flatMap(g => g.rankOf(name).map(r => GuildTag(g.name, r.title)))

  def tie(a: String, b: String): Option[GuildTie] =
    for
      ga <- guildOfMember(a)
      gb <- guildOfMember(b)
      t  <-
        if ga.name == gb.name then Some(GuildTie.Same)
        else if ga.allies.contains(gb.name) && gb.allies.contains(ga.name) then Some(GuildTie.Ally)
        else if ga.atWarWith(gb.name) && gb.atWarWith(ga.name) then Some(GuildTie.War)
        else None
    yield t

  def found(chief: String, raw: String, at: Millis): Either[String, String] =
    for
      _    <- Either.cond(!guildOf.contains(chief), (), "您已经加入其它行会。")
      name <- GuildRules.validName(raw)
      _    <- find(name).map(g => s"已经有叫 ${g.name} 的行会了").toLeft(())
    yield
      val g = GuildRecord(name, Nil, Vector(GuildRank(GuildRules.ChiefRank, GuildRules.chiefTitle, Vector(chief))), Nil, Nil, at)
      store(g)
      guildOf(chief) = name
      invites.remove(chief)
      pending ++= refresh(g) :+ Letter(chief, ServerMsg.Notice(s"行会 $name 建立了，你是掌门人。按「行会」键打开行会窗口邀请成员。", Tone.Good))
      name

  def declareWar(chief: String, raw: String, at: Millis): Either[String, String] =
    for
      mine <- chiefOf(chief)
      foe  <- find(raw).toRight(s"找不到行会 ${raw.trim}")
      _    <- Either.cond(foe.name != mine.name, (), "不能和自己的行会开战")
      _    <- Either.cond(!mine.allies.contains(foe.name), (), s"${foe.name} 是联盟行会，不能开战（先解除联盟）")
    yield
      val ends     = Millis(at.value + GuildRules.warMs)
      val extended = mine.atWarWith(foe.name)
      val minutes  = GuildRules.warMs / 60_000
      def fight(g: GuildRecord, other: String) = g.copy(wars = g.wars.filterNot(_.foe == other) :+ GuildWar(other, ends))
      val a = fight(mine, foe.name)
      val b = fight(foe, mine.name)
      store(a)
      store(b)
      val what = if extended then s"延长了，从现在起再打 $minutes 分钟" else s"开始了，持续 $minutes 分钟：两会的人在安全区外互杀不算 PK"
      pending ++= refresh(a) ++ refresh(b) ++
        tell(a, s"***和行会 ${b.name} 的行会战$what", Tone.Bad) ++ tell(b, s"***和行会 ${a.name} 的行会战$what", Tone.Bad)
      foe.name

  // ---------------- 上下线、时钟 ----------------

  def viewOf(name: String): Option[GuildView] =
    for
      g <- guildOfMember(name)
      r <- g.rankOf(name)
    yield GuildView(
      g.name, r.rank, r.title, g.notice,
      g.ranks.toList.map(k => GuildRankView(k.rank, k.title, k.members.toList.map(m => GuildMemberView(m, book.isOnline(m))))),
      g.allies, g.wars.map(w => GuildWarView(w.foe, w.endsAt))
    )

  /** 上线（偏好已进 book）：自己的行会、会里的人看到他上线；有行会战时提醒（原版「X 行会正在和您的行会战斗」） */
  def online(name: String): Vector[Letter] =
    Vector(state(name)) ++ guildOfMember(name).toVector.flatMap { g =>
      refresh(g).filter(_.to != name) ++ g.wars.map(w => Letter(name, ServerMsg.Notice(s"***行会 ${w.foe} 正在和你的行会打行会战", Tone.Bad)))
    }

  /** 下线（已从 book 去掉之后调）：会里的人看到他下线；他手上的邀请作废 */
  def offline(name: String): Vector[Letter] =
    invites.remove(name)
    guildOfMember(name).toVector.flatMap(refresh)

  /** 推进时钟：过期的邀请、提议作废，到点的行会战结束；交出世界那边建会、宣战攒下的消息。 */
  def tick(at: Millis): Vector[Letter] =
    now = at
    invites.filterInPlace((_, o) => o._2.value > at.value)
    allyOffers.filterInPlace((_, o) => o._2.value > at.value)
    val ended = guilds.values.toVector.flatMap { g =>
      val (over, going) = g.wars.partition(_.endsAt.value <= at.value)
      if over.isEmpty then Vector.empty
      else
        val next = g.copy(wars = going)
        store(next)
        refresh(next) ++ over.flatMap(w => tell(next, s"***和行会 ${w.foe} 的行会战结束了", Tone.System))
    }
    val out = pending.toVector ++ ended
    pending.clear()
    out

  /** 删角色前（#1603）：掌门人不能删（先让位或解散），成员从行会里去掉 */
  def forget(name: String): Either[String, Vector[Letter]] =
    guildOfMember(name) match
      case None                       => Right(Vector.empty)
      case Some(g) if g.isChief(name) => Left(s"这个角色是行会 ${g.name} 的掌门人：先在行会窗口把掌门人让给别人（或解散行会）再删")
      case Some(g)                    => Right(drop(g, name, s"$name 离开了行会"))

  // ---------------- 指令 ----------------

  def handle(me: String, cmd: SocialCmd, dir: Directory): Vector[Letter] = cmd match
    case SocialCmd.GuildInvite(name)          => invite(me, name, dir.online)
    case SocialCmd.GuildReply(offer, accept)  => reply(me, offer, accept)
    case SocialCmd.GuildExpel(name)           => expel(me, name)
    case SocialCmd.GuildLeave                 => leave(me)
    case SocialCmd.GuildNotice(lines)         => notice(me, lines)
    case SocialCmd.GuildRanks(text)           => ranks(me, text)
    case SocialCmd.GuildSay(text)             => say(me, text)
    case SocialCmd.GuildAlly(guild)           => ally(me, guild)
    case SocialCmd.GuildBreakAlly(guild)      => breakAlly(me, guild)
    case _                                    => Vector.empty

  private def invite(me: String, raw: String, find: String => Option[Seen]): Vector[Letter] =
    attempt(me) {
      for
        g <- chiefOf(me)
        _ <- Either.cond(g.members.size < GuildRules.membersMax, (), s"行会已经满了（最多 ${GuildRules.membersMax} 人）")
        s <- find(raw.trim).toRight(s"${raw.trim} 不在线")
        _ <- Either.cond(s.name != me, (), "不能邀请自己")
        _ <- guildOfMember(s.name).map(o => if o.name == g.name then s"${s.name} 已经是本会的人了" else s"${s.name} 已经加入了别的行会").toLeft(())
      yield
        val offer = GuildOffer.Join(g.name, me)
        invites(s.name) = (offer, Millis(now.value + GuildRules.offerMs))
        Vector(
          Letter(s.name, ServerMsg.GuildOffered(offer)),
          Letter(me, ServerMsg.Notice(s"已邀请 ${s.name} 加入行会，等他同意", Tone.System))
        )
    }

  private def reply(me: String, offer: GuildOffer, accept: Boolean): Vector[Letter] = offer match
    case o: GuildOffer.Join =>
      invites.get(me).filter(_._1 == o) match
        case None => Social.refuse(me, "这个邀请已经过期了")
        case Some(_) =>
          invites.remove(me)
          if !accept then Vector(Letter(o.from, ServerMsg.Notice(s"$me 没有接受加入行会的邀请", Tone.System)))
          else
            attempt(me) {
              for
                g <- find(o.guild).toRight(s"行会 ${o.guild} 已经没有了")
                _ <- Either.cond(!guildOf.contains(me), (), "您已经加入其它行会。")
                _ <- Either.cond(g.members.size < GuildRules.membersMax, (), s"行会 ${g.name} 已经满了")
              yield
                val next = g.joined(me)
                store(next)
                guildOf(me) = next.name
                refresh(next) ++ tell(next, s"$me 加入了行会", Tone.Good)
            }
    case o: GuildOffer.Ally =>
      attempt(me) {
        for
          mine <- chiefOf(me)
          _    <- allyOffers.remove((mine.name, o.guild)).filter(_._1 == o).toRight("这个结盟提议已经过期了")
          out  <-
            if !accept then Right(Vector(Letter(o.from, ServerMsg.Notice(s"行会 ${mine.name} 没有接受结盟", Tone.System))))
            else
              for
                other <- find(o.guild).toRight(s"行会 ${o.guild} 已经没有了")
                _     <- allyBlock(mine, other).toLeft(())
              yield
                val a = mine.copy(allies = mine.allies :+ other.name)
                val b = other.copy(allies = other.allies :+ mine.name)
                store(a)
                store(b)
                refresh(a) ++ refresh(b) ++ tell(a, s"行会 ${b.name} 和你的行会结盟了", Tone.Good) ++ tell(b, s"行会 ${a.name} 和你的行会结盟了", Tone.Good)
        yield out
      }

  private def expel(me: String, raw: String): Vector[Letter] =
    attempt(me) {
      for
        g   <- chiefOf(me)
        who <- Social.pick(g.members, raw).toRight(s"${raw.trim} 不是本会的人")
        out <-
          if who != me then Right(drop(g, who, s"$who 被开除出行会") :+ Letter(who, ServerMsg.Notice(s"你被开除出行会 ${g.name}", Tone.Bad)))
          else if g.members.size == 1 then Right(disband(g))
          else Left("行会里还有别人，掌门人不能开除自己：要解散先把别人都请出去，要让位用「编辑职位」")
      yield out
    }

  private def leave(me: String): Vector[Letter] =
    attempt(me) {
      for
        g <- guildOfMember(me).toRight("你没有加入行会")
        _ <- Either.cond(!g.isChief(me), (), "掌门人不能退出行会：先用「编辑职位」让位，或把别人都请出去后解散")
      yield drop(g, me, s"$me 退出了行会") :+ Letter(me, ServerMsg.Notice(s"你退出了行会 ${g.name}", Tone.System))
    }

  private def notice(me: String, lines: List[String]): Vector[Letter] =
    attempt(me) {
      chiefOf(me).map { g =>
        val kept = lines.map(_.trim).foldLeft((Vector.empty[String], GuildRules.noticeMaxChars)) { case ((acc, left), l) =>
          if left <= 0 then (acc, left) else (acc :+ l.take(left), left - l.length)
        }._1
        val next = g.copy(notice = kept.reverse.dropWhile(_.isEmpty).reverse.toList)
        store(next)
        refresh(next) ++ tell(next, s"$me 改了行会公告", Tone.System)
      }
    }

  private def ranks(me: String, text: String): Vector[Letter] =
    attempt(me) {
      for
        g    <- chiefOf(me)
        read <- GuildRules.parseRanks(text)
        next  = read.filter(_.members.nonEmpty).sortBy(_.rank)
        _    <- Either.cond(next != g.ranks, (), "职位没有改动")
        _    <- GuildRules.rankProblem(g.ranks, next, book.isOnline).toLeft(())
      yield
        val updated = g.copy(ranks = next)
        store(updated)
        refresh(updated) ++ tell(updated, s"$me 调整了行会职位", Tone.System)
    }

  private def say(me: String, text: String): Vector[Letter] =
    val t = text.trim.take(mir.tuning.Tuning.current.social(mir.tuning.SocialParams.sayMaxChars))
    if t.isEmpty then Vector.empty
    else
      guildOfMember(me) match
        case None    => Social.refuse(me, "你还没有加入行会（「!~」开头是行会聊天）。")
        case Some(g) => g.members.filter(book.isOnline).map(Letter(_, ServerMsg.Chat(me, t, ChatKind.Guild)))

  private def ally(me: String, raw: String): Vector[Letter] =
    attempt(me) {
      for
        mine   <- chiefOf(me)
        other  <- find(raw).toRight(s"找不到行会 ${raw.trim}")
        _      <- allyBlock(mine, other).toLeft(())
        chiefs  = other.chiefs.filter(book.isOnline)
        _      <- Either.cond(chiefs.nonEmpty, (), s"行会 ${other.name} 的掌门人都不在线，等他们上线再提")
      yield
        val offer = GuildOffer.Ally(mine.name, me)
        allyOffers((other.name, mine.name)) = (offer, Millis(now.value + GuildRules.offerMs))
        chiefs.map(Letter(_, ServerMsg.GuildOffered(offer))) :+
          Letter(me, ServerMsg.Notice(s"已向行会 ${other.name} 提议结盟，等对方掌门人同意", Tone.System))
    }

  private def breakAlly(me: String, raw: String): Vector[Letter] =
    attempt(me) {
      for
        mine  <- chiefOf(me)
        other <- find(raw).filter(o => mine.allies.contains(o.name)).toRight(s"${raw.trim} 不是联盟行会")
      yield
        val a = mine.copy(allies = mine.allies.filterNot(_ == other.name))
        val b = other.copy(allies = other.allies.filterNot(_ == mine.name))
        store(a)
        store(b)
        refresh(a) ++ refresh(b) ++ tell(a, s"和行会 ${b.name} 的联盟解除了", Tone.System) ++ tell(b, s"行会 ${a.name} 解除了和你的行会的联盟", Tone.System)
    }

  // ---------------- 内部 ----------------

  /** 两个行会为什么不能结盟（原版 ClientGuildAlly：不是同一个、没在打仗） */
  private def allyBlock(mine: GuildRecord, other: GuildRecord): Option[String] =
    if other.name == mine.name then Some("不能和自己的行会结盟")
    else if mine.allies.contains(other.name) then Some(s"已经和行会 ${other.name} 结盟了")
    else Option.when(mine.atWarWith(other.name))(s"正在和行会 ${other.name} 打行会战，不能结盟")

  /** 按名字找行会：不分大小写，优先完全一样的 */
  private def find(raw: String): Option[GuildRecord] =
    val n = raw.trim
    guilds.get(n).orElse(guilds.values.find(_.name.equalsIgnoreCase(n)))

  /** me 所在的行会，而且他是掌门人 */
  private def chiefOf(me: String): Either[String, GuildRecord] =
    guildOfMember(me) match
      case None                     => Left("你没有加入行会")
      case Some(g) if g.isChief(me) => Right(g)
      case Some(_)                  => Left("只有掌门人才能这样做")

  /** 失败就回原因给 me */
  private def attempt(me: String)(f: => Either[String, Vector[Letter]]): Vector[Letter] =
    f.fold(why => Social.refuse(me, why), identity)

  private def store(g: GuildRecord): Unit =
    guilds(g.name) = g
    ledger.save(g)

  /** 去掉一个人（踢、退、删角色）：他收到「不在行会」，会里的人收到新的行会和一句话 */
  private def drop(g: GuildRecord, who: String, note: String): Vector[Letter] =
    val next = g.without(who)
    store(next)
    guildOf.remove(who)
    Vector(Letter(who, ServerMsg.Guild(None))) ++ refresh(next) ++ tell(next, note, Tone.System)

  /** 解散（原版 CancelGuld：只剩掌门人一个）：别的行会忘掉和它的联盟、行会战 */
  private def disband(g: GuildRecord): Vector[Letter] =
    guilds.remove(g.name)
    ledger.remove(g.name)
    g.members.foreach(guildOf.remove)
    val touched = guilds.values.filter(o => o.allies.contains(g.name) || o.atWarWith(g.name)).toVector.map(_.forget(g.name))
    touched.foreach(store)
    g.members.flatMap(m => Vector(Letter(m, ServerMsg.Guild(None)), Letter(m, ServerMsg.Notice(s"行会 ${g.name} 解散了", Tone.System)))) ++
      touched.flatMap(refresh)

  private def state(name: String): Letter = Letter(name, ServerMsg.Guild(viewOf(name)))

  /** 会里在线的人都收到新的行会 */
  private def refresh(g: GuildRecord): Vector[Letter] = g.members.filter(book.isOnline).map(state)

  /** 告诉会里在线的人一句话（原版 SendGuildMsg） */
  private def tell(g: GuildRecord, text: String, tone: Tone): Vector[Letter] =
    g.members.filter(book.isOnline).map(Letter(_, ServerMsg.Notice(text, tone)))
