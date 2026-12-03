package mir.rules

import mir.tuning.{GuildParams, Tuning}
import zio.json.*

import java.nio.charset.StandardCharsets

/** 行会的一个职位（#1603，原版 TGuildRank）：职位号（1 是掌门人，小的排前面）、头衔、这个职位上的人（按加入先后）。 */
final case class GuildRank(rank: Int, title: String, members: Vector[String])

object GuildRank:
  given JsonCodec[GuildRank] = DeriveJsonCodec.gen

/**
 * 行会的规矩（#1603，照原版 M2Server Guild.pas、M2Share.CheckGuildName；数在 tables/guild.tsv）：行会名、头衔的写法，
 * 职位文本（掌门人改职位用，原版 SM_SENDGUILDMEMBERLIST 拼出来给客户端编辑、CM_GUILDUPDATERANKINFO 交回来由 TGuild.UpdateRank 读）。
 * 纯函数，服务端和页面共用。
 */
object GuildRules:
  private def k[A](key: GuildParams.Key[A]): A = Tuning.current(GuildParams)(key)

  def foundGold: Int       = k(GuildParams.guildFoundGold)
  def foundItem: String    = k(GuildParams.guildFoundItem)
  def warGold: Int         = k(GuildParams.guildWarGold)
  def warMs: Long          = k(GuildParams.guildWarMs)
  def membersMax: Int      = k(GuildParams.guildMembersMax)
  def chiefsMax: Int       = k(GuildParams.guildChiefsMax)
  def chiefTitle: String   = k(GuildParams.guildChiefTitle)
  def memberRank: Int      = k(GuildParams.guildMemberRank)
  def memberTitle: String  = k(GuildParams.guildMemberTitle)
  def rankMax: Int         = k(GuildParams.guildRankMax)
  def noticeMaxChars: Int  = k(GuildParams.guildNoticeMaxChars)
  def offerMs: Long        = k(GuildParams.guildOfferMs)
  def nameMaxBytes: Int    = k(GuildParams.guildNameMaxBytes)
  def titleMaxBytes: Int   = k(GuildParams.guildTitleMaxBytes)
  /** 掌门人的职位号（原版 nRankNo = 1，是结构不是数值） */
  val ChiefRank: Int       = 1

  /** 按原版客户端（GBK）算的字节数：英文数字 1 个，汉字 2 个 */
  def bytes(s: String): Int = s.length + s.count(c => c.toString.getBytes(StandardCharsets.UTF_8).length > 1)

  /**
   * 行会名（原版 CheckGuildName：不超过 nGuildNameLen 字节、不含空格和 / \ : * " ' < | ? > 这类符号）：
   * 这里和角色名一样只许汉字、字母、数字、下划线（原版禁的符号都不在里面）。
   */
  def validName(raw: String): Either[String, String] =
    val name = raw.trim
    if name.isEmpty then Left("请输入行会名")
    else if !name.forall(ch => Character.isLetterOrDigit(ch) || ch == '_') then Left("行会名只能用汉字、字母、数字和下划线")
    else if bytes(name) > nameMaxBytes then Left(s"行会名太长（最多 $nameMaxBytes 个字母，汉字一个算两个）")
    else Right(name)

  /** 头衔：不空、不含空白和尖括号（职位文本里用它圈头衔）、不超过 titleMaxBytes 字节（原版超长截掉，这里不让改） */
  def titleProblem(title: String): Option[String] =
    if title.isEmpty then Some("头衔不能为空")
    else if title.exists(ch => ch.isWhitespace || ch == RankOpen || ch == RankClose) then Some(s"头衔「$title」里不能有空格和尖括号")
    else Option.when(bytes(title) > titleMaxBytes)(s"头衔「$title」太长（最多 $titleMaxBytes 个字母，汉字一个算两个）")

  // ---------------- 职位文本（原版格式） ----------------

  private val RankMark  = '#'
  private val RankOpen  = '<'
  private val RankClose = '>'

  /**
   * 掌门人编辑用的职位文本（原版客户端 ClientGetSendGuildMemberList 拼的 GuildMembers）：
   * 每个职位一行「#职位号 <头衔>」，下面一行一个人名。
   */
  def formatRanks(ranks: Seq[GuildRank]): String =
    ranks.flatMap(r => s"$RankMark${r.rank} $RankOpen${r.title}$RankClose" +: r.members).mkString("\n")

  /**
   * 读掌门人交回来的职位文本（原版 TGuild.UpdateRank 的读法）：「#职位号 <头衔>」开一个职位，之后的行是这个职位的人
   * （空格、逗号分开都行），空行跳过；第一个职位之前的名字不算。只管写法，职位号、人对不对由 Guilds 查。
   */
  def parseRanks(text: String): Either[String, Vector[GuildRank]] =
    val lines = text.split("\r\n|\r|\n").toVector.map(_.trim).filter(_.nonEmpty)
    lines.foldLeft[Either[String, Vector[GuildRank]]](Right(Vector.empty)) { (acc, line) =>
      acc.flatMap { ranks =>
        if line.head == RankMark then
          val body       = line.tail
          val (no, rest) = body.span(ch => ch != ' ' && ch != RankOpen)
          val title      = rest.dropWhile(_ != RankOpen).drop(1).takeWhile(_ != RankClose).trim
          no.trim.toIntOption.toRight(s"「$line」：# 后面要写职位号").map(n => ranks :+ GuildRank(n, title, Vector.empty))
        else
          val names = line.split("[ ,，]+").toVector.filter(_.nonEmpty)
          Right(ranks.lastOption.fold(ranks)(last => ranks.init :+ last.copy(members = last.members ++ names)))
      }
    }

  /**
   * 新的职位表能不能换上（原版 UpdateRank 的 -2…-7）：current 是现在的，next 是读出来的（已去掉空职位），online 判断在不在线。
   * 人一个不能多、一个不能少（加人、踢人另有按键）；要有职位 1（掌门人）且最多 chiefsMax 人、其中至少一个在线；
   * 职位号不重复、在 1–rankMax；头衔写法见 titleProblem。
   */
  def rankProblem(current: Seq[GuildRank], next: Seq[GuildRank], online: String => Boolean): Option[String] =
    val before = current.flatMap(_.members)
    val after  = next.flatMap(_.members)
    val chiefs = next.filter(_.rank == ChiefRank).flatMap(_.members)
    val nos    = next.map(_.rank)
    if after.size != before.size || after.toSet != before.toSet then Some("不能在这里加人、删人：只能挪职位、改头衔（每个人正好写一次）")
    else if nos.distinct.size != nos.size || nos.exists(n => n < ChiefRank || n > rankMax) then Some(s"职位号重复或不对（要在 $ChiefRank–$rankMax 之间，各不相同）")
    else if chiefs.isEmpty then Some(s"掌门人（职位 $ChiefRank）不能空着")
    else if chiefs.size > chiefsMax then Some(s"一个行会最多 $chiefsMax 个掌门人")
    else if !chiefs.exists(online) then Some("掌门人里至少要有一个在线")
    else next.iterator.map(r => titleProblem(r.title)).collectFirst { case Some(p) => p }
