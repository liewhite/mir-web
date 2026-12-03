package mir.social

import mir.core.Millis
import mir.model.{GuildTie, SocialPrefs}
import mir.protocol.*
import mir.rules.{GuildRank, GuildRules}
import zio.test.*

import scala.collection.mutable

/** 行会（#1603）：建会、邀请入会、开除、退出、解散、公告、职位、聊天、结盟、行会战、存档往返、删角色。 */
object GuildsSpec extends ZIOSpecDefault:
  /** 记下存了什么的账本 */
  private final class Ledger extends GuildLedger:
    val saved   = mutable.LinkedHashMap.empty[String, GuildRecord]
    val removed = mutable.ArrayBuffer.empty[String]
    def save(g: GuildRecord): Unit  = saved(g.name) = g
    def remove(name: String): Unit =
      saved.remove(name)
      removed += name

  /** 一群在线的人 */
  private final class Town(online: Seq[String], saved: Seq[GuildRecord] = Nil):
    val ledger = Ledger()
    val s      = Social(ledger, saved)
    var here   = online.toSet
    var now    = Millis(1_000L)
    online.foreach(s.online(_, SocialPrefs()))
    s.tick(now)
    val dir = Directory.onlineOnly(n => Social.pick(here, n).map(Seen(_, true)))
    def run(me: String, c: SocialCmd): Vector[Letter] = s.handle(me, c, dir)
    def tick(ms: Long): Vector[Letter] =
      now = Millis(now.value + ms)
      s.tick(now)
    def go(n: String): Vector[Letter] =
      here -= n
      s.offline(n)
    def come(n: String): Vector[Letter] =
      here += n
      s.online(n, SocialPrefs())
    /** 建一个行会并把 members 都拉进来（邀请 + 同意） */
    def guild(name: String, chief: String, members: String*): Unit =
      if s.found(chief, name, now).isLeft then throw new AssertionError(s"建不了行会 $name")
      s.tick(now)
      members.foreach { m =>
        run(chief, SocialCmd.GuildInvite(m))
        run(m, SocialCmd.GuildReply(GuildOffer.Join(name, chief), accept = true))
      }

  private def refused(out: Vector[Letter], me: String): Option[String] =
    out.collectFirst { case Letter(`me`, ServerMsg.Refused(why, _)) => why }

  private def view(out: Vector[Letter], who: String): Option[Option[GuildView]] =
    out.collect { case Letter(`who`, ServerMsg.Guild(g)) => g }.lastOption

  private def noticed(out: Vector[Letter], who: String): List[String] =
    out.collect { case Letter(`who`, ServerMsg.Notice(t, _)) => t }.toList

  def spec = suite("行会（#1603）")(
    test("guild.tsv 内置的值照原版默认配置（建会 100 万 + 沃玛号角、宣战 3 万打 3 小时、200 人、最多 2 个掌门人）") {
      assertTrue(
        GuildRules.foundGold == 1_000_000, GuildRules.foundItem == "沃玛号角", GuildRules.warGold == 30_000,
        GuildRules.warMs == 3 * 3_600_000L, GuildRules.membersMax == 200, GuildRules.chiefsMax == 2,
        GuildRules.memberRank == 99, GuildRules.rankMax == 99, GuildRules.nameMaxBytes == 16,
        mir.tuning.GuildParams.check(mir.tuning.Tuning.current(mir.tuning.GuildParams), mir.tuning.Tuning.current.items).isEmpty
      )
    },
    test("建会：建会的人是掌门人（职位 1、表里的头衔），头顶标签；已在行会里、重名（不分大小写）、名字不合规都不行") {
      val t   = Town(Seq("甲", "乙"))
      val ok  = t.s.found("甲", " 天下 ", t.now)
      val out = t.tick(50)
      assertTrue(
        ok == Right("天下"),
        view(out, "甲").flatten.exists(v => v.name == "天下" && v.chief && v.title == GuildRules.chiefTitle),
        t.s.badge("甲").contains(GuildTag("天下", GuildRules.chiefTitle)),
        t.s.found("甲", "另一个", t.now).isLeft,
        t.s.found("乙", "天下", t.now).left.exists(_.contains("已经有")),
        t.s.found("乙", "ab c", t.now).isLeft,
        t.s.found("乙", "一二三四五六七八九", t.now).left.exists(_.contains("太长")),
        t.ledger.saved.keySet == Set("天下")
      )
    },
    test("邀请入会：只有掌门人能邀请在线、没入会的人；对方同意才进（放进新成员职位），拒绝、过期都不进") {
      val t = Town(Seq("甲", "乙", "丙", "丁"))
      t.guild("天下", "甲")
      val byMember = refused(t.run("乙", SocialCmd.GuildInvite("丙")), "乙")
      val offline  = refused(t.run("甲", SocialCmd.GuildInvite("戊")), "甲")
      val sent     = t.run("甲", SocialCmd.GuildInvite("乙"))
      val offer    = GuildOffer.Join("天下", "甲")
      val joined   = t.run("乙", SocialCmd.GuildReply(offer, accept = true))
      t.run("甲", SocialCmd.GuildInvite("丙"))
      val no       = t.run("丙", SocialCmd.GuildReply(offer, accept = false))
      t.run("甲", SocialCmd.GuildInvite("丁"))
      t.tick(GuildRules.offerMs + 50)
      val late     = t.run("丁", SocialCmd.GuildReply(offer, accept = true))
      assertTrue(
        byMember.isDefined, offline.exists(_.contains("不在线")),
        sent.contains(Letter("乙", ServerMsg.GuildOffered(offer))),
        view(joined, "乙").flatten.exists(v => v.rank == GuildRules.memberRank && v.title == GuildRules.memberTitle && v.members.map(_.name) == List("甲", "乙")),
        noticed(joined, "甲").exists(_.contains("乙 加入了行会")),
        noticed(no, "甲").exists(_.contains("丙 没有接受")), t.s.badge("丙").isEmpty,
        refused(late, "丁").exists(_.contains("过期")), t.s.badge("丁").isEmpty,
        refused(t.run("甲", SocialCmd.GuildInvite("乙")), "甲").exists(_.contains("本会"))
      )
    },
    test("开除、退出、解散：掌门人开除别人；成员能退出、掌门人不能；掌门人开除自己只在只剩自己时 = 解散（别的行会忘掉和它的联盟、行会战）") {
      val t = Town(Seq("甲", "乙", "丙", "丁"))
      t.guild("天下", "甲", "乙", "丙")
      t.guild("霸业", "丁")
      t.s.declareWar("丁", "天下", t.now)
      val kick     = t.run("甲", SocialCmd.GuildExpel("乙"))
      val chiefOut = refused(t.run("甲", SocialCmd.GuildLeave), "甲")
      val left     = t.run("丙", SocialCmd.GuildLeave)
      val selfBusy = refused(t.run("丙", SocialCmd.GuildExpel("丙")), "丙")
      val alone    = t.run("甲", SocialCmd.GuildExpel("甲"))
      assertTrue(
        view(kick, "乙").contains(None), noticed(kick, "乙").exists(_.contains("开除")), t.s.badge("乙").isEmpty,
        chiefOut.exists(_.contains("掌门人不能退出")),
        view(left, "丙").contains(None), view(left, "甲").flatten.exists(_.members.map(_.name) == List("甲")),
        selfBusy.isDefined,
        view(alone, "甲").contains(None), t.s.allGuilds.map(_.name).toList == List("霸业"),
        t.ledger.removed.toList == List("天下"), t.s.guildView("丁").exists(_.wars.isEmpty)
      )
    },
    test("掌门人还有别人时开除自己不行") {
      val t = Town(Seq("甲", "乙"))
      t.guild("天下", "甲", "乙")
      assertTrue(refused(t.run("甲", SocialCmd.GuildExpel("甲")), "甲").exists(_.contains("还有别人")), t.s.badge("甲").isDefined)
    },
    test("公告：掌门人改，全会收到；成员改不了；超长截到表里的字数") {
      val t   = Town(Seq("甲", "乙"))
      t.guild("天下", "甲", "乙")
      val out = t.run("甲", SocialCmd.GuildNotice(List("今晚 8 点集合", "", "啊" * (GuildRules.noticeMaxChars + 10), "")))
      val got = view(out, "乙").flatten.map(_.notice)
      assertTrue(
        got.exists(n => n.head == "今晚 8 点集合" && n.map(_.length).sum <= GuildRules.noticeMaxChars && n.last.nonEmpty),
        refused(t.run("乙", SocialCmd.GuildNotice(List("x"))), "乙").exists(_.contains("掌门人"))
      )
    },
    test("职位文本：原版格式往返；改头衔、挪职位（让位）生效；加人删人、没掌门人、掌门人太多、职位号重复都不行") {
      val t     = Town(Seq("甲", "乙", "丙"))
      t.guild("天下", "甲", "乙", "丙")
      val ranks = t.s.allGuilds.head.ranks
      val text  = GuildRules.formatRanks(ranks)
      val back  = GuildRules.parseRanks(text)
      def edit(s: String) = t.run("甲", SocialCmd.GuildRanks(s))
      val noAdd    = refused(edit(text + "\n丁"), "甲")
      val noChief  = refused(edit("#2 <长老>\n甲 乙 丙"), "甲")
      val tooMany  = refused(edit("#1 <掌门人>\n甲,乙,丙"), "甲")
      val dupNo    = refused(edit("#1 <掌门人>\n甲\n#1 <副>\n乙 丙"), "甲")
      val badTitle = refused(edit("#1 <>\n甲\n#5 <x>\n乙 丙"), "甲")
      val ok       = edit("#1 <会长>\n甲\n乙\n#5 <护法>\n丙")
      // 让位：乙一人当掌门人，甲降到护法
      val handed   = t.run("乙", SocialCmd.GuildRanks("#1 <会长>\n乙\n#5 <护法>\n甲 丙"))
      assertTrue(
        back == Right(ranks), text.startsWith(s"#1 <${GuildRules.chiefTitle}>"),
        noAdd.exists(_.contains("加人")), noChief.exists(_.contains("不能空")), tooMany.exists(_.contains("最多")),
        dupNo.exists(_.contains("重复")), badTitle.exists(_.contains("头衔")),
        view(ok, "丙").flatten.exists(v => v.title == "护法" && v.rank == 5), t.s.badge("乙").contains(GuildTag("天下", "会长")),
        view(handed, "甲").flatten.exists(v => !v.chief && v.title == "护法"), t.s.guildView("乙").exists(_.chief),
        refused(t.run("甲", SocialCmd.GuildRanks("#1 <会长>\n甲\n#5 <护法>\n乙 丙")), "甲").exists(_.contains("掌门人"))
      )
    },
    test("行会聊天：发给本会在线的人；没入会的被拒") {
      val t = Town(Seq("甲", "乙", "丙"))
      t.guild("天下", "甲", "乙")
      val out = t.run("乙", SocialCmd.GuildSay("  集合  "))
      assertTrue(
        out.toSet == Set(Letter("甲", ServerMsg.Chat("乙", "集合", ChatKind.Guild)), Letter("乙", ServerMsg.Chat("乙", "集合", ChatKind.Guild))),
        refused(t.run("丙", SocialCmd.GuildSay("嗨")), "丙").isDefined,
        Speech.command("!~集合") == SocialCmd.GuildSay("集合"), Speech.command("!!集合") == SocialCmd.GroupSay("集合")
      )
    },
    test("结盟：掌门人提议、对方在线掌门人同意才结，关系是 Ally；解除；在打仗的不能结盟") {
      val t = Town(Seq("甲", "乙", "丙", "丁"))
      t.guild("天下", "甲", "丙")
      t.guild("霸业", "乙")
      t.guild("江湖", "丁")
      val asked = t.run("甲", SocialCmd.GuildAlly("霸业"))
      val offer = GuildOffer.Ally("天下", "甲")
      val made  = t.run("乙", SocialCmd.GuildReply(offer, accept = true))
      val tie   = t.s.tie("丙", "乙")
      t.s.declareWar("丁", "天下", t.now)
      val atWar = refused(t.run("甲", SocialCmd.GuildAlly("江湖")), "甲")
      val warAlly = t.s.declareWar("乙", "天下", t.now)
      val broke = t.run("乙", SocialCmd.GuildBreakAlly("天下"))
      assertTrue(
        asked.contains(Letter("乙", ServerMsg.GuildOffered(offer))),
        view(made, "丙").flatten.exists(_.allies == List("霸业")), tie.contains(GuildTie.Ally), t.s.tie("甲", "丙").contains(GuildTie.Same),
        atWar.exists(_.contains("行会战")), warAlly.left.exists(_.contains("联盟")),
        view(broke, "甲").flatten.exists(_.allies.isEmpty), t.s.tie("丙", "乙").isEmpty
      )
    },
    test("行会战：掌门人宣战两会都登记（关系 War），再宣战从现在重新计时，到点结束并通知；成员、自己的行会、找不到的不行") {
      val t = Town(Seq("甲", "乙", "丙"))
      t.guild("天下", "甲", "丙")
      t.guild("霸业", "乙")
      val byMember = t.s.declareWar("丙", "霸业", t.now)
      val self     = t.s.declareWar("甲", "天下", t.now)
      val missing  = t.s.declareWar("甲", "无名", t.now)
      val ok       = t.s.declareWar("甲", "霸业", t.now)
      val started  = t.tick(50)
      t.tick(GuildRules.warMs / 2)
      t.s.declareWar("乙", "天下", t.now)
      val again    = t.tick(50)
      t.tick(GuildRules.warMs - 200)
      val still    = t.s.tie("丙", "乙")
      val over     = t.tick(200)
      assertTrue(
        byMember.isLeft, self.isLeft, missing.isLeft, ok == Right("霸业"),
        noticed(started, "丙").exists(_.contains("开始了")), noticed(started, "乙").exists(_.contains("开始了")),
        view(started, "丙").flatten.exists(_.wars.map(_.foe) == List("霸业")),
        noticed(again, "甲").exists(_.contains("延长")),
        still.contains(GuildTie.War),
        noticed(over, "乙").exists(_.contains("结束")), t.s.tie("丙", "乙").isEmpty
      )
    },
    test("存档往返：账本里的行会开服读回来，成员、职位、联盟、行会战原样；上线收到自己的行会，在打仗的提醒") {
      val t = Town(Seq("甲", "乙", "丙"))
      t.guild("天下", "甲", "丙")
      t.guild("霸业", "乙")
      t.run("甲", SocialCmd.GuildNotice(List("公告")))
      t.s.declareWar("甲", "霸业", t.now)
      val again = Social(GuildLedger.Off, t.ledger.saved.values.toSeq)
      val on    = again.online("丙", SocialPrefs())
      assertTrue(
        again.allGuilds.toSet == t.s.allGuilds.toSet,
        view(on, "丙").flatten.exists(v => v.notice == List("公告") && v.wars.map(_.foe) == List("霸业")),
        noticed(on, "丙").exists(_.contains("霸业")),
        again.tie("丙", "乙").contains(GuildTie.War)
      )
    },
    test("成员上下线：会里的人收到新的在线名单") {
      val t   = Town(Seq("甲", "乙"))
      t.guild("天下", "甲", "乙")
      val off = t.go("乙")
      val on  = t.come("乙")
      assertTrue(
        view(off, "甲").flatten.exists(_.members == List(GuildMemberView("甲", true), GuildMemberView("乙", false))),
        view(on, "甲").flatten.exists(_.members.forall(_.online)), view(on, "乙").flatten.isDefined
      )
    },
    test("删角色：掌门人不让删；成员从行会里去掉") {
      val t = Town(Seq("甲", "乙"))
      t.guild("天下", "甲", "乙")
      assertTrue(
        t.s.forget("甲").isLeft, t.s.forget("乙").isRight, t.s.badge("乙").isEmpty,
        t.s.allGuilds.head.members == Vector("甲"), t.s.forget("路人") == Right(Vector.empty)
      )
    },
    test("职位文本的读法：空行、逗号、全角逗号都行；# 后面不是数报错") {
      assertTrue(
        GuildRules.parseRanks("\n#1 <掌门人>\n甲，乙\n\n#9 <新人>\n丙 丁,戊\n") ==
          Right(Vector(GuildRank(1, "掌门人", Vector("甲", "乙")), GuildRank(9, "新人", Vector("丙", "丁", "戊")))),
        GuildRules.parseRanks("#x <掌门人>").isLeft,
        GuildRules.bytes("ab天下") == 6
      )
    }
  )
