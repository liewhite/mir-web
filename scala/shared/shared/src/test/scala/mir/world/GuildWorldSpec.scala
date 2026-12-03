package mir.world

import mir.core.*
import mir.data.*
import mir.model.*
import mir.protocol.*
import mir.rules.{GuildRules, Pk, Rng}
import mir.social.Social
import mir.terrain.Terrain
import mir.testkit.TestFiles
import zio.test.*

/** 行会在世界这边（#1603）：行会管理员建会、宣战收钱收物，头顶和查看装备的行会名，行会攻击模式，行会战里互杀不算 PK。 */
object GuildWorldSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  private val town = MapId("3")
  /** 不在数据表里的空地（没有安全区） */
  private val open = MapDef(MapId("T"), "T", "测试", Set.empty, 60, 60)

  private def world(md: MapDef, social: Social): World =
    World(catalog, md, Terrain.open(md.width, md.height), Rng.seeded(3), UidSource.counter(1_000_000), Millis(0), social, hall = social)

  private def join(w: World, social: Social, name: String, at: Cell): Player =
    val d = CharacterData.newbie(catalog, name, Job.Warrior, Sex.Male, UidSource.counter(name.hashCode.abs.toLong * 1000))
    val p = w.player(w.join(d.copy(place = Place(w.mapId, at)))).get
    social.online(name, SocialPrefs())
    p.stats = p.stats.copy(maxHp = 100_000)
    p.hp = 100_000
    p.arrivedAt = Millis(-Pk.ArrivalGraceMs)
    p

  private def refusals(w: World, p: Player): Vector[String] =
    w.flush().messages.getOrElse(p.id, Vector.empty).collect { case ServerMsg.Refused(why, _) => why }

  private def give(w: World, p: Player, item: String): Unit =
    val d = catalog.item(ItemName(item)).get
    p.bag(p.bag.indexWhere(_.isEmpty)) = Some(ItemInstance.fresh(w.newUid(), d))

  def spec = suite("行会在世界里（#1603）")(
    test("游戏数据：盟重有一个行会管理员；建会物品在物品表里") {
      assertTrue(
        catalog.data.merchants.count(m => m.service == MerchantService.Guild && m.map == town) == 1,
        catalog.item(ItemName(GuildRules.foundItem)).isDefined
      )
    },
    test("行会管理员建会：金币、建会物品不够都不建、不收；够了建成、收一件物品和金币，头顶带「行会名[头衔]」") {
      val social = Social()
      val w      = world(catalog.map(town).get, social)
      val npc    = w.actorsNow.collectFirst { case n: Npc if n.defn.service == MerchantService.Guild => n }.get
      val p      = join(w, social, "甲", npc.cell.step(Dir.Down))
      p.gold = Gold(GuildRules.foundGold - 1)
      give(w, p, GuildRules.foundItem)
      w.handle(p.id, GameCmd.FoundGuild(npc.id, "天下"))
      val poor = refusals(w, p)
      p.gold = Gold(GuildRules.foundGold + 5)
      w.handle(p.id, GameCmd.FoundGuild(npc.id, "a b"))
      val badName = refusals(w, p)
      val keptHorn = p.bag.flatten.exists(_.name.value == GuildRules.foundItem)
      w.handle(p.id, GameCmd.FoundGuild(npc.id, "天下"))
      w.tick(Millis(50))
      val look = p.look
      w.handle(p.id, GameCmd.FoundGuild(npc.id, "又一个"))
      val again = refusals(w, p)
      assertTrue(
        poor.exists(_.contains("金币")), badName.nonEmpty, keptHorn,
        p.gold == Gold(5), !p.bag.flatten.exists(_.name.value == GuildRules.foundItem),
        look match { case h: Look.Human => h.guild.contains(GuildTag("天下", GuildRules.chiefTitle)); case _ => false },
        again.nonEmpty
      )
    },
    test("行会管理员宣战：掌门人交金币，两会开战；不是掌门人的不收钱") {
      val social = Social()
      val w      = world(catalog.map(town).get, social)
      val npc    = w.actorsNow.collectFirst { case n: Npc if n.defn.service == MerchantService.Guild => n }.get
      val a      = join(w, social, "甲", npc.cell.step(Dir.Down))
      val b      = join(w, social, "乙", npc.cell.step(Dir.Up))
      social.found("甲", "天下", w.now)
      social.found("乙", "霸业", w.now)
      val c      = join(w, social, "丙", npc.cell.step(Dir.Left))
      a.gold = Gold(GuildRules.warGold)
      c.gold = Gold(GuildRules.warGold)
      w.handle(c.id, GameCmd.DeclareWar(npc.id, "天下"))
      val noGuild = refusals(w, c)
      w.handle(a.id, GameCmd.DeclareWar(npc.id, "霸业"))
      assertTrue(noGuild.nonEmpty, c.gold == Gold(GuildRules.warGold), a.gold == Gold(0), social.tie("甲", "乙").contains(GuildTie.War))
    },
    test("行会攻击模式：不打本会和联盟的人（和他们的宝宝），别的人照打；行会战里互杀不加 PK 值、在安全区外才算") {
      val social = Social()
      val w      = world(open, social)
      val a      = join(w, social, "甲", Cell(30, 30))
      val mate   = join(w, social, "乙", Cell(31, 30))
      val foe    = join(w, social, "丙", Cell(30, 31))
      val other  = join(w, social, "丁", Cell(29, 30))
      social.found("甲", "天下", w.now)
      social.handle("甲", SocialCmd.GuildInvite("乙"), mir.social.Directory.onlineOnly(n => Some(mir.social.Seen(n, true))))
      social.handle("乙", SocialCmd.GuildReply(GuildOffer.Join("天下", "甲"), accept = true), mir.social.Directory.onlineOnly(_ => None))
      social.found("丙", "霸业", w.now)
      a.attackMode = AttackMode.Guild
      val modeOk = !w.canAttack(a, mate) && w.canAttack(a, foe) && w.canAttack(a, other)
      social.declareWar("甲", "霸业", w.now)
      a.attackMode = AttackMode.All
      foe.hp = 1
      w.vitals.strike(Some(a), foe, Blow(Defence.Pierce, 10))
      val warKill = foe.dead && a.pkPoints == 0
      other.hp = 1
      w.vitals.strike(Some(a), other, Blow(Defence.Pierce, 10))
      assertTrue(modeOk, warKill, other.dead, a.pkPoints == Pk.KillPoints)
    },
    test("查看装备带行会名和头衔") {
      val social = Social()
      val w      = world(open, social)
      val a      = join(w, social, "甲", Cell(30, 30))
      val b      = join(w, social, "乙", Cell(31, 30))
      social.found("乙", "天下", w.now)
      w.tick(Millis(50))
      w.flush()
      w.handle(a.id, GameCmd.Inspect(b.id))
      val got = w.flush().messages.getOrElse(a.id, Vector.empty).collectFirst { case ServerMsg.Inspected(v) => v.guild }
      assertTrue(got.contains(Some(GuildTag("天下", GuildRules.chiefTitle))))
    }
  )
