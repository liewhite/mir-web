package mir.world

import mir.core.*
import mir.data.*
import mir.model.*
import mir.protocol.*
import mir.rules.{Drugs, BlessOil, Rng, TrialRules}
import mir.data.DrugRule
import mir.terrain.Terrain
import mir.testkit.TestFiles
import mir.tuning.{Sheet, Tables, TrialTable}
import zio.test.*

/** 试炼房（#1515）：试炼使者收门票、进房放对手、房里不能用药、打赢发奖励送回、超时送回、没凭证进房送回、超级祝福油。 */
object TrialSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  /** 盟重和两间试炼房，共用一份试炼房登记（和服务端一样） */
  private final class Sim(seed: Long = 1):
    val rooms = TrialRooms(TrialRules.rooms(catalog.data))
    private val uids = UidSource.counter(1_000_000)
    /** 地图都用全空的格子（竞技场真地图上落点、人机刷出点能站另由 GameDataSpec 查） */
    private def open(id: MapId): World =
      val md = catalog.map(id).get
      World(catalog, md, Terrain.open(md.width, md.height), Rng.seeded(seed), uids, Millis(0), desk = rooms)
    val town            = open(TrialRules.ExitMap)
    val worlds          = scala.collection.mutable.Map(town.mapId -> town)
    def world(id: MapId): World = worlds.getOrElseUpdate(id, open(id))
    val log             = scala.collection.mutable.ArrayBuffer.empty[Chronicle]

    /** 推进 ms 毫秒，处理换图；返回每个人（按名字）收到的消息 */
    def run(ms: Long): Map[String, Vector[ServerMsg]] =
      val got = scala.collection.mutable.Map.empty[String, Vector[ServerMsg]].withDefaultValue(Vector.empty)
      (0L until ms by 50L).foreach { _ =>
        worlds.values.toVector.foreach(w => w.tick(w.now + 50))
        settle(got)
      }
      got.toMap.withDefaultValue(Vector.empty)

    def settle(got: scala.collection.mutable.Map[String, Vector[ServerMsg]] = scala.collection.mutable.Map.empty.withDefaultValue(Vector.empty)): Unit =
      var again = true
      while again do
        again = false
        worlds.values.toVector.foreach { w =>
          val names = w.players.map(p => p.id -> p.charName).toMap
          val out = w.flush()
          log ++= out.chronicle
          out.messages.foreach((id, ms) => names.get(id).foreach(n => got(n) = got(n) ++ ms))
          out.departures.foreach { d =>
            again = true
            val to = world(d.to.map)
            to.tick(w.now)
            to.join(d.data, d.carried)
          }
        }

    def cmd(p: Player, c: GameCmd): Vector[ServerMsg] =
      val w = where(p.charName).get
      w.handle(p.id, c)
      val got = scala.collection.mutable.Map.empty[String, Vector[ServerMsg]].withDefaultValue(Vector.empty)
      settle(got)
      got(p.charName)

    def where(name: String): Option[World] = worlds.values.find(_.players.exists(_.charName == name))
    def me(name: String): Player = where(name).flatMap(_.players.find(_.charName == name)).get

    def join(name: String, at: Cell, sex: Sex = Sex.Male, job: Job = Job.Warrior): Player =
      val d = CharacterData.newbie(catalog, name, job, sex, UidSource.counter(name.hashCode.abs.toLong * 1000))
      val p = town.player(town.join(d.copy(place = Place(town.mapId, at)))).get
      p.bag.indices.foreach(p.bag(_) = None)
      p.belt.indices.foreach(p.belt(_) = None)
      p

    def item(n: String): ItemInstance = town.newItem(ItemName(n)).get

  private def master(s: Sim): Npc = s.town.actorsNow.collectFirst { case n: Npc if n.defn.service == MerchantService.Trial => n }.get

  /** 站在试炼使者旁边、包裹里 5 件祖玛档装备（含头盔；另多一个极品力量戒指）和一瓶药，160 万金币 */
  private def ready(s: Sim, name: String = "甲", job: Job = Job.Warrior): (Player, Npc, Vector[ItemInstance]) =
    val n = master(s)
    val p = s.join(name, n.cell.step(Dir.Down), job = job)
    val fancy = s.item("力量戒指").copy(bonus = Some(ItemBonus(dc = 1)))
    val set = Vector(s.item("裁决之杖"), s.item("战神盔甲(男)"), s.item("黑铁头盔"), s.item("绿色项链"), fancy, s.item("力量戒指"))
    (set :+ s.item("金创药(小量)")).zipWithIndex.foreach((it, i) => p.bag(i) = Some(it))
    p.gold = Gold(1_600_000)
    (p, n, set.filterNot(_ eq fancy))

  private def ticketOf(s: Sim, p: Player, tier: GearTier = GearTier.Zuma): Set[ItemUid] =
    TrialRules.ticket(tier, p.bag.flatten, p.gold, catalog.item).toOption.get.uids

  private def refusal(r: Vector[ServerMsg]): Option[String] = r.collectFirst { case ServerMsg.Refused(why, _) => why }

  private def foes(w: World): Vector[Player] = w.characters.collect { case b: Bot => b }

  /** 进一间祖玛档、对手法师的试炼房，返回挑战者（在房里的那个）和房间 */
  private def entered(s: Sim, name: String = "甲", job: Job = Job.Warrior): (Player, World) =
    val (p, n, _) = ready(s, name, job)
    p.level = 40 // 对手和挑战者同级（#1519）：新手 1 级的对手一碰就死
    s.cmd(p, GameCmd.EnterTrial(n.id, GearTier.Zuma, Job.Wizard, ticketOf(s, p)))
    val room = s.where(name).get
    val me   = s.me(name)
    // 新手打不过人机：血加厚，测试只看规则（不让人机先把他打死）
    me.stats = me.stats.copy(maxHp = 10_000_000)
    me.hp = 10_000_000
    (me, room)

  def spec = suite("试炼房（#1515）")(
    test("游戏数据：20 间试炼房（不能用药、没有门、不进传送菜单），盟重有试炼使者，没有门") {
      val rooms = TrialRules.rooms(catalog.data)
      val md    = rooms.flatMap(catalog.map)
      assertTrue(
        rooms.size == 20,
        md.forall(m => m.has(MapFlag.NoDrug) && m.has(MapFlag.Trial) && m.asset == "0137"),
        catalog.data.routes.forall(r => !rooms.contains(r.from) && !rooms.contains(r.to)),
        mir.tuning.Tables.builtin.teleports.rows.forall(t => !rooms.contains(t.map)),
        catalog.merchants.count(m => m.service == MerchantService.Trial && m.map == TrialRules.ExitMap) == 1,
        catalog.item(ItemName("超级祝福油")).exists(d => d.kind == mir.data.ItemKind.Scroll(mir.data.ScrollEffect.SuperBless))
      )
    },
    test("门票：同档任意装备 5 件（头盔也算），先收不是极品的；缺什么列出来") {
      val s = Sim()
      val (p, _, set) = ready(s)
      val ok = TrialRules.ticket(GearTier.Zuma, p.bag.flatten, p.gold, catalog.item)
      p.bag(0) = None // 拿掉裁决、战神盔甲：剩 4 件
      p.bag(1) = None
      val short = TrialRules.ticket(GearTier.Zuma, p.bag.flatten, Gold(100_000), catalog.item)
      val woma  = TrialRules.ticket(GearTier.Woma, p.bag.flatten, p.gold, catalog.item)
      assertTrue(
        ok.map(_.uids) == Right(set.map(_.uid).toSet),
        ok.map(_.fee) == Right(Gold(750_000)),
        short == Left("门票不够，还缺：祖玛档装备 1 件、金币 650000"),
        woma == Left("门票不够，还缺：沃玛档装备 5 件"),
        List("雷霆腰带", "雷霆战靴", "黑铁头盔").forall(n => TrialRules.counts(catalog.item(ItemName(n)).get)),
        !TrialRules.counts(catalog.item(ItemName("护身符")).get),
        TrialRules.offered.map(_._2.fee.value) == List(500_000, 750_000, 1_500_000, 2_000_000, 3_000_000),
        TrialRules.offered.map(_._1) == GearTier.values.toList.filterNot(_ == GearTier.Star), // 星王档不开试炼房（#1705）
        TrialRules.ticket(GearTier.Star, Nil, Gold(1_000_000_000), catalog.item) == Left("星王档没有试炼房")
      )
    },
    test("交门票进房：收走 5 件装备和 75 万金币，送进空着的试炼房，放一个同档、所选职业、和挑战者同级的对手（只带蓝药，#1562）") {
      val s = Sim()
      val (p, n, set) = ready(s)
      p.level = 37
      val r = s.cmd(p, GameCmd.EnterTrial(n.id, GearTier.Zuma, Job.Wizard, set.map(_.uid).toSet))
      val room = s.where("甲").get
      val me   = s.me("甲")
      val foe  = foes(room)
      assertTrue(
        refusal(r).isEmpty,
        room.mapDef.has(MapFlag.Trial),
        me.cell.chebyshev(TrialRules.Entry) <= 2,
        me.gold == Gold(850_000),
        (me.bag.flatten ++ me.belt.flatten).map(_.name.value).toSet == Set("力量戒指", "金创药(小量)"), // 极品力量戒指留着，药进图时挪到快捷栏
        me.trial.exists(_.foe == Job.Wizard),
        foe.size == 1,
        foe.head.job == Job.Wizard,
        foe.head.level == 37, // 和挑战者同级（#1519），不看 bots.tsv 那一档
        foe.head.worn.get(EquipSlot.Weapon).map(_.name.value).contains("骨玉权杖"),
        foe.head.bag.flatten.map(i => i.name.value -> i.count).toList == List("强效魔法药" -> 300), // 试炼房带 trial.tsv 的 300 瓶（#1566），不看 bots.tsv
        s.rooms.busy(room.now) == 1
      )
    },
    test("门票不够、包裹变了、不在试炼使者旁边：都拒绝，什么都不收") {
      val s = Sim()
      val (p, n, set) = ready(s)
      val seen = set.map(_.uid).toSet
      val r1 = s.cmd(p, GameCmd.EnterTrial(n.id, GearTier.Zuma, Job.Wizard, seen.drop(1)))
      val r2 = s.cmd(p, GameCmd.EnterTrial(n.id, GearTier.Redmoon, Job.Wizard, seen))
      s.town.grid.teleportActor(p, n.cell.step(Dir.Down, 10))
      val r3 = s.cmd(p, GameCmd.EnterTrial(n.id, GearTier.Zuma, Job.Wizard, seen))
      assertTrue(
        refusal(r1).contains("包裹里的东西变了，请重新确认要收走的装备"),
        refusal(r2).exists(_.startsWith("门票不够")),
        refusal(r3).contains("离得太远了"),
        s.where("甲").contains(s.town),
        p.gold == Gold(1_600_000),
        p.bag.flatten.size == 7
      )
    },
    test("两个人同时进：各进一间；房间满了不收门票") {
      val s = Sim()
      val (_, roomA) = entered(s, "甲")
      val (_, roomB) = entered(s, "乙")
      // 其余 18 间被别人占着
      TrialRules.rooms(catalog.data).foreach(r => s.rooms.hold(r, "别人", Millis(10_000_000), Millis(0)))
      val (p, n, set) = ready(s, "丙")
      val r = s.cmd(p, GameCmd.EnterTrial(n.id, GearTier.Zuma, Job.Wizard, set.map(_.uid).toSet))
      assertTrue(
        roomA.mapId != roomB.mapId,
        refusal(r).contains("试炼房都有人在用，请稍后再来"),
        p.gold == Gold(1_600_000)
      )
    },
    test("诱惑来的宝宝不进试炼房（进房寄存，出房放回），召唤的照带（用户 12-01 定）") {
      val s = Sim()
      val (p0, n, _) = ready(s)
      val body   = mir.rules.PetBody(100, Span(1, 2), Span(0, 0), Span(0, 0))
      val tamed  = PetData(MonsterName("骷髅"), 100, body, 1)
      val shinsu = PetData(MonsterName("神兽"), 100, body, 1, Some(mir.rules.Summoning(1, 10)))
      val d = s.town.leave(p0.id).get
      val p = s.town.player(s.town.join(d.copy(pets = List(tamed, shinsu)))).get
      s.settle()
      val before = p.followers.size
      s.cmd(p, GameCmd.EnterTrial(n.id, GearTier.Zuma, Job.Wizard, ticketOf(s, p)))
      val room = s.where("甲").get
      val me   = s.me("甲")
      def names(w: World, q: Player) = q.followers.flatMap(w.actor).collect { case m: Monster => m.defn.name.value }.toSet
      val inRoom = names(room, me)
      val parked = me.parkedPets.map(_.kind.value)
      me.bag(10) = Some(s.item("回城卷"))
      s.cmd(me, GameCmd.UseItem(me.bag(10).get.uid))
      val back = s.me("甲")
      assertTrue(
        room.mapDef.has(MapFlag.Trial),
        before == 2,
        inRoom == Set("神兽"),
        parked == List("骷髅"),
        names(s.where("甲").get, back) == Set("骷髅", "神兽"),
        back.parkedPets.isEmpty
      )
    },
    test("房里只许喝蓝药（#1562）：红药、太阳水被拒、药不少；魔法药喝得下、开始回蓝") {
      val s = Sim()
      val (me, room) = entered(s)
      val sun  = s.item("太阳水")
      val mana = s.item("魔法药(中量)")
      me.bag(me.bag.indexWhere(_.isEmpty)) = Some(sun)
      me.bag(me.bag.indexWhere(_.isEmpty)) = Some(mana)
      def has(u: ItemUid) = (me.bag.flatten ++ me.belt.flatten).exists(_.uid == u)
      val pot = (me.bag.flatten ++ me.belt.flatten).find(_.name.value == "金创药(小量)").get
      val r1 = s.cmd(me, GameCmd.UseItem(pot.uid))
      val r2 = s.cmd(me, GameCmd.UseItem(sun.uid))
      val r3 = s.cmd(me, GameCmd.UseItem(mana.uid))
      assertTrue(
        refusal(r1).contains("这里只能喝魔法药"), has(pot.uid),
        refusal(r2).contains("这里只能喝魔法药"), has(sun.uid),
        refusal(r3).isEmpty, !has(mana.uid), me.refill.exists(r => r.pools.mp > 0 && r.pools.hp == 0)
      )
    },
    test("喝药规矩（#1562）：普通图随便喝，试炼房只许只回蓝的，别的不能用药的图一律不许") {
      val town  = catalog.map(TrialRules.ExitMap).get
      val room  = TrialRules.rooms(catalog.data).flatMap(catalog.map).head
      val noDrug = room.copy(flags = Set(MapFlag.NoDrug))
      val red: ItemKind.Potion = ItemKind.Potion(30, 0, false)
      val blue: ItemKind.Potion = ItemKind.Potion(0, 30, false)
      val sun: ItemKind.Potion = ItemKind.Potion(30, 40, true)
      assertTrue(
        Drugs.at(town) == DrugRule.Any, Drugs.at(room) == DrugRule.ManaOnly, Drugs.at(noDrug) == DrugRule.Banned,
        List(red, blue, sun).map(k => DrugRule.ManaOnly.permits(k)) == List(false, true, false),
        List(red, blue, sun).forall(k => DrugRule.Any.permits(k)), !List(red, blue, sun).exists(k => DrugRule.Banned.permits(k))
      )
    },
    test("试炼房的人机会喝蓝药（#1562）：蓝少了喝一瓶强效魔法药") {
      val s = Sim()
      val (me, room) = entered(s)
      val foe = foes(room).head
      foe.mp = 1
      s.run(2000)
      val left = foe.bag.flatten.find(_.name.value == "强效魔法药").map(_.count).getOrElse(0)
      assertTrue(left < 300)
    },
    test("试炼房的法师人机蓝药够打满限时（#1566）：对着站桩的挑战者放 9 分半冰咆哮，药还没喝完、还放得出冰咆哮") {
      val s = Sim()
      val (me, room) = entered(s)
      val foe = foes(room).head
      def potions = foe.bag.flatten.find(_.name.value == "强效魔法药").map(_.count).getOrElse(0)
      (1 to 57).foreach { _ =>
        me.hp = me.stats.maxHp // 挑战者一直站着挨打
        s.run(10_000)
      }
      assertTrue(
        s.where("甲").contains(room), foe.hp > 0,
        potions > 0,                // 没喝完（实测 9 分半喝掉约 160 瓶）
        potions < 300 - 30,         // 一直在放魔法、一直在喝（#1772 起法师人机打人先寒冰掌减速，寒冰掌省蓝，9 分半约喝 50 瓶；之前约 160 瓶）
        foe.mp >= 42                // 还放得出冰咆哮
      )
    },
    test("房里不能随机传送（#1560）：随机传送卷被拒、不扣卷、人不动，数值表放开随机卷也不管用；瞬息移动同样不许") {
      val s = Sim()
      val (me, room) = entered(s, job = Job.Wizard)
      val scroll = s.item("随机传送卷")
      me.bag(me.bag.indexWhere(_.isEmpty)) = Some(scroll)
      val at = me.cell
      val r = s.cmd(me, GameCmd.UseItem(scroll.uid))
      s.run(500)
      me.skills += LearnedSkill(SkillId(21), 3, 0, None)
      // 对手法师的灭天火打中会烧蓝（#1772 人机用上灭天火），这里只看瞬息移动被拒、不扣蓝，先拿掉它的灭天火
      foes(room).foreach(f => f.skills.indexWhere(_.id == Skill.HeavenFire.id) match { case -1 => (); case i => f.skills.remove(i): Unit })
      me.mp = 1000
      val c = s.cmd(me, GameCmd.Cast(SkillId(21), None, me.cell))
      s.run(2000)
      assertTrue(
        Tables.builtin.rates(mir.tuning.GlobalRates.randomScrollAnywhere),
        refusal(r).contains(mir.rules.RandomMove.TrialRefusal),
        me.bag.flatten.exists(_.uid == scroll.uid),
        s.where(me.charName).contains(room),
        me.cell == at,
        refusal(c).contains(mir.rules.RandomMove.TrialRefusal),
        me.mp == 1000,
        s.where(me.charName).contains(room),
        me.cell == at
      )
    },
    test("打赢：照人机表拿到经验、必掉的祝福油进包裹，记一条胜的日志；30 秒后送回盟重试炼使者旁边，对手清掉、房间空出来") {
      val s = Sim()
      val (me, room) = entered(s)
      val foe = foes(room).head
      val (lv0, exp0) = (me.level, me.exp.value + 0L)
      room.vitals.damage(foe, 1_000_000, Some(me.id))
      s.settle()
      val gotExp = me.level > lv0 || me.exp.value > exp0 // #1658：打赢照对手那一档（bot-ranks.tsv）给经验
      val gotOil = (me.bag.flatten ++ me.belt.flatten).exists(_.name.value == "祝福油")
      val won = s.log.collectFirst { case Chronicle.TrialEnded("甲", GearTier.Zuma, Job.Wizard, TrialResult.Won, prizes) => prizes }
      s.run(TrialRules.LeaveMs + 200)
      val back = s.me("甲")
      assertTrue(
        gotOil,
        gotExp,
        won.exists(_.headOption.contains(ItemName("祝福油"))),
        s.where("甲").contains(s.town),
        back.cell.chebyshev(TrialRules.ExitAt) <= 3,
        back.trial.isEmpty,
        foes(room).isEmpty,
        s.rooms.busy(room.now) == 0
      )
    },
    test("打赢的全服公告：名字、档位、得到的东西") {
      assertTrue(
        TrialRules.fanfare("甲", GearTier.Zuma, List(ItemName("祝福油"), ItemName("圣战戒指"))) ==
          "甲 在试炼房（祖玛档）成功通过试炼，获得了 祝福油、圣战戒指！"
      )
    },
    test("死在房里：记败，回城复活回自己的回城点、房间空出来") {
      val s = Sim()
      val (me, room) = entered(s)
      room.vitals.damage(me, 100_000_000, foes(room).headOption.map(_.id))
      s.run(200)
      s.cmd(me, GameCmd.Revive)
      val lost = s.log.exists { case Chronicle.TrialEnded("甲", _, _, TrialResult.Lost, _) => true; case _ => false }
      assertTrue(lost, !s.where("甲").contains(room), foes(room).isEmpty, s.rooms.busy(room.now) == 0)
    },
    test("死在房里不掉东西（#1578，死亡掉落表里试炼房写 0）；把试炼房那行去掉就照默认值掉") {
      // 默认值改成 100%：试炼房那行不管用就一定掉
      val death  = mir.tuning.Builtin.files(mir.tuning.DeathDropTable.File).replace("\n*\t\t*\t2\t1\t", "\n*\t\t*\t100\t100\t")
      val files  = mir.tuning.Builtin.files.updated(mir.tuning.DeathDropTable.File, death)
      val noKeep = files.updated(mir.tuning.DeathDropTable.File, death.linesIterator.filterNot(_.startsWith("SL")).mkString("\n"))
      def dieInRoom(files: Map[String, String]) =
        mir.tuning.Tuning.withTables(mir.tuning.Tables.decode(files).toOption.get) {
          val s = Sim()
          val (me, room) = entered(s)
          val before = (me.bag.flatten.size, me.worn.size)
          room.vitals.damage(me, 100_000_000, foes(room).headOption.map(_.id))
          s.run(200)
          val lost = s.log.collect { case c: Chronicle.PlayerSlain if c.victim == "甲" => c.lost.size }.sum
          (before, (me.bag.flatten.size, me.worn.size), lost)
        }
      val (kept0, kept1, keptLost) = dieInRoom(files)
      val (_, shed1, shedLost)     = dieInRoom(noKeep)
      assertTrue(
        kept0._1 > 0, kept0._2 > 0, kept1 == kept0, keptLost == 0,
        shed1 == (0, 0), shedLost == kept0._1 + kept0._2
      )
    },
    test("超时：没分出胜负就送回盟重，记超时；回城卷中途离开记认输") {
      val s = Sim()
      val (_, room) = entered(s)
      s.run(TrialRules.tierOf(GearTier.Zuma).get.limitMs + 500)
      val timedOut = s.log.exists { case Chronicle.TrialEnded("甲", _, _, TrialResult.TimedOut, _) => true; case _ => false }
      val (me2, room2) = entered(s, "乙")
      me2.bag(10) = Some(s.item("回城卷"))
      s.cmd(me2, GameCmd.UseItem(me2.bag(10).get.uid))
      val quit = s.log.exists { case Chronicle.TrialEnded("乙", _, _, TrialResult.Quit, _) => true; case _ => false }
      assertTrue(
        timedOut,
        s.where("甲").contains(s.town),
        foes(room).isEmpty,
        quit,
        !s.where("乙").contains(room2),
        foes(room2).isEmpty,
        s.rooms.busy(room.now) == 0
      )
    },
    test("没带凭证进试炼房（下线后重上）：直接送回盟重，不放对手") {
      val s = Sim()
      val room = s.world(TrialRules.rooms(catalog.data).head)
      val d = CharacterData.newbie(catalog, "丁", Job.Taoist, Sex.Female, UidSource.counter(77_000))
      room.join(d.copy(place = Place(room.mapId, TrialRules.Entry)))
      s.settle()
      assertTrue(s.where("丁").contains(s.town), foes(room).isEmpty)
    },
    test("停服快照：带着凭证重连回房里接着打，限时照算") {
      val s = Sim()
      val (me, room) = entered(s)
      val carried = room.carriedOf(me.id).get
      val data = room.leave(me.id).get
      s.settle()
      val gone = foes(room).isEmpty
      room.join(data, carried)
      s.settle()
      assertTrue(gone, carried.trial.isDefined, s.where("甲").contains(room), foes(room).size == 1)
    },
    test("掉线（#1516）：凭证进存档、房间留着、记掉线；限时内重连对手满血重刷接着打，限时照旧；过了限时重连送回盟重") {
      val s = Sim()
      val (me, room) = entered(s)
      val until = me.trial.get.until
      room.vitals.damage(foes(room).head, 100, Some(me.id))
      s.run(1000)
      val data = room.leave(me.id).get // 下线不带 Carried：只靠存档
      s.settle()
      val dropped = s.log.exists { case Chronicle.TrialEnded("甲", _, _, TrialResult.Dropped, _) => true; case _ => false }
      val kept = (foes(room).isEmpty, s.rooms.busy(room.now) == 1, data.trial.map(_.until).contains(until))
      // 别人这时来排不到这一间
      val (_, other) = entered(s, "乙")
      room.join(data)
      s.settle()
      val back = s.me("甲")
      val foe  = foes(room)
      // 再掉一次，过了限时才回来：送回盟重，凭证没了
      val again = room.leave(back.id).get
      s.settle()
      s.run((until - room.now) + 100)
      room.join(again)
      s.settle()
      assertTrue(
        dropped,
        kept == (true, true, true),
        other.mapId != room.mapId,
        foe.size == 1,
        foe.head.hp == foe.head.stats.maxHp,
        back.trial.map(_.until).contains(until),
        s.where("甲").contains(s.town),
        s.me("甲").trial.isEmpty
      )
    },
    test("打赢后送走前掉线：凭证不留、房间空出（重连不能再打一场领奖励）") {
      val s = Sim()
      val (me, room) = entered(s)
      room.vitals.damage(foes(room).head, 1_000_000, Some(me.id))
      s.settle()
      val data = room.leave(me.id).get
      s.settle()
      assertTrue(data.trial.isEmpty, s.rooms.busy(room.now) == 0)
    },
    test("奖励（#1658 走人机表）：各档各职业的对手必掉祝福油（终极档超级祝福油），另掉的都是高一档、这个职业或谁都能穿的装备，合计 20%；终极档另掉星王档合计 2%（#2014）") {
      def reward(g: GearTier, j: Job) = TrialRules.reward(TrialRules.tierOf(g).get, j)
      val all = for (t, row) <- TrialRules.offered; j <- Job.values.toList yield (t, j, TrialRules.reward(row, j))
      val zumaWiz = reward(GearTier.Zuma, Job.Wizard).chancy.map(_.item)
      assertTrue(
        all.forall((t, _, r) => r.sure == List(ItemName(if t == GearTier.Ultimate then "超级祝福油" else "祝福油"))),
        all.forall((t, j, r) =>
          r.chancy.forall(l => mir.rules.GearTiers.of(l.item) == t.next && catalog.item(l.item).exists(d => mir.rules.GearTiers.jobOf(d).forall(_ == j)))
        ),
        all.forall((t, _, r) => math.abs(r.chancyMean - (if t == GearTier.Ultimate then 0.02 else 0.2)) < 1e-9), // 终极档掉星王档 2%（用户 12-15 #2014，初定 5% 同日降；#1705 时不掉）
        zumaWiz.contains(ItemName("法神项链")),
        zumaWiz.contains(ItemName("霓裳羽衣")),
        !zumaWiz.contains(ItemName("圣战项链")),
        reward(GearTier.Zuma, Job.Warrior).exp == Exp(1_000_000L), // 用户 12-04 #1658：照卧龙护卫
        reward(GearTier.Ultimate, Job.Taoist).exp == Exp(20_000_000L) // 照卧龙长老
      )
    },
    test("超级祝福油：每瓶必加 1 点（有诅咒先去诅咒），到上限用不了") {
      val sword = ItemInstance(ItemUid(1L), ItemName("炼狱"), 1000, 1000)
      val once  = BlessOil.surely(sword)
      val cursed = sword.copy(bonus = Some(ItemBonus(curse = 2)))
      val full  = sword.copy(bonus = Some(ItemBonus(luck = BlessOil.maxLuck)))
      assertTrue(
        once.map(BlessOil.blessing(_).luck).contains(1),
        BlessOil.surely(cursed).map(BlessOil.blessing(_).curse).contains(1),
        BlessOil.surely(full).isEmpty
      )
    },
    test("试炼房表：写了哪档开哪档（星王档没写，#1705）、至少一档，门票装备件数至少 1（现在各档 5 件）；对手那一档一个人三个职业任挑（#1743）") {
      val text = Tables.builtin.files(TrialTable.File)
      val none = text.replace("沃玛\t500000\t5\t", "沃玛\t500000\t0\t")
      val swap = text.replace("\t试炼祖玛\t", "\t护卫\t")
      val dataRows = text.linesIterator.filter(l => !l.startsWith("#")).drop(1).toList
      val empty = text.linesIterator.filterNot(dataRows.contains).mkString("\n")
      val noWoma = text.linesIterator.filterNot(_.startsWith("沃玛\t")).mkString("\n")
      val dec  = (t: String) => Sheet.parse(TrialTable.File, t).flatMap(TrialTable.decode)
      assertTrue(
        dec(text).isRight,
        dec(none).left.exists(_.exists(_.contains("门票装备件数"))),
        dec(swap).toOption.exists(t => TrialTable.check(t, Tables.builtin.botRanks).exists(_.contains("战士|法师|道士"))),
        dec(empty).left.exists(_.exists(_.contains("至少写一档"))),
        dec(noWoma).toOption.map(_.offered) == Some(List(GearTier.Zuma, GearTier.Redmoon, GearTier.Thunder, GearTier.Ultimate)),
        none != text, swap != text, dataRows.size == 5,
        TrialRules.offered.forall(_._2.pieces == 5),
        TrialRules.offered.forall((_, t) => Job.values.forall(j => TrialRules.foeRank(t).exists(rk => mir.rules.BotSquads.supplies(rk, j).contains(ItemName("强效魔法药") -> 300)))) // 用户 12-02 #1566：蓝够打满限时
      )
    }
  )
