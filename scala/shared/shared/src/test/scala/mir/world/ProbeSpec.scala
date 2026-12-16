package mir.world

import mir.core.*
import mir.data.*
import mir.model.*
import mir.protocol.{GameCmd, ServerMsg, Tone}
import mir.rules.{EquipPowers, Probe, Rng}
import mir.terrain.Terrain
import mir.testkit.TestFiles
import zio.test.*

/** 探测项链（#2092）：戴着查某个在线玩家在哪张图哪一格，10 秒一次（原版 m_boProbeNecklace、ObjPlay.pas CmdSearchHuman）。 */
object ProbeSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  private val Necklace = ItemName("探测项链")
  private val Size     = 60

  private final class Sim(id: String = "T", title: String = "测试", whereabouts: Whereabouts = Whereabouts.Nowhere):
    val w = World(catalog, MapDef(MapId(id), id, title, Set.empty, Size, Size), Terrain.open(Size, Size), Rng.seeded(7),
      UidSource.counter(1_000_000), Millis(0), whereabouts = whereabouts)

    def join(name: String, at: Cell, necklace: Boolean = false, dura: Int = 8000): Player =
      val d = CharacterData.newbie(catalog, name, Job.Warrior, Sex.Male, UidSource.counter(1000 + name.hashCode.abs.toLong * 100))
      val p = w.player(w.join(d.copy(place = Place(w.mapId, at)))).get
      if necklace then
        p.worn(EquipSlot.Necklace) = ItemInstance(ItemUid(9), Necklace, dura, 8000)
        w.vitals.recalc(p)
      w.flush(): Unit
      p

    /** 查一次，返回（系统提示，被拒的原因） */
    def probe(p: Player, name: String): (Vector[String], Vector[String]) =
      w.handle(p.id, GameCmd.Probe(name))
      val got = w.flush().messages.getOrElse(p.id, Vector.empty)
      (got.collect { case ServerMsg.Notice(t, Tone.System) => t }, got.collect { case ServerMsg.Refused(why, _) => why })

  def spec = suite("探测项链（#2092）")(
    test("物品表里探测项链带「探测」本领，表里冷却 10 秒") {
      assertTrue(catalog.item(Necklace).exists(d => EquipPowers.of(d) == Set(EquipPower.Probe)), Probe.cooldownMs == 10_000)
    },
    test("戴着查同图的人：「XX 现在位于 图名 X:Y」，名字不分大小写、报规范的名字") {
      val s = Sim(title = "比奇省"); val p = s.join("甲", Cell(30, 30), necklace = true); s.join("Yoyo", Cell(12, 34))
      val (told, refused) = s.probe(p, " yoyo ")
      assertTrue(told == Vector("Yoyo 现在位于 比奇省 12:34"), refused.isEmpty, p.probedAt.contains(s.w.now))
    },
    test("别的图上的人经 Whereabouts 查到，报那张图的名字") {
      val far = Sim("F", "盟重土城"); far.join("乙", Cell(40, 41))
      val s   = Sim(whereabouts = n => far.w.sighting(n)); val p = s.join("甲", Cell(30, 30), necklace = true)
      assertTrue(s.probe(p, "乙")._1 == Vector("乙 现在位于 盟重土城 40:41"))
    },
    test("不在线：红字「XX 现在不在线」，也算一次冷却；10 秒内再查提示剩几秒，过了又能查") {
      val s = Sim(); val p = s.join("甲", Cell(30, 30), necklace = true)
      val (_, gone) = s.probe(p, "丙")
      s.w.tick(s.w.now + 3_500)
      val (_, soon) = s.probe(p, "甲")
      s.w.tick(s.w.now + 7_000)
      val (later, _) = s.probe(p, "甲")
      assertTrue(gone == Vector(Probe.absent("丙")), soon == Vector("7 秒后才能再探测"), later == Vector("甲 现在位于 测试 30:30"))
    },
    test("没戴、项链持久 0、名字空着：不查、不算冷却") {
      val s = Sim(); val a = s.join("甲", Cell(30, 30)); val b = s.join("乙", Cell(31, 30), necklace = true, dura = 0)
      val c = s.join("丙", Cell(32, 30), necklace = true)
      assertTrue(
        s.probe(a, "丙")._2 == Vector(Probe.NotWorn), s.probe(b, "丙")._2 == Vector(Probe.NotWorn),
        s.probe(c, "  ")._2 == Vector(Probe.NoName), a.probedAt.isEmpty, c.probedAt.isEmpty
      )
    },
    test("人机查不到（同私聊、好友）") {
      val s = Sim(); val p = s.join("甲", Cell(30, 30), necklace = true)
      s.w.bots.challenge("试炼祖玛", Job.Warrior, 40, Cell(40, 40))
      val bot = s.w.characters.find(c => !s.w.players.exists(_.id == c.id)).get
      assertTrue(s.w.sighting(bot.charName).isEmpty, s.probe(p, bot.charName)._2 == Vector(Probe.absent(bot.charName)))
    },
    test("冷却换图带着（Carried 转 JSON 读回来一样；旧的没有这个字段也读得出）") {
      import zio.json.*
      import mir.world.FrozenCodecs.given
      val c = Carried(probedAt = Some(Millis(123)))
      assertTrue(c.toJson.fromJson[Carried] == Right(c), Carried().toJson.replace(""","probedAt":null""", "").fromJson[Carried] == Right(Carried()))
    }
  )
