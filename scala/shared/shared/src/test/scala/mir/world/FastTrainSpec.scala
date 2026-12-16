package mir.world

import mir.core.*
import mir.data.*
import mir.model.*
import mir.rules.{EquipPowers, FastTrain, Rates, Rng}
import mir.terrain.Terrain
import mir.testkit.TestFiles
import zio.test.*

/** 技巧项链（#2090）：戴着每次涨的熟练度 × skills.tsv fastTrainMul（原版 TrainSkill × 3），持久用完、不戴不算。 */
object FastTrainSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  private val testMap  = MapDef(MapId("T"), "T", "测试", Set.empty, 40, 40)
  private val Necklace = ItemName("技巧项链")

  /** 0 级升 1 级要的熟练度比 3 倍还多的技能（好看出涨了几点） */
  private lazy val skill: SkillDef =
    Skill.values.flatMap(k => catalog.skill(k.id)).find(d => Rates.trainNeed(d, 0) > FastTrain.mul * 2)
      .getOrElse(throw new AssertionError("没有熟练度够多的技能"))

  /** 学会 skill（0 级 0 点）的人物练一下涨 1 点后的熟练度；necklace 为 Some(持久) 时戴着技巧项链 */
  private def trainOnce(necklace: Option[Int]): Int =
    val w = World(catalog, testMap, Terrain.open(40, 40), Rng.seeded(3), UidSource.counter(1_000_000), Millis(0))
    val d = CharacterData.newbie(catalog, "甲", Job.Warrior, Sex.Male, UidSource.counter(1000))
    val p = w.player(w.join(d.copy(place = Place(w.mapId, Cell(20, 20))))).get
    p.level = 60
    p.skills += LearnedSkill(skill.id, 0, 0, None)
    necklace.foreach(dura => p.worn(EquipSlot.Necklace) = ItemInstance(ItemUid(9), Necklace, dura, 8000))
    Combat.train(w, p, skill.id, 1)
    p.skill(skill.id).map(_.train).getOrElse(-1)

  def spec = suite("技巧项链（#2090）")(
    test("物品表里技巧项链带「技巧」本领，倍数照原版是 3") {
      assertTrue(
        catalog.item(Necklace).exists(EquipPowers.of(_)(EquipPower.FastTrain)),
        FastTrain.mul == 3
      )
    },
    test("不戴涨 1 点，戴着涨 3 点，持久用完不算") {
      assertTrue(trainOnce(None) == 1, trainOnce(Some(8000)) == 3, trainOnce(Some(0)) == 1)
    }
  )
