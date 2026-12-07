package mir.server

import mir.core.*
import mir.data.Catalog
import mir.model.*
import mir.server.store.Db
import mir.server.tools.TestSeed
import zio.test.*

import java.nio.file.{Files, Paths}

/** 测试服造号（#1706）：按说明建账号和角色，账号已在就重置；没有 MIR_STAGING=1 不肯跑。 */
object TestSeedSpec extends ZIOSpecDefault:
  private val assets = Paths.get(sys.props.getOrElse("mir.assets", "../public/assets"))
  private lazy val catalog =
    Catalog.decode(Files.readString(assets.resolve("data/game.json"))).fold(e => throw AssertionError(e), identity)
  private val on = Map(TestSeed.EnvFlag -> "1")

  private def store() = Store(Db.open(Files.createTempDirectory("mir-seed-test").resolve("mir.db")))

  private val spec1 =
    """{"account":"11111","password":"11111","chars":[
      | {"name":"测战士","job":"战士","level":40,"gold":500000,
      |  "worn":["裁决之杖","天魔神甲",{"slot":"右戒指","name":"麻痹戒指"},"麻痹戒指"],
      |  "bag":[{"name":"祝福油","count":5},{"name":"骷髅头盔","count":2}],
      |  "belt":[{"name":"强效金创药","count":50}],
      |  "skills":[{"name":"烈火剑法","level":3,"key":1}]}]}""".stripMargin

  def spec = suite("测试服造号")(
    test("建账号（5 位密码也行）和角色：等级、穿戴、包裹、快捷栏、技能按说明") {
      val s   = store()
      val out = TestSeed.run(s, catalog, spec1, on)
      val acc = s.accounts.authenticate("11111", "11111")
      val c   = acc.toList.flatMap(a => s.chars.list(a.id)).map(_.data)
      assertTrue(
        out.isRight, acc.isDefined, c.map(_.name) == List("测战士"),
        c.head.job == Job.Warrior, c.head.level == 40, c.head.gold == Gold(500000),
        c.head.worn.get(EquipSlot.RingR).map(_.name) == Some(ItemName("麻痹戒指")),
        c.head.worn.get(EquipSlot.RingL).map(_.name) == Some(ItemName("麻痹戒指")),
        c.head.worn.get(EquipSlot.Weapon).map(_.name) == Some(ItemName("裁决之杖")),
        c.head.bag.flatten.map(_.name.value).sorted == List("祝福油", "骷髅头盔", "骷髅头盔"),
        c.head.bag.flatten.find(_.name == ItemName("祝福油")).map(_.count) == Some(5),
        c.head.belt.flatten.map(_.count) == List(50),
        c.head.skills.map(_.level) == List(3),
        c.head.hp.value > 0, c.head.allItems.map(_.uid).distinct.size == c.head.allItems.size
      )
    },
    test("再跑一次：账号重置、旧角色删掉重建，不报重名") {
      val s = store()
      TestSeed.run(s, catalog, spec1, on): Unit
      val again = TestSeed.run(s, catalog, spec1, on)
      val n = s.accounts.find("11111").map(a => s.chars.list(a.id).size)
      assertTrue(again.isRight, n == Some(1))
    },
    test("没有 MIR_STAGING=1、物品名或技能写错、快捷栏放了药捆都不建") {
      val s = store()
      val noFlag  = TestSeed.run(s, catalog, spec1, Map.empty)
      val badItem = TestSeed.run(s, catalog, spec1.replace("裁决之杖", "没这东西"), on)
      val badSkill = TestSeed.run(s, catalog, spec1.replace("烈火剑法", "雷电术"), on)
      val bundle  = TestSeed.run(s, catalog, spec1.replace("\"belt\":[{\"name\":\"强效金创药\"", "\"belt\":[{\"name\":\"超级金创药\""), on)
      assertTrue(noFlag.isLeft, badItem.isLeft, badSkill.isLeft, bundle.left.exists(_.contains("快捷栏只能放药品和卷轴")), s.accounts.find("11111").isEmpty)
    }
  )
