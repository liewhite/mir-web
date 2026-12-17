package mir.world

import mir.core.*
import mir.data.*
import mir.model.*
import mir.protocol.*
import mir.rules.{Purse, Rng}
import mir.terrain.Terrain
import mir.testkit.TestFiles
import zio.test.*

/** 金币 64 位、上限查表、进钱只经 Purse（#2100：刚子身上过了 21.47 亿翻成负数）。 */
object GoldPurseSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  private final class Sim:
    val w   = World(catalog, catalog.map(MapId("3")).get, Terrain.open(1000, 1000), Rng.seeded(1), UidSource.counter(1_000_000), Millis(0))
    var log = Vector.empty[Chronicle]

    def flush(): Map[ActorId, Vector[ServerMsg]] =
      val out = w.flush()
      log = log ++ out.chronicle
      out.messages

    def cmd(p: Player, c: GameCmd): Vector[ServerMsg] =
      w.handle(p.id, c)
      flush().getOrElse(p.id, Vector.empty)

    def join(name: String, at: Cell, gold: Gold): Player =
      val d = CharacterData.newbie(catalog, name, Job.Warrior, Sex.Male, UidSource.counter(7000))
      w.player(w.join(d.copy(place = Place(w.mapId, at), gold = gold))).get

  private def notices(r: Vector[ServerMsg]): Vector[String] = r.collect {
    case ServerMsg.Notice(text, _) => text
    case ServerMsg.Refused(why, _) => why
  }

  def spec = suite("金币上限（#2100）")(
    test("Purse：上限现查 rates.tsv（内置 1 万亿），放得下才加、addUpTo 放到上限为止") {
      val max = Purse.max
      assertTrue(
        max == 1_000_000_000_000L,
        Purse.add(Gold(Int.MaxValue), 7) == Right(Gold(Int.MaxValue.toLong + 7)),
        Purse.add(Gold(max - 3), 3) == Right(Gold(max)),
        Purse.add(Gold(max - 3), 4).isLeft,
        Purse.add(Gold(5), -1).isLeft,
        Purse.addUpTo(Gold(max - 3), 10) == (Gold(max), 7L),
        Purse.room(Gold(max + 5)) == 0L
      )
    },
    test("Purse.spend：够才扣、扣到 0 为止，负数和不够都不扣（#2106）") {
      assertTrue(
        Purse.spend(Gold(10), 10) == Right(Gold.zero),
        Purse.spend(Gold(10), 3) == Right(Gold(7)),
        Purse.spend(Gold(10), 11) == Left(Purse.short),
        Purse.spend(Gold(10), -1).isLeft,
        Purse.spend(Gold(Int.MaxValue.toLong + 5), 6) == Right(Gold(Int.MaxValue.toLong - 1))
      )
    },
    test("捡钱：过了 21.47 亿照常加；放不下捡不起、留在地上并提示") {
      val s = Sim()
      val p = s.join("甲", Cell(500, 500), Gold(Int.MaxValue))
      s.flush()
      s.w.dropAt(p.cell, Loot.Coins(Gold(7)))
      s.cmd(p, GameCmd.PickUp)
      val past = p.gold == Gold(Int.MaxValue.toLong + 7) && s.w.groundItems.isEmpty
      p.gold = Gold(Purse.max - 3)
      s.w.dropAt(p.cell, Loot.Coins(Gold(7)))
      val r = s.cmd(p, GameCmd.PickUp)
      val kept = p.gold == Gold(Purse.max - 3) && s.w.groundItems.size == 1 && notices(r).exists(_.contains("金币太多"))
      assertTrue(past, kept)
    },
    test("卖东西：身上金币放不下就不卖，东西留着") {
      val s  = Sim()
      val p  = s.join("乙", Cell(500, 500), Gold(Purse.max))
      s.flush()
      val it = (p.belt.toVector ++ p.bag.toVector).flatten.find(i => catalog.item(i.name).exists(d => mir.rules.Pricing.sell(d) > 0)).get
      val r  = s.cmd(p, GameCmd.QuickSell(it.uid))
      val still = (p.belt.toVector ++ p.bag.toVector).flatten.exists(_.uid == it.uid)
      p.gold = Gold(0)
      s.cmd(p, GameCmd.QuickSell(it.uid))
      assertTrue(still, notices(r).exists(_.contains("金币太多")), p.gold.value > 0)
    },
    test("读档：存档金币是负数按 0 读、记一条错误日志，不猜真实数（#2104；旧的 Int 溢出由开服迁移还原）") {
      val s = Sim()
      val p = s.join("刚子", Cell(500, 500), Gold(-2_089_906_243L))
      s.flush()
      assertTrue(
        p.gold == Gold.zero,
        s.log.contains(Chronicle.GoldNegative("刚子", -2_089_906_243L))
      )
    }
  )
