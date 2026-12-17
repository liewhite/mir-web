package mir.world

import mir.core.*
import mir.data.*
import mir.model.*
import mir.protocol.*
import mir.rules.{Barber, Rng}
import mir.terrain.Terrain
import mir.testkit.TestFiles
import mir.tuning.{HairLib, HairstyleTable, Tables, Tuning}
import zio.test.*

/** 理发师换发型（#2095，用户 12-17 定）：发型表、规则和世界里一次换成。 */
object BarberSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog =
    Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  private final class Sim:
    val w = World(catalog, catalog.map(MapId("3")).get, Terrain.open(1000, 1000), Rng.seeded(1), UidSource.counter(1_000_000), Millis(0))
    val npc: Npc = w.actorsNow.collectFirst { case n: Npc if n.defn.service == MerchantService.Barber => n }.get

    def cmd(p: Player, c: GameCmd): Vector[ServerMsg] =
      w.handle(p.id, c)
      w.flush().messages.getOrElse(p.id, Vector.empty)

    def join(name: String, at: Cell, gold: Int): Player =
      val d = CharacterData.newbie(catalog, name, Job.Warrior, Sex.Female, UidSource.counter(7000))
      val p = w.player(w.join(d.copy(place = Place(w.mapId, at)))).get
      p.gold = Gold(gold)
      p

  private def refusal(r: Vector[ServerMsg]): Option[String] = r.collectFirst { case ServerMsg.Refused(why, _) => why }

  def spec = suite("理发师换发型（#2095）")(
    test("内置表：11 款（光头、原版两款、卷发、7 款帽子头盔），每款各自定价、暂定 10 万；hair2 新款状态窗不画头") {
      val t = Tuning.current.hairstyles
      assertTrue(
        t.styles.map(_.name) == Vector("光头", "发型一", "发型二", "卷发", "斗笠", "金冠", "蓝钢盔", "银盔", "红金盔", "彩冠", "角盔"),
        t.styles.map(_.id) == (0 to 10).toVector,
        t.styles.forall(_.price == Gold(100_000)),
        t(1).exists(s => s.lib == HairLib.Hair && s.set(Sex.Male) == 2 && s.set(Sex.Female) == 3 && s.statePic(Sex.Male).contains(441)),
        t(3).exists(s => s.lib == HairLib.Hair2 && s.set(Sex.Male) == 6 && s.statePic(Sex.Female).isEmpty),
        t(11).isEmpty
      )
    },
    test("表的校验：编号跳号、图库写错、名字重复、少了 0～2 都报错；线上换表不许删掉已有的款") {
      val head = "编号\t名字\t图库\t男套号\t女套号\t价钱\t状态窗男\t状态窗女\t备注\n"
      val base = "0\t光头\thair\t0\t1\t1\t\t\t\n1\t一\thair\t2\t3\t1\t441\t481\t\n2\t二\thair\t4\t5\t1\t\t\t\n"
      def decode(rows: String) = Tables.decode(Tables.builtin.files.updated(HairstyleTable.File, head + rows))
      def errs(rows: String): List[String] = decode(rows).fold(identity, _ => Nil)
      val swap = decode(base).map(t => Tables.swapErrors(Tables.builtin, t))
      assertTrue(
        errs(base).isEmpty,
        errs(base + "4\t四\thair2\t8\t9\t1\t\t\t\n").nonEmpty,
        errs(base + "3\t三\thair9\t6\t7\t1\t\t\t\n").exists(_.contains("图库")),
        errs(base + "3\t二\thair2\t6\t7\t1\t\t\t\n").exists(_.contains("写了 2 次")),
        errs("0\t光头\thair\t0\t1\t1\t\t\t\n1\t一\thair\t2\t3\t1\t\t\t\n").exists(_.contains("0～2")),
        swap.exists(_.exists(_.contains("不能删掉已有的发型")))
      )
    },
    test("换成一款：扣这一款的金币、发型当场变，周围的人收到外观变了；再点同一款不收钱") {
      val s     = Sim()
      val p     = s.join("理发甲", s.npc.cell.step(Dir.Down), 150_000)
      val other = s.join("理发乙", s.npc.cell.step(Dir.Down).step(Dir.Down), 0)
      s.w.flush()
      s.w.handle(p.id, GameCmd.ChangeHair(s.npc.id, 5, 100_000))
      val out   = s.w.flush().messages
      val seen  = out.getOrElse(other.id, Vector.empty).exists {
        case ServerMsg.LookChanged(id, h: Look.Human) => id == p.id && h.hair == 5
        case _                                         => false
      }
      val again = refusal(s.cmd(p, GameCmd.ChangeHair(s.npc.id, 5, 100_000)))
      assertTrue(
        refusal(out.getOrElse(p.id, Vector.empty)).isEmpty,
        p.hair == 5, p.gold == Gold(50_000), seen,
        again.exists(_.contains("现在就是金冠")), p.gold == Gold(50_000)
      )
    },
    test("金币不够、价钱和看到的不一样、没有这款、离得远：都拒绝，什么都不动") {
      val s    = Sim()
      val poor = s.join("理发丙", s.npc.cell.step(Dir.Down), 99_999)
      val rich = s.join("理发丁", s.npc.cell.step(Dir.Left), 1_000_000)
      val far  = s.join("理发戊", Cell(s.npc.cell.x, s.npc.cell.y + 30), 1_000_000)
      val r1 = refusal(s.cmd(poor, GameCmd.ChangeHair(s.npc.id, 3, 100_000)))
      val r2 = refusal(s.cmd(rich, GameCmd.ChangeHair(s.npc.id, 3, 1)))
      val r3 = refusal(s.cmd(rich, GameCmd.ChangeHair(s.npc.id, 99, 100_000)))
      val r4 = refusal(s.cmd(far, GameCmd.ChangeHair(s.npc.id, 3, 100_000)))
      assertTrue(
        r1.exists(_.contains("金币不够")), poor.hair == 1, poor.gold == Gold(99_999),
        r2.exists(_.contains("价钱变了")), r3.exists(_.contains("没有这款")), rich.hair == 1, rich.gold == Gold(1_000_000),
        r4.exists(_.contains("太远")), far.hair == 1,
        Barber.check(0, 1, Gold(100_000)).isRight
      )
    },
    test("死了不能换发型：拒绝，发型、金币不动（#2104）") {
      val s    = Sim()
      val dead = s.join("理发己", s.npc.cell.step(Dir.Down), 1_000_000)
      dead.dead = true
      val r = refusal(s.cmd(dead, GameCmd.ChangeHair(s.npc.id, 3, 100_000)))
      assertTrue(r.exists(_.contains("死了")), dead.hair == 1, dead.gold == Gold(1_000_000))
    }
  )
