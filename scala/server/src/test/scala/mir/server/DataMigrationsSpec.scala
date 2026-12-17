package mir.server

import mir.core.*
import mir.data.Catalog
import mir.model.*
import mir.rules.{Leveling, Progress}
import mir.server.store.{DataMigration, DataMigrations, Db, GoldUnwrap2100, Relevel1859}
import mir.tuning.{Builtin, GlobalRates, Tables, Tuning}
import mir.world.{CharacterData, Due}
import mir.social.ExchangeEntry
import zio.test.*

import java.nio.file.{Files, Paths}

/** 一次性数据迁移（#1859）：只跑一次；按总经验把等级换算到新经验表。 */
object DataMigrationsSpec extends ZIOSpecDefault:
  private val assets = Paths.get(sys.props.getOrElse("mir.assets", "../public/assets"))
  private lazy val catalog =
    Catalog.decode(Files.readString(assets.resolve("data/game.json"))).fold(e => throw AssertionError(e), identity)

  private def store() = Store(Db.open(Files.createTempDirectory("mir-migrate-test").resolve("mir.db")))

  /** 建一个 level 级、攒了 exp 的角色 */
  private def char(s: Store, account: String, name: String, level: Int, exp: Long) =
    val acc = s.accounts.add(account, "secret1").fold(e => throw AssertionError(e.toString), identity)
    val d   = CharacterData.newbie(catalog, name, Job.Wizard, Sex.Female, s.uids).copy(level = level, exp = Exp(exp))
    s.chars.create(acc.id, d).fold(e => throw AssertionError(e), identity).id

  def spec = suite("一次性数据迁移")(
    test("跑过的记下来，下次开服不再跑") {
      val s     = store()
      var count = 0
      val m     = DataMigration("t", _ => { count += 1; List("做了") })
      val first = DataMigrations.runPending(s.db, Vector(m))
      val again = DataMigrations.runPending(s.db, Vector(m))
      assertTrue(first == List("数据迁移 t：", "做了"), again.isEmpty, count == 1)
    },
    test("出错整个回滚，没记成跑过") {
      val s   = store()
      val bad = DataMigration("坏", c => { Db.update(c, "INSERT INTO counters(name, next) VALUES ('x', 1)"); throw IllegalStateException("炸") })
      val r   = scala.util.Try(DataMigrations.runPending(s.db, Vector(bad)))
      val left = s.db.run(Db.query(_, "SELECT count(*) FROM counters WHERE name = 'x'")(_.getInt(1))).head
      assertTrue(r.isFailure, left == 0, DataMigrations.runPending(s.db, Vector(DataMigration("坏", _ => Nil))) == List("数据迁移 坏："))
    },
    test("#1859 换算前的旧表：47～111 级 4.8 亿、112 级起 460 亿，46 级以下和现在一样") {
      val old = Relevel1859.before
      assertTrue(
        List(46, 47, 80, 111).forall(lv => old.toNext(lv) == Exp(480_000_000L)),
        old.toNext(112) == Exp(46_000_000_000L),
        (1 to 46).forall(lv => old.toNext(lv) == Tuning.current.exp.toNext(lv))
      )
    },
    test("#1859 有存档解不开就整个不跑、开服失败（#1873：不跳过记「跑过」，不然修好存档后那个角色再也不换算）") {
      val s  = store()
      val ok = char(s, "acc1", "好法师", 80, 0L)
      val bad = char(s, "acc2", "坏法师", 80, 0L)
      s.db.run(Db.update(_, "UPDATE characters SET data = ? WHERE id = ?", """{"broken":true}""", bad.value))
      val r = scala.util.Try(DataMigrations.runPending(s.db, Vector(Relevel1859.migration)))
      def level(id: CharId) =
        s.db.run(Db.query(_, "SELECT json_extract(data, '$.level') FROM characters WHERE id = ?", id.value)(_.getInt(1))).head
      val ran = s.db.run(Db.query(_, "SELECT count(*) FROM data_migrations")(_.getInt(1))).head
      assertTrue(r.isFailure, r.failed.toOption.exists(_.getMessage.contains("坏法师")), level(ok) == 80, ran == 0)
    },
    test("#2100 负数金币一次性还原：+2^32 放到身上上限，多出的记交易所待领，其余不动、只跑一次（#2104）") {
      import zio.json.*
      val s     = store()
      val gang  = char(s, "acc1", "刚子", 40, 0L)
      val rich  = char(s, "acc2", "富人", 40, 0L)
      val plain = char(s, "acc3", "普通人", 40, 0L)
      def setGold(id: CharId, g: Long) =
        s.db.run(Db.update(_, "UPDATE characters SET data = json_set(data, '$.gold', ?) WHERE id = ?", g, id.value))
      def gold(id: CharId) =
        s.db.run(Db.query(_, "SELECT json_extract(data, '$.gold') FROM characters WHERE id = ?", id.value)(_.getLong(1))).head
      setGold(gang, -2_089_906_243L)
      setGold(rich, -1L) // 真实数 2^32 - 1，表里上限调到 30 亿时多出 1_294_967_295
      setGold(plain, 123L)
      s.db.run(Db.update(_, "INSERT INTO exchange(id, data, updated_at) VALUES (7, '{}', 0)"))
      val low = Tables.decode(Builtin.files.updated(GlobalRates.File,
        Builtin.files(GlobalRates.File).replace("goldMax\t1000000000000", "goldMax\t3000000000"))).fold(e => throw AssertionError(e.mkString), identity)
      val lines = Tuning.withTables(low)(DataMigrations.runPending(s.db, Vector(GoldUnwrap2100.migration)))
      val rerun = DataMigrations.runPending(s.db, Vector(GoldUnwrap2100.migration))
      val owed  = s.db.run(Db.query(_, "SELECT id, data FROM exchange WHERE id > 7")(rs => rs.getLong(1) -> rs.getString(2)))
      assertTrue(
        gold(gang) == 2_205_061_053L,
        gold(rich) == 3_000_000_000L,
        gold(plain) == 123L,
        owed.map((id, j) => id -> j.fromJson[ExchangeEntry]) == List(8L -> Right(ExchangeEntry.Owed(Due.Credit(8L, "富人", GoldUnwrap2100.What, 1_294_967_295L)))),
        lines.exists(_.contains("共 3 个角色，还原了 2 个")),
        rerun.isEmpty
      )
    },
    test("#1859 按总经验换算全部角色（含已删的），46 级以下不动；只跑一次") {
      val s    = store()
      val old  = Relevel1859.before
      val high = char(s, "acc1", "高级法师", 112, 2_340_000_000L)
      val mid  = char(s, "acc2", "中级法师", 50, 100L)
      val low  = char(s, "acc3", "低级法师", 46, 12_345L)
      val gone = char(s, "acc4", "删了的", 60, 0L)
      s.chars.delete(s.accounts.find("acc4").get.id, gone): Unit
      val total112 = Leveling.total(Progress(112, Exp(2_340_000_000L)), old)
      val lines    = DataMigrations.runPending(s.db, Vector(Relevel1859.migration))
      val rerun    = DataMigrations.runPending(s.db, Vector(Relevel1859.migration))
      def now(id: CharId) =
        s.db.run(Db.query(_, "SELECT data FROM characters WHERE id = ?", id.value)(_.getString(1))).head
      import zio.json.*
      def prog(id: CharId) = now(id).fromJson[CharacterData].map(d => Progress(d.level, d.exp)).toOption.get
      val h = prog(high)
      assertTrue(
        Leveling.total(h, Tuning.current.exp) == total112,
        h.exp.value < Tuning.current.exp.toNext(h.level).value,
        h.level == 60, // 总经验约 339 亿：照 issue 里的算法（×1.2）另算的也是 60 级
        prog(mid) == Leveling.convert(Progress(50, Exp(100L)), old, Tuning.current.exp),
        prog(mid).level == 49,
        prog(low) == Progress(46, Exp(12_345L)),
        prog(gone).level < 60,
        lines.exists(_.contains("共 4 个角色，改了 3 个")),
        lines.exists(l => l.contains("高级法师") && l.contains("112 级")),
        rerun.isEmpty
      )
    }
  )
