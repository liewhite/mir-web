package mir.server.store

import mir.rules.{Leveling, Progress}
import mir.tuning.{ExpTable, Sheet}
import mir.world.CharacterData
import zio.json.*

import java.nio.charset.StandardCharsets
import java.sql.Connection
import scala.util.Using

/**
 * 一次性数据迁移：改了规则、要把库里已有的存档跟着改一遍的（表结构升级在 Db.versions，这里改的是存档内容）。
 * 名字全库唯一；跑过的记在 data_migrations 表，不再跑。
 * run 在一个事务里改完并返回给日志的行；抛错就整个回滚、开服失败（部署的试启动对副本库先跑一遍，过了才换线上）。
 */
final case class DataMigration(name: String, run: Connection => List[String])

object DataMigrations:
  /** 现有的迁移，按先后排；只在末尾加 */
  def all: Vector[DataMigration] = Vector(Relevel1859.migration)

  /**
   * 开服时（数值表已装上、开游戏之前）把还没跑过的迁移按先后各跑一次。
   * 返回日志行：跑了的迁移一个标题行加它自己的行；都跑过了返回空。
   */
  def runPending(db: Db, migrations: Vector[DataMigration] = all): List[String] =
    migrations.toList.flatMap { m =>
      db.transaction { c =>
        if Db.query(c, "SELECT 1 FROM data_migrations WHERE name = ?", m.name)(_ => ()).nonEmpty then Nil
        else
          val lines = m.run(c)
          Db.update(c, "INSERT INTO data_migrations(name, applied_at) VALUES (?, ?)", m.name, System.currentTimeMillis())
          s"数据迁移 ${m.name}：" :: lines
      }
    }

/**
 * #1859（用户 12-09 18:53 定）：经验表 47 级起改成每级 ×1.2（18:53 先定 ×1.1，23:45 改 ×1.2）后，按每个角色（含已删的，误删找回时也对）的累计总经验
 * 换算到新表下的等级：总经验 = 旧表 1 级升到现在等级的经验之和 + 现在攒的，再从 1 级起按现在的经验表升上去。
 * 旧表是改之前的 tables/exp.tsv（47～111 级每级 4.8 亿、112 级起 460 亿），冻结在资源 migrations/exp-before-1859.tsv。
 * 只改等级和经验；血蓝超出新上限的进图时按上限截（Vitals.restore）。
 * 有存档解不开就抛错：整个迁移回滚、开服失败（部署的试启动在副本上就拦下），不跳过记「跑过」——
 * 跳过的那个修好存档后再也不会换算（#1873）。
 */
object Relevel1859:
  val Name     = "relevel-1859"
  val Resource = "/migrations/exp-before-1859.tsv"

  /** 换算前的经验表 */
  def before: ExpTable =
    val text = Option(getClass.getResourceAsStream(Resource))
      .map(in => Using.resource(in)(s => String(s.readAllBytes(), StandardCharsets.UTF_8)))
      .getOrElse(throw IllegalStateException(s"程序里没有 $Resource"))
    Sheet.parse(ExpTable.File, text).flatMap(ExpTable.decode).fold(e => throw IllegalStateException(s"$Resource 解不开：${e.mkString("；")}"), identity)

  /** to 是换算到的表，默认现在装上的经验表 */
  def migration: DataMigration = DataMigration(Name, c => run(c, before, mir.tuning.Tuning.current.exp))

  def run(c: Connection, from: ExpTable, to: ExpTable): List[String] =
    val rows = Db.query(c, "SELECT id, name, data, deleted_at IS NOT NULL FROM characters ORDER BY id")(rs =>
      (rs.getLong(1), rs.getString(2), rs.getString(3), rs.getBoolean(4)))
    val lines = rows.flatMap { (id, name, json, deleted) =>
      val who = s"角色 $id $name${if deleted then "（已删）" else ""}"
      json.fromJson[CharacterData] match
        case Left(e) => throw IllegalStateException(s"$who 存档解不开，等级换算不跑（修好存档再开服）：$e")
        case Right(d) =>
          val was = Progress(d.level, d.exp)
          val now = Leveling.convert(was, from, to)
          if now == was then Nil
          else
            Db.update(c, "UPDATE characters SET data = ? WHERE id = ?", d.copy(level = now.level, exp = now.exp).toJson, id)
            List(s"$who ${d.job.label} ${was.level} 级（经验 ${was.exp.value}）→ ${now.level} 级（经验 ${now.exp.value}）")
    }
    s"共 ${rows.size} 个角色，改了 ${lines.size} 个" :: lines
