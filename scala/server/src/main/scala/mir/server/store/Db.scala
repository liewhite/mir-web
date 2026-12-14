package mir.server.store

import java.nio.file.{Files, Path}
import java.sql.{Connection, DriverManager, PreparedStatement, ResultSet}
import scala.util.Using

/**
 * SQLite 数据库：账号、角色、全服物品编号、留言板、停服快照、行会、悬赏登记、交易所。一个文件 DATA_DIR/mir.db。
 *
 * - 一条连接，所有访问串行（synchronized）：用的人少，游戏线程和 HTTP 线程偶尔才查一次，没必要上连接池。
 * - WAL 模式：服务端在跑时也能用命令行开号（另一个进程），互不锁死。
 * - 表结构按版本号升级（user_version），只加不删。
 */
final class Db private (file: Path, conn: Connection):

  /** 在锁内用这条连接做事。 */
  def run[A](f: Connection => A): A = synchronized(f(conn))

  /** 在锁内开一个事务：f 正常返回才提交，抛错回滚。 */
  def transaction[A](f: Connection => A): A = synchronized {
    conn.setAutoCommit(false)
    var done = false
    try
      val a = f(conn)
      conn.commit()
      done = true
      a
    finally
      if !done then conn.rollback()
      conn.setAutoCommit(true)
  }

  /**
   * 把整个库拷到 to（一致的快照，服务端在写也没关系）。
   *
   * 另开一条连接、只读着拷，不占上面那把锁（#1952：原先在锁里跑 VACUUM INTO，游戏线程存档要等它，每天零点全服顿约 0.6 秒）。
   * WAL 模式下读不挡写：拷的过程中存档照常写进主连接，快照是开拷那一刻的。
   * 先写到 to 旁边的 .part，写完才改名成 to：半路停服不会留下一份坏的、又被当成「今天已备份」；拷失败了删掉半份（#1968）。
   */
  def backupTo(to: Path): Unit =
    val part = to.resolveSibling(s"${to.getFileName}.part")
    Files.deleteIfExists(part)
    var moved = false
    try
      Using.resource(DriverManager.getConnection(s"jdbc:sqlite:${file.toAbsolutePath}")) { c =>
        Using.resource(c.createStatement())(_.execute("PRAGMA busy_timeout=5000"): Unit)
        Using.resource(c.prepareStatement("VACUUM INTO ?")) { st =>
          st.setString(1, part.toString)
          st.execute(): Unit
        }
      }
      Files.move(part, to, java.nio.file.StandardCopyOption.REPLACE_EXISTING, java.nio.file.StandardCopyOption.ATOMIC_MOVE): Unit
      moved = true
    finally if !moved then Files.deleteIfExists(part): Unit

  def close(): Unit = synchronized(conn.close())

object Db:
  /** 打开（没有就建）并升级表结构。 */
  def open(file: Path): Db =
    Option(file.toAbsolutePath.getParent).foreach(Files.createDirectories(_))
    val conn = DriverManager.getConnection(s"jdbc:sqlite:${file.toAbsolutePath}")
    Using.resource(conn.createStatement()) { st =>
      st.execute("PRAGMA journal_mode=WAL")
      st.execute("PRAGMA synchronous=NORMAL")
      st.execute("PRAGMA foreign_keys=ON")
      st.execute("PRAGMA busy_timeout=5000")
    }
    val db = Db(file, conn)
    db.transaction(migrate)
    db

  /** 每一版的建表语句；新版本只在末尾追加。 */
  private val versions: Vector[List[String]] = Vector(
    List(
      """CREATE TABLE accounts(
        |  id INTEGER PRIMARY KEY,
        |  name TEXT NOT NULL UNIQUE COLLATE NOCASE,
        |  password TEXT NOT NULL,
        |  created_at INTEGER NOT NULL
        |)""".stripMargin,
      // 存档 data 是 CharacterData 的 JSON（zio-json），名字、等级等都从它取，不另存一份
      """CREATE TABLE characters(
        |  id INTEGER PRIMARY KEY,
        |  account_id INTEGER NOT NULL REFERENCES accounts(id),
        |  name TEXT NOT NULL,
        |  data TEXT NOT NULL,
        |  created_at INTEGER NOT NULL,
        |  updated_at INTEGER NOT NULL,
        |  deleted_at INTEGER
        |)""".stripMargin,
      // 角色名全服唯一（删掉的角色不占名字；删除只做标记，误删能从库里找回）
      "CREATE UNIQUE INDEX characters_name ON characters(name) WHERE deleted_at IS NULL",
      "CREATE INDEX characters_account ON characters(account_id)",
      // 全服物品编号：下一个可发的编号（服务端和命令行按块领取）
      "CREATE TABLE counters(name TEXT PRIMARY KEY, next INTEGER NOT NULL)"
    ),
    // 留言板（#1280）：帖子按最后活跃（bumped_at：发帖或最新回复的时刻）排；删除只做标记，deleted_by 是删的人的账号
    List(
      """CREATE TABLE board_topics(
        |  id INTEGER PRIMARY KEY,
        |  account_id INTEGER NOT NULL REFERENCES accounts(id),
        |  author TEXT NOT NULL,
        |  body TEXT NOT NULL,
        |  created_at INTEGER NOT NULL,
        |  bumped_at INTEGER NOT NULL,
        |  deleted_at INTEGER,
        |  deleted_by INTEGER
        |)""".stripMargin,
      "CREATE INDEX board_topics_bumped ON board_topics(bumped_at) WHERE deleted_at IS NULL",
      """CREATE TABLE board_replies(
        |  id INTEGER PRIMARY KEY,
        |  topic_id INTEGER NOT NULL REFERENCES board_topics(id),
        |  account_id INTEGER NOT NULL REFERENCES accounts(id),
        |  author TEXT NOT NULL,
        |  body TEXT NOT NULL,
        |  created_at INTEGER NOT NULL,
        |  deleted_at INTEGER,
        |  deleted_by INTEGER
        |)""".stripMargin,
      "CREATE INDEX board_replies_topic ON board_replies(topic_id)"
    ),
    // 停服快照（#1279）：停服时写、开服时读完就删；part 是一张图、一个角色或全部小组，format 是快照格式版本
    List(
      """CREATE TABLE snapshot(
        |  part TEXT PRIMARY KEY,
        |  format INTEGER NOT NULL,
        |  data TEXT NOT NULL,
        |  saved_at INTEGER NOT NULL
        |)""".stripMargin
    ),
    // 行会（#1603）：一个行会一行，data 是 GuildRecord 的 JSON（公告、职位和成员、联盟、行会战）；解散就删掉这一行
    List(
      """CREATE TABLE guilds(
        |  name TEXT PRIMARY KEY COLLATE NOCASE,
        |  data TEXT NOT NULL,
        |  updated_at INTEGER NOT NULL
        |)""".stripMargin
    ),
    // 悬赏登记（#1723）：整份一行（part = board），data 是 BountyState 的 JSON（还在追的悬赏、最近的结果）
    List(
      """CREATE TABLE bounty_board(
        |  part TEXT PRIMARY KEY,
        |  data TEXT NOT NULL,
        |  updated_at INTEGER NOT NULL
        |)""".stripMargin
    ),
    // 交易所（#1776）：一条一行（在卖的一单、欠某人的一笔），data 是 ExchangeEntry 的 JSON
    List(
      """CREATE TABLE exchange(
        |  id INTEGER PRIMARY KEY,
        |  data TEXT NOT NULL,
        |  updated_at INTEGER NOT NULL
        |)""".stripMargin
    ),
    // 跑过的一次性数据迁移（#1859，见 DataMigrations）：名字 + 跑的时刻
    List(
      """CREATE TABLE data_migrations(
        |  name TEXT PRIMARY KEY,
        |  applied_at INTEGER NOT NULL
        |)""".stripMargin
    )
  )

  private def migrate(c: Connection): Unit =
    val current = Using.resource(c.createStatement())(st => Using.resource(st.executeQuery("PRAGMA user_version"))(rs => rs.getInt(1)))
    versions.zipWithIndex.drop(current).foreach { (stmts, i) =>
      Using.resource(c.createStatement()) { st =>
        stmts.foreach(st.execute)
        st.execute(s"PRAGMA user_version=${i + 1}")
      }
    }

  // ---- 小工具：参数化查询 ----

  def update(c: Connection, sql: String, args: Any*): Int =
    Using.resource(prepare(c, sql, args)) (_.executeUpdate())

  def query[A](c: Connection, sql: String, args: Any*)(row: ResultSet => A): List[A] =
    Using.resource(prepare(c, sql, args)) { st =>
      Using.resource(st.executeQuery()) { rs =>
        val b = List.newBuilder[A]
        while rs.next() do b += row(rs)
        b.result()
      }
    }

  def insert(c: Connection, sql: String, args: Any*): Long =
    Using.resource(prepare(c, sql, args)) { st =>
      st.executeUpdate(): Unit
      Using.resource(c.createStatement())(s => Using.resource(s.executeQuery("SELECT last_insert_rowid()"))(_.getLong(1)))
    }

  private def prepare(c: Connection, sql: String, args: Seq[Any]): PreparedStatement =
    val st = c.prepareStatement(sql)
    args.zipWithIndex.foreach {
      case (v: String, i)  => st.setString(i + 1, v)
      case (v: Long, i)    => st.setLong(i + 1, v)
      case (v: Int, i)     => st.setInt(i + 1, v)
      case (null, i)       => st.setNull(i + 1, java.sql.Types.NULL)
      case (v, i)          => throw IllegalArgumentException(s"不支持的参数类型 ${v.getClass} (#${i + 1})")
    }
    st
