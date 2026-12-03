package mir.server.store

import mir.social.{GuildLedger, GuildRecord}
import zio.json.*

/**
 * 行会（#1603，表 guilds）：一个行会一行，内容是 GuildRecord 的 JSON。游戏线程每次改了某个行会当场存它（改动少，一行很小）；
 * 开服时整表读回来交给 mir.social.Social。解不开的行跳过并打日志。
 */
final class GuildStore(db: Db) extends GuildLedger:
  def all(): List[GuildRecord] =
    db.run(Db.query(_, "SELECT name, data FROM guilds ORDER BY rowid")(rs => rs.getString(1) -> rs.getString(2))).flatMap { (name, json) =>
      json.fromJson[GuildRecord] match
        case Right(g) => Some(g)
        case Left(e) =>
          System.err.println(s"行会 $name 的存档解不开，跳过：$e")
          None
    }

  def save(g: GuildRecord): Unit = db.run { c =>
    Db.update(c, "INSERT INTO guilds(name, data, updated_at) VALUES (?, ?, ?) ON CONFLICT(name) DO UPDATE SET data = excluded.data, updated_at = excluded.updated_at",
      g.name, g.toJson, System.currentTimeMillis()): Unit
  }

  def remove(name: String): Unit = db.run(c => Db.update(c, "DELETE FROM guilds WHERE name = ?", name): Unit)
