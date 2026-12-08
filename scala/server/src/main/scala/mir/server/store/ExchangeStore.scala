package mir.server.store

import mir.social.{ExchangeEntry, ExchangeLedger}
import zio.json.*

/**
 * 交易所（#1776，表 exchange）：一条一行（在卖的一单、欠某人的一笔），id 全服不重，内容是 ExchangeEntry 的 JSON。
 * 游戏线程每次改动当场写，放进和拿掉的在同一个事务里（卖掉一单 = 拿掉这单 + 记一笔欠卖家的钱）；开服时整表读回来交给 mir.social.ExchangeBoard。
 * 解不开的行跳过并打日志（行留在库里，不删，查得到）。
 */
final class ExchangeStore(db: Db) extends ExchangeLedger:
  def all(): List[ExchangeEntry] =
    db.run(Db.query(_, "SELECT id, data FROM exchange ORDER BY id")(rs => rs.getLong(1) -> rs.getString(2))).flatMap { (id, json) =>
      json.fromJson[ExchangeEntry] match
        case Right(e) => Some(e)
        case Left(err) =>
          System.err.println(s"交易所第 $id 条解不开，跳过：$err")
          None
    }

  def write(put: List[ExchangeEntry], drop: List[Long]): Unit = db.transaction { c =>
    val now = System.currentTimeMillis()
    put.foreach(e => Db.update(c, "INSERT INTO exchange(id, data, updated_at) VALUES (?, ?, ?) ON CONFLICT(id) DO UPDATE SET data = excluded.data, updated_at = excluded.updated_at",
      e.id, e.toJson, now))
    drop.foreach(id => Db.update(c, "DELETE FROM exchange WHERE id = ?", id))
  }
