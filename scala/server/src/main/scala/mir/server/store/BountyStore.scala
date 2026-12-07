package mir.server.store

import mir.social.{BountyLedger, BountyState}
import zio.json.*

/**
 * 悬赏登记（#1723，表 bounty_board）：整份一行（part = board），内容是 BountyState 的 JSON（还在追的、最近的结果、下一份编号）。
 * 游戏线程每次改了当场整份存（份数少：一个雇主最多几份、结果只留最近几条）；开服时读回来交给 mir.social.BountyBoard。解不开就从空的开始并打日志。
 */
final class BountyStore(db: Db) extends BountyLedger:
  def load(): BountyState =
    db.run(Db.query(_, "SELECT data FROM bounty_board WHERE part = ?", BountyStore.Part)(_.getString(1))).headOption.fold(BountyState()) { json =>
      json.fromJson[BountyState] match
        case Right(s) => s
        case Left(e) =>
          System.err.println(s"悬赏登记解不开，从空的开始：$e")
          BountyState()
    }

  def save(state: BountyState): Unit = db.run { c =>
    Db.update(c, "INSERT INTO bounty_board(part, data, updated_at) VALUES (?, ?, ?) ON CONFLICT(part) DO UPDATE SET data = excluded.data, updated_at = excluded.updated_at",
      BountyStore.Part, state.toJson, System.currentTimeMillis()): Unit
  }

object BountyStore:
  private val Part = "board"
