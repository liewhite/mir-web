package mir.server.store

import mir.core.MonsterName
import mir.world.Chronicle

/** 一次 boss 归属（#1555）：哪只 boss、归谁（角色名，也可能是人机的名字）、什么时候（毫秒，墙上时钟）。 */
final case class BossKill(monster: MonsterName, owner: String, at: Long)

object BossKill:
  /** 世界报来的事里，有归属的 boss 死亡才算一次（虎卫、鹰卫这类只盯不算 boss 的也在内，排行时再按 boss 名单筛）。 */
  def of(e: Chronicle, at: Long): Option[BossKill] = e match
    case Chronicle.BossSlain(m, _, Some(owner), _, _) => Some(BossKill(m, owner, at))
    case _                                           => None

/** boss 归属记到哪儿：游戏线程在 boss 死时调。 */
trait BossKillLog:
  def record(k: BossKill): Unit

object BossKillLog:
  /** 不记（测试、命令行） */
  val Off: BossKillLog = _ => ()

/** 一个角色打了某种 boss 几次 */
final case class BossTally(owner: String, monster: MonsterName, count: Int)

/** 表 boss_kills：只追加、按时间段汇总。 */
final class BossKills(db: Db) extends BossKillLog:
  def record(k: BossKill): Unit =
    db.run(Db.insert(_, "INSERT INTO boss_kills(monster, owner, at) VALUES (?, ?, ?)", k.monster.value, k.owner, k.at)): Unit

  /** since（含）以来每人每种 boss 各几次。 */
  def tally(since: Long): List[BossTally] =
    db.run(Db.query(_, "SELECT owner, monster, count(*) FROM boss_kills WHERE at >= ? GROUP BY owner, monster", since)(rs =>
      BossTally(rs.getString(1), MonsterName(rs.getString(2)), rs.getInt(3))
    ))
