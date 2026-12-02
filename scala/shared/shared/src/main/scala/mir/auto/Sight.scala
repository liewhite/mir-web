package mir.auto

import mir.core.*
import mir.data.Catalog
import mir.protocol.ActorView
import mir.view.ViewState

/**
 * 挂机（#1483：在客户端算，服务端只执行指令）看得到的东西：客户端从视野副本（ViewState）和本地状态取，只读。
 * 和手动操作一样只知道视野里的东西，判定以服务端为准。
 */
trait Sight:
  /** 现在（服务端时钟） */
  def now: Millis
  def view: ViewState
  /** 自己（本地先走后的样子） */
  def me: ActorView
  /** 视野里的全部对象（含自己） */
  def actors: Iterable[ActorView]
  def catalog: Catalog
  /** 进这张图（含同图传送、随机）的时刻（服务端时钟） */
  def arrivedAt: Millis
  /** 上次出手（攻击、放会现身的技能）的时刻：自动隐身、自动随机照它等一会儿 */
  def revealedAt: Option[Millis]
  /** 能出下一个动作：上一步有回音、攻击施法动作做完 */
  def ready: Boolean
  /** 能放下一个魔法：ready 且离上一个魔法够了施法间隔（#1525：放完魔法走路只等动作，再放魔法等间隔） */
  def spellReady: Boolean
  /** 能自己去打的（野怪等，和服务端 Look.hostile 同一条） */
  def isEnemy(a: ActorView): Boolean
  /** 能亲手打的（含守卫、PK 对象） */
  def canAttack(a: ActorView): Boolean
  /** 此刻能走进去的格子：地形能走、没站人 */
  def passable: Cell => Boolean
  /** 地形能走 */
  def walkable: Cell => Boolean
  /** 本图通往别的图的门所在的格子（踩上去就换图） */
  def doors: Set[Cell]
  def inSafeZone(c: Cell): Boolean
  /** 这张图不许用随机传送卷的原因（mir.rules.RandomMove，如试炼房 #1560）；自动随机、血少自动随机在这种图上不去试 */
  def randomRefusal: Option[String]

/** 玩家亲手在做的事（客户端操作层的意图）：挂机让着它，不走动、不找怪。 */
enum Hand:
  case Free
  /** 在走、对话、挖矿、亲手打怪；foe 是亲手在打的目标（自动施毒补它的毒） */
  case Busy(foe: Option[ActorId])
