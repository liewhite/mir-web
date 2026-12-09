package mir.client.game

import mir.auto.Sight
import mir.core.*
import mir.data.Catalog
import mir.protocol.ActorView
import mir.rules.{RandomMove, SafeZone}
import mir.view.ViewState

/** 挂机（mir.auto.Pilot）这一帧看到的东西：客户端核心的视野副本和本地状态。每帧新建一个，帧内不变的只算一次。 */
final class ClientSight(client: GameClient, val me: ActorView, val now: Millis) extends Sight:
  def view: ViewState                  = client.view
  lazy val actors: Iterable[ActorView] = client.actors.toVector
  def catalog: Catalog                 = client.catalog
  def arrivedAt: Millis                = client.arrivedAt
  def revealedAt: Option[Millis]       = client.revealedAt
  def ready: Boolean                   = client.canAct(me, now)
  def spellReady: Boolean              = client.canSpell(me, now)
  def isEnemy(a: ActorView): Boolean   = client.isEnemy(a)
  def harms(a: ActorView): Boolean     = client.harms(a)
  def canAttack(a: ActorView): Boolean = client.canAttack(a)
  lazy val passable: Cell => Boolean   = client.passable
  def walkable: Cell => Boolean        = c => client.map.exists(_.terrain.walkable(c))
  lazy val doors: Set[Cell]            = client.view.map.fold(Set.empty)(catalog.routesByMap.getOrElse(_, Nil).map(_.at).toSet)
  def inSafeZone(c: Cell): Boolean     = client.view.map.exists(SafeZone.covers(_, c))
  lazy val randomRefusal: Option[String] = client.view.map.flatMap(catalog.map).flatMap(m => RandomMove.scrollRefusal(m))
