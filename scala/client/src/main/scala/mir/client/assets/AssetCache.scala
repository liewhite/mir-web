package mir.client.assets

import org.scalajs.dom
import org.scalajs.macrotaskexecutor.MacrotaskExecutor.Implicits.*

import scala.concurrent.Future
import scala.scalajs.js
import scala.util.Try

/**
 * 素材在本机的持久副本（浏览器 Cache Storage，#1424）。地面图一共约 3.9GB，浏览器普通网页缓存是各网站共用、有上限的，
 * 装不下就把旧的挤掉，去过的图再去还要重下；Cache Storage 按网站单独给配额（Chrome 可达磁盘的一大半），不会被别的网站挤掉。
 * 键是带版本号的素材地址，版本变了自然对不上；旧版本的条目开页后清掉（prune）。
 * 打不开（http 页面、老浏览器、隐私模式）就是 Off：照旧只走普通缓存。存不进去（配额满）不报错，删掉最早存的一批腾地方。
 */
sealed trait AssetCache:
  /** 本机存的这个地址的副本；没有为 None。 */
  def lookup(url: String): Future[Option[dom.Response]]
  /** 存一份（r 要是还没读过正文的副本）；失败不报错。 */
  def save(url: String, r: dom.Response): Unit
  /** 删掉一条（存坏了读不出来时）。 */
  def evict(url: String): Unit
  /** 删掉版本已经不是 current（素材路径 → 当前版本）给出的条目，返回删了几条。 */
  def prune(current: String => String): Future[Int]

object AssetCache:
  val Name = "mir-assets"

  case object Off extends AssetCache:
    def lookup(url: String): Future[Option[dom.Response]] = Future.successful(None)
    def save(url: String, r: dom.Response): Unit           = ()
    def evict(url: String): Unit                            = ()
    def prune(current: String => String): Future[Int]        = Future.successful(0)

  final class On(cache: dom.Cache) extends AssetCache:
    /** 正在腾地方：同时有很多张图存不进去时只腾一次 */
    private var trimming = false

    def lookup(url: String): Future[Option[dom.Response]] =
      cache.`match`(url).toFuture
        .map(r => if js.isUndefined(r) then None else Some(r.asInstanceOf[dom.Response]))
        .recover(_ => None)

    def save(url: String, r: dom.Response): Unit =
      cache.put(url, r).toFuture.failed.foreach { e =>
        if quotaFull(e) then trim()
      }

    def evict(url: String): Unit = cache.delete(url).toFuture.failed.foreach(_ => ())

    def prune(current: String => String): Future[Int] =
      cache.keys().toFuture.flatMap { reqs =>
        val stale = reqs.toList.map(_.url).filter(u => AssetCache.versioned(u).forall((path, v) => current(path) != v))
        Future.traverse(stale)(u => cache.delete(u).toFuture.recover(_ => false)).map(_.size)
      }.recover(_ => 0)

    /** 配额满了：删掉最早存的四分之一（keys 按存入先后排），后面的新图才存得进去。 */
    private def trim(): Unit =
      if !trimming then
        trimming = true
        cache.keys().toFuture
          .flatMap { reqs =>
            val old = reqs.toList.take((reqs.length / 4).max(1))
            Future.traverse(old)(q => cache.delete(q).toFuture.recover(_ => false))
          }
          .onComplete(_ => trimming = false)

    private def quotaFull(e: Throwable): Boolean = e match
      case js.JavaScriptException(d: dom.DOMException) => d.name == "QuotaExceededError"
      case _                                          => false

  /** 打开本机素材库，顺便申请持久存储（浏览器同意了就不会在磁盘紧张时先清它；不同意也照样能用）。 */
  def open(): Future[AssetCache] =
    // 从 window 上取属性，不能写 js.Dynamic.global.caches：非安全来源（http 且不是本机地址，如经 tailscale 打开测试服）
    // 没有 caches 这个全局名，直接引用会抛 ReferenceError、启动黑屏（#1706）；取属性只得到 undefined，退回不缓存
    val caches = dom.window.asInstanceOf[js.Dynamic].selectDynamic("caches")
    if js.isUndefined(caches) || caches == null then Future.successful(Off)
    else
      requestPersist()
      caches.asInstanceOf[dom.CacheStorage].open(Name).toFuture.map(c => On(c): AssetCache).recover(_ => Off)

  private def requestPersist(): Unit =
    val storage = dom.window.navigator.asInstanceOf[js.Dynamic].storage
    if !js.isUndefined(storage) && !js.isUndefined(storage.persist) then
      Try(storage.persist().asInstanceOf[js.Promise[Boolean]].toFuture.failed.foreach(_ => ())): Unit

  /** 素材地址拆成（素材路径, 版本）：".../assets/ground/0/3_5.webp?v=abc" → ("ground/0/3_5.webp", "abc")；认不出为 None。 */
  def versioned(url: String): Option[(String, String)] =
    val at = url.indexOf("/assets/")
    val q  = url.indexOf("?v=")
    if at < 0 || q < at then None
    else Some(url.substring(at + "/assets/".length, q) -> url.substring(q + 3))

  /** 本机素材库约占多少 MB（浏览器估的整个网站的用量）；设置窗口显示用，隔几秒才真去问一次。 */
  object Usage:
    private var mb: Option[Int]  = None
    private var askedAt: Double  = -1e9

    def current: Option[Int] =
      val now = dom.window.performance.now()
      if now - askedAt > 5000 then
        askedAt = now
        val storage = dom.window.navigator.asInstanceOf[js.Dynamic].storage
        if !js.isUndefined(storage) && !js.isUndefined(storage.estimate) then
          Try(storage.estimate().asInstanceOf[js.Promise[js.Dynamic]].toFuture.foreach { est =>
            if !js.isUndefined(est.usage) then mb = Some((est.usage.asInstanceOf[Double] / 1048576).round.toInt)
          }): Unit
      mb
