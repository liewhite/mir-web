package mir.client.assets

import mir.client.net.HttpStatus
import mir.core.MapId
import org.scalajs.dom
import org.scalajs.macrotaskexecutor.MacrotaskExecutor.Implicits.*

import scala.concurrent.{Future, Promise}
import scala.scalajs.js
import scala.scalajs.js.typedarray.ArrayBuffer

/**
 * 素材地址与下载：assets/ 下的文件（服务端登录后才给），URL 带文件所在目录的素材版本（assets/version.json）让浏览器在素材更新后
 * 重新下载、没变的继续用缓存。有版本号的素材另存一份在本机素材库（AssetCache，#1424），先查它，没有才下载。
 * 网络会间歇掉线，下载都带重试；404 不重试（素材里本来就没有）。
 */
final class Assets(versions: Assets.Versions, cache: AssetCache):
  def url(path: String): String = s"assets/$path?v=${versions.of(path)}"

  def text(path: String): Future[String] = get(path)(_.text())

  def bytes(path: String): Future[ArrayBuffer] = get(path)(_.arrayBuffer())

  /**
   * 下载一张图：本机素材库有就从库里读出来解码；没有就下载、存一份再解码。
   * 库用不了（或从库里读的解不出来）就用 <img> 直接加载（走浏览器普通缓存）。
   */
  def image(path: String, tries: Int = 4): Future[dom.HTMLImageElement] =
    if !keep(path) then imageDirect(path, tries)
    else
      // 下载失败（已带重试）照常报错；拿到了数据却解不出来，删掉库里那份、改用 <img> 直接加载
      get(path)(_.blob()).flatMap { b =>
        Assets.imgFromBlob(b).recoverWith { case _ =>
          cache.evict(url(path))
          imageDirect(path, tries)
        }
      }

  /**
   * 用 <img> 直接加载（走浏览器缓存）；失败时 <img> 看不到状态码，就用 HEAD 问一下：
   * 404 是素材里没有（Missing，不再试），其他（断网、请求被取消、没解码出来）退避后重试，和 fetch 一样最多 4 次（#1251）。
   */
  private def imageDirect(path: String, tries: Int): Future[dom.HTMLImageElement] =
    val u = url(path)
    def attempt(i: Int): Future[dom.HTMLImageElement] =
      Assets.loadImg(u).recoverWith { case e =>
        Assets.status(u).flatMap {
          case 404                 => Future.failed(Assets.Missing(path))
          case _ if i + 1 >= tries => Future.failed(e)
          case _                   => Assets.sleep(800 * (i + 1)).flatMap(_ => attempt(i + 1))
        }
      }
    attempt(0)

  def map(id: MapId, asset: String): Future[MapData] =
    bytes(s"map/$asset.bin").flatMap(buf => MapData.parse(id, asset, buf).fold(e => Future.failed(Exception(e)), Future.successful))

  /** 清掉本机素材库里版本已过时的条目（开页后过一会儿在后台做，不和进图抢）。 */
  def pruneStale(): Future[Int] = cache.prune(versions.of)

  /** 版本是 "0"（版本表里没有这个目录）的不存库：同一个地址可能对应不同内容。 */
  private def keep(path: String): Boolean = versions.of(path) != "0"

  /** 先查本机素材库，有就读它（读坏了删掉再下载）；没有就下载（带重试），下到的存一份进库。 */
  private def get[A](path: String)(read: dom.Response => js.Promise[A]): Future[A] =
    val u = url(path)
    def download: Future[A] = Assets.retry(u) { r =>
      if keep(path) then cache.save(u, r.clone())
      read(r)
    }
    if !keep(path) then download
    else
      cache.lookup(u).flatMap {
        case Some(r) => read(r).toFuture.recoverWith { case _ => cache.evict(u); download }
        case None    => download
      }

object Assets:
  /** 素材里没有这个文件（404）。 */
  final case class Missing(path: String) extends Exception(s"素材里没有 $path")

  /**
   * 素材版本。服务端按目录给（`{"dirs":{"data":"…","img/hum":"…"}}`，#1420），只改了游戏数据时图的地址不变；
   * 本机开发页（dev-serve）发的是管线写的静态 version.json（`{"v":…}`），全素材一个版本。
   */
  enum Versions:
    case PerDir(dirs: Map[String, String])
    case Uniform(v: String)

    /** path 所在目录的版本；页面打开后才加的目录（版本表里没有）用 "0"，服务端对不上版本就每次拿 ETag 问，不会拿到旧图。 */
    def of(path: String): String = this match
      case PerDir(dirs) => dirs.getOrElse(Versions.dirOf(path), "0")
      case Uniform(v)   => v

  object Versions:
    /** "img/hum/0.json" → "img/hum"；根上的文件 → ""（和服务端 AssetVersion 一致） */
    def dirOf(path: String): String = path.lastIndexOf('/') match
      case -1 => ""
      case i  => path.substring(0, i)

    /** 解 version.json；认不出的格式当版本 "0"（只影响缓存，不影响游戏）。 */
    def parse(j: js.Dynamic): Versions =
      if !js.isUndefined(j.dirs) then
        PerDir(j.dirs.asInstanceOf[js.Dictionary[Any]].iterator.map((k, v) => k -> v.toString).toMap)
      else if !js.isUndefined(j.v) then Uniform(j.v.toString)
      else Uniform("0")

  /** 读素材版本、打开本机素材库；版本拿不到就用 "0"（只影响缓存，不影响游戏）。 */
  def load(): Future[Assets] =
    val versions = dom.fetch("assets/version.json", new dom.RequestInit { cache = dom.RequestCache.`no-store` })
      .toFuture
      .flatMap(r =>
        if r.ok then r.json().toFuture.map(j => Versions.parse(j.asInstanceOf[js.Dynamic]))
        else Future.successful(Versions.Uniform("0")))
      .recover(_ => Versions.Uniform("0"))
    versions.zip(AssetCache.open()).map(Assets(_, _))

  /**
   * 服务端当前构建的提交（version.json 的 build，#1517）；问不到、没有（本机开发页的静态 version.json）为 None，不会失败。
   * 只在启动读数据出错时问，正常启动不多发请求。
   */
  def serverBuild(): Future[Option[String]] =
    dom.fetch("assets/version.json", new dom.RequestInit { cache = dom.RequestCache.`no-store` })
      .toFuture
      .flatMap(r => if r.ok then r.json().toFuture.map(j => buildOf(j.asInstanceOf[js.Dynamic])) else Future.successful(None))
      .recover(_ => None)

  /** 从解好的 version.json 取 build；不是非空字符串就是没有 */
  def buildOf(j: js.Dynamic): Option[String] =
    (j.build: Any) match
      case s: String if s.nonEmpty => Some(s)
      case _                       => None

  def sleep(ms: Int): Future[Unit] =
    val p = Promise[Unit]()
    dom.window.setTimeout(() => p.success(()), ms)
    p.future

  /** 从库里读出的图片数据解码成 <img>（临时 blob 地址，解码完就收回）。 */
  private def imgFromBlob(b: dom.Blob): Future[dom.HTMLImageElement] =
    val u = dom.URL.createObjectURL(b)
    val f = loadImg(u)
    f.onComplete(_ => dom.URL.revokeObjectURL(u))
    f

  private def loadImg(u: String): Future[dom.HTMLImageElement] =
    val p   = Promise[dom.HTMLImageElement]()
    val img = dom.document.createElement("img").asInstanceOf[dom.HTMLImageElement]
    img.asInstanceOf[js.Dynamic].decoding = "async"
    img.addEventListener("load", (_: dom.Event) => p.trySuccess(img): Unit)
    img.addEventListener("error", (_: dom.Event) => p.tryFailure(Exception(s"图片没加载出来 $u")): Unit)
    img.src = u
    p.future

  /** HEAD 问状态码；请求本身失败（断网）算 0。 */
  private def status(u: String): Future[Int] =
    dom.fetch(u, new dom.RequestInit { method = dom.HttpMethod.HEAD }).toFuture.map(_.status).recover(_ => 0)

  private def retry[A](u: String, tries: Int = 4)(read: dom.Response => js.Promise[A]): Future[A] =
    def attempt(i: Int): Future[A] =
      dom.fetch(u).toFuture.flatMap { r =>
        if r.status == 404 then Future.failed(Missing(u))
        else if !r.ok then Future.failed(HttpStatus(u, r.status))
        else read(r).toFuture
      }.recoverWith {
        case m: Missing                => Future.failed(m)
        case e if i + 1 >= tries       => Future.failed(e)
        case _                         => sleep(800 * (i + 1)).flatMap(_ => attempt(i + 1))
      }
    attempt(0)
