package mir.server

import mir.protocol.*
import zio.json.*

import java.net.URI
import java.net.http.{HttpClient, HttpRequest, HttpResponse, WebSocket}
import java.util.concurrent.{CompletionStage, LinkedBlockingQueue, TimeUnit}
import scala.annotation.tailrec

/** 测试用的 HTTP 小工具。 */
final class Http(val port: Int):
  val client: HttpClient = HttpClient.newHttpClient()
  def uri(path: String): URI = URI.create(s"http://127.0.0.1:$port$path")

  def get(path: String, headers: (String, String)*): HttpResponse[String] =
    val b = HttpRequest.newBuilder(uri(path)).GET()
    headers.foreach((k, v) => b.header(k, v))
    client.send(b.build(), HttpResponse.BodyHandlers.ofString())

  def post(path: String, body: String, headers: (String, String)*): HttpResponse[String] =
    val b = HttpRequest.newBuilder(uri(path)).POST(HttpRequest.BodyPublishers.ofString(body))
    headers.foreach((k, v) => b.header(k, v))
    client.send(b.build(), HttpResponse.BodyHandlers.ofString())

  def delete(path: String, headers: (String, String)*): HttpResponse[String] =
    val b = HttpRequest.newBuilder(uri(path)).DELETE()
    headers.foreach((k, v) => b.header(k, v))
    client.send(b.build(), HttpResponse.BodyHandlers.ofString())

  /** 登录，返回 cookie（「名=值」）。 */
  def login(account: String, password: String): Option[String] =
    val r = post("/api/login", Map("account" -> account, "password" -> password).toJson)
    Option.when(r.statusCode == 200)(r.headers.firstValue("set-cookie").get.split(';').head)

/** 一个机器人客户端：WebSocket 连上，收到的消息排队，按条件等。 */
final class Bot(http: Http, cookie: String):
  val inbox = LinkedBlockingQueue[ServerMsg]()
  @volatile var closed = false
  /** 服务端关连接时带的关闭码（#1290：停服重启是 1012） */
  @volatile var closeCode: Option[Int] = None

  private val ws: WebSocket = http.client.newWebSocketBuilder()
    .header("Cookie", cookie)
    .buildAsync(URI.create(http.uri("/ws").toString.replace("http:", "ws:")), new WebSocket.Listener:
      private val buf = StringBuilder()
      override def onText(w: WebSocket, data: CharSequence, last: Boolean): CompletionStage[?] =
        buf.append(data)
        if last then
          buf.toString.fromJson[ServerMsg].fold(e => throw AssertionError(s"$e: $buf"), inbox.add)
          buf.clear()
        w.request(1)
        null
      override def onClose(w: WebSocket, code: Int, reason: String): CompletionStage[?] =
        closeCode = Some(code)
        closed = true
        null
    ).get(5, TimeUnit.SECONDS)

  def send(cmd: ClientCmd): Unit = ws.sendText((cmd: ClientCmd).toJson, true).get(5, TimeUnit.SECONDS): Unit

  /** 收到了还没被 await 取走的消息 */
  private val pending = scala.collection.mutable.ArrayBuffer.empty[ServerMsg]

  /** 等第一条满足 f 的消息（早先收到、还没被取走的也算），取走它，别的留着。 */
  def await[A](what: String, timeoutMs: Long = 5000)(f: PartialFunction[ServerMsg, A]): A =
    val deadline = System.currentTimeMillis() + timeoutMs
    @tailrec def loop(): A =
      val i = pending.indexWhere(f.isDefinedAt)
      if i >= 0 then f(pending.remove(i))
      else
        val left = deadline - System.currentTimeMillis()
        Option(inbox.poll(math.max(1, left), TimeUnit.MILLISECONDS)) match
          case Some(m) =>
            pending += m
            loop()
          case None => throw AssertionError(s"等不到：$what（收到过 ${pending.takeRight(8).mkString("; ")}）")
    loop()

  def drop(): Unit = ws.abort()

/**
 * 像浏览器一样提 permessage-deflate 的 WebSocket 客户端（#1391；Java 自带的 WebSocket 客户端不会提）：
 * 手写握手和帧，发出去的消息照浏览器的做法压缩（RSV1 位），收到压缩过的帧就解压（两边都带上下文）。
 */
final class RawWs(port: Int, cookie: String) extends AutoCloseable:
  private val s = java.net.Socket("127.0.0.1", port)
  s.setSoTimeout(10000)
  private val in  = java.io.DataInputStream(s.getInputStream)
  private val out = s.getOutputStream
  private val deflater = java.util.zip.Deflater(java.util.zip.Deflater.DEFAULT_COMPRESSION, true)
  private val inflater = java.util.zip.Inflater(true)
  private val Tail     = Array[Byte](0, 0, -1, -1)

  /** 服务端同意的扩展（响应头 Sec-WebSocket-Extensions，没有就是空串） */
  val extensions: String =
    out.write(
      (s"GET /ws HTTP/1.1\r\nHost: 127.0.0.1:$port\r\nUpgrade: websocket\r\nConnection: Upgrade\r\n" +
        "Sec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\nSec-WebSocket-Version: 13\r\n" +
        s"Sec-WebSocket-Extensions: permessage-deflate; client_max_window_bits\r\nCookie: $cookie\r\n\r\n").getBytes("US-ASCII")
    )
    val head = StringBuilder()
    while !head.endsWith("\r\n\r\n") do
      val b = in.read()
      if b < 0 then throw AssertionError(s"握手没回完就断了：$head")
      head.append(b.toChar)
    head.toString.split("\r\n").collectFirst {
      case l if l.toLowerCase.startsWith("sec-websocket-extensions:") => l.drop(l.indexOf(':') + 1).trim
    }.getOrElse("")

  /** 压缩后发一条文本消息（客户端的帧要加掩码） */
  def sendCompressed(text: String): Unit =
    deflater.setInput(text.getBytes("UTF-8"))
    val buf = new Array[Byte](65536)
    val n   = deflater.deflate(buf, 0, buf.length, java.util.zip.Deflater.SYNC_FLUSH)
    val payload = buf.take(n - 4) // 去掉 SYNC_FLUSH 结尾的 00 00 FF FF（RFC 7692）
    require(payload.length < 126)
    val mask = Array[Byte](1, 2, 3, 4)
    out.write(Array[Byte](0xc1.toByte, (0x80 | payload.length).toByte) ++ mask ++ payload.indices.map(i => (payload(i) ^ mask(i % 4)).toByte))
    out.flush()

  /** 收下一个文本帧：（是否压缩过, 解压后的文本）；连接断了抛错 */
  def next(): (Boolean, String) =
    val b0  = in.readUnsignedByte()
    val len = in.readUnsignedByte() & 0x7f match
      case 126 => in.readUnsignedShort().toLong
      case 127 => in.readLong()
      case n   => n.toLong
    val data = new Array[Byte](len.toInt)
    in.readFully(data)
    val compressed = (b0 & 0x40) != 0
    if (b0 & 0x0f) == 0x8 then throw AssertionError("服务端关了连接")
    if !compressed then (false, String(data, "UTF-8"))
    else
      inflater.setInput(data ++ Tail)
      val o = java.io.ByteArrayOutputStream()
      val buf = new Array[Byte](65536)
      var n = inflater.inflate(buf)
      while n > 0 do
        o.write(buf, 0, n)
        n = inflater.inflate(buf)
      (true, o.toString("UTF-8"))

  def close(): Unit = s.close()
