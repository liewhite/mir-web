package mir.server.http

import io.netty.channel.ChannelHandler
import io.netty.handler.codec.http.websocketx.extensions.WebSocketServerExtensionHandler
import io.netty.handler.codec.http.websocketx.extensions.compression.PerMessageDeflateServerExtensionHandshaker
import zio.ZLayer
import zio.http.{Driver, Server, SocketDecoder, WebSocketConfig}
import zio.http.netty.NettyConfig
import zio.http.netty.server.PipelineHook

/**
 * WebSocket 压缩（#1391，11-28 用户定：省出网流量，kaojiang 是有流量配额的轻量服务器）：permessage-deflate（RFC 7692），
 * 浏览器握手时自己提出、服务端同意后每帧自动压缩解压，页面代码不用改；不支持的客户端（如冒烟检查用的 Java 客户端）照旧不压缩。
 *
 * 带上下文（context takeover）：同一条连接的压缩字典跨消息保留，游戏消息大多是重复的字段名和相近的数，压缩率比逐条压高得多；
 * 代价是每条连接常驻一份压缩状态（zlib 默认参数约 300KB 内存）。
 * 玩家发来的指令解压后最多 MaxInflated 字节，防有人发「压缩炸弹」撑爆内存（正常指令几百字节）。
 */
object WsCompression:
  private val MaxInflated = 256 * 1024

  /** Netty 的默认参数（压缩级别 6、窗口 15、两边都带上下文），只加了解压上限。 */
  private def handler(): ChannelHandler =
    WebSocketServerExtensionHandler(PerMessageDeflateServerExtensionHandshaker(MaxInflated))

  /**
   * WebSocket 连接的帧设置：帧解码器要允许扩展位（RSV1 = 这帧压缩过），否则浏览器发来的第一条压缩指令就被当成坏帧断开。
   * 和 `server` 配套用。
   */
  val socketConfig: WebSocketConfig =
    WebSocketConfig.default.decoderConfig(SocketDecoder.default.extensions(true))

  /** 代替 `Server.customized`：同样的 HTTP 服务端，WebSocket 能协商压缩（连接要用 `socketConfig`）。 */
  val server: ZLayer[Server.Config & NettyConfig, Throwable, Driver & Server] =
    PipelineHook.server("MIR_WS_DEFLATE", () => handler())
