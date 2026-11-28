package zio.http.netty.server

import io.netty.channel.{Channel, ChannelHandler, ChannelInitializer}
import zio.*
import zio.http.{Driver, Server}
import zio.http.netty.{ChannelFactories, NettyConfig}
import zio.http.netty.Names

/**
 * zio-http（3.11.6）的服务端，只多一件事：每条新连接的 Netty 管道里，在 zio-http 的请求处理器（`HTTP_REQUEST`）前面
 * 插一个我们给的处理器（#1391 用它给 WebSocket 开 permessage-deflate，见 mir.server.http.WsCompression）。
 *
 * zio-http 没有公开改管道的口子，组装驱动要用的 AppRef、ServerInboundHandler、Server.base 都是包内私有，
 * 所以这个文件放在 zio-http 自己的包里。内容照抄 NettyDriver.manual / customized 和 Server.customized，
 * 只把 ServerChannelInitializer 包了一层。**升级 zio-http 时对照新版这几处核一遍**（ServerSpec 的压缩测试会先报）。
 */
object PipelineHook:

  /** 和 `Server.customized` 一样的层；extra 每条连接调一次，造一个新的处理器（处理器带状态，不能共用）。 */
  def server(name: String, extra: () => ChannelHandler): ZLayer[Server.Config & NettyConfig, Throwable, Driver & Server] =
    val initializer: ZLayer[ServerInboundHandler & Server.Config, Nothing, ChannelInitializer[Channel]] =
      ZLayer.fromFunction { (handler: ServerInboundHandler, cfg: Server.Config) =>
        val base = ServerChannelInitializer(cfg, handler)
        new ChannelInitializer[Channel]:
          override def initChannel(ch: Channel): Unit =
            base.initChannel(ch)
            ch.pipeline().addBefore(Names.HttpRequestHandler, name, extra()): Unit
      }
    val driver: ZLayer[Server.Config & NettyConfig, Throwable, Driver] =
      ZLayer.makeSome[Server.Config & NettyConfig, Driver](
        ServerEventLoopGroups.live,
        ChannelFactories.Server.fromConfig,
        ZLayer(AppRef.empty),
        ServerInboundHandler.live,
        initializer,
        ZLayer(NettyDriver.make)
      )
    val base: ZLayer[Driver & Server.Config, Throwable, Server] = ZLayer.suspend(Server.base)
    ZLayer.makeSome[Server.Config & NettyConfig, Driver & Server](driver, base)
