import ba.sake.potateh.ServerConfig
import ba.sake.sharaf.*
import ba.sake.sharaf.potateh.PotatehSharafServer
import java.net.InetSocketAddress
import java.util.concurrent.Executors

object Main {
  def main(args: Array[String]): Unit = {
    val routes = Routes {
      case GET -> Path()           => Response.default
      case GET -> Path("user", id) => Response.withBody(id)
      case POST -> Path("user")    => Response.default
    }
    val virtualThreads = Executors.newVirtualThreadPerTaskExecutor()
    val config = ServerConfig.Default
      .withBindAddress(new InetSocketAddress("0.0.0.0", 3000))
      .withMaxConnections(1024)
      .withExecutor(virtualThreads)
    val handler = SharafHandler.exceptions(SharafHandler.routes(routes), ExceptionMapper.default)
    val server = PotatehSharafServer(handler, "0.0.0.0", 3000).withConfig(config)
    server.start()
    Runtime.getRuntime.addShutdownHook(new Thread(() => { server.stop(); virtualThreads.shutdownNow(); () }, "sharaf-potateh-shutdown"))
    println("Sharaf listening on port 3000")
  }
}
