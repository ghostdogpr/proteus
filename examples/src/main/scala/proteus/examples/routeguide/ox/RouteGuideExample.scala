package proteus.examples.routeguide.ox

import java.util.concurrent.TimeUnit

import io.grpc.ManagedChannelBuilder
import ox.{inScopeRunner, supervised}

import proteus.client.OxClientBackend
import proteus.examples.routeguide.*

object RouteGuideExample {
  def main(args: Array[String]): Unit = {
    println("=== Proteus Route Guide Example (Ox) ===")
    println(routeGuideService.render(Nil))

    supervised {
      val server     = RouteGuideServer(8982, inScopeRunner())
      val grpcServer = server.start()

      try {
        println("Running Route Guide demo...")
        val channel = ManagedChannelBuilder.forAddress("localhost", 8982).usePlaintext().build()
        try RouteGuideClient(OxClientBackend(channel)).runDemo()
        finally channel.shutdown().awaitTermination(5, TimeUnit.SECONDS): Unit
      } finally
        grpcServer.shutdown().awaitTermination(5, TimeUnit.SECONDS): Unit
    }
  }
}
