package proteus.examples.routeguide.kyo

import java.util.concurrent.TimeUnit

import io.grpc.{ManagedChannel, ManagedChannelBuilder}
import kyo.*

import proteus.client.KyoClientBackend
import proteus.examples.routeguide.*

object RouteGuideExample extends KyoApp {
  val channelResource: ManagedChannel < (Scope & Async) =
    Scope.acquireRelease(
      Sync.defer(ManagedChannelBuilder.forAddress("localhost", 8980).usePlaintext().build())
    )(channel => Sync.defer(channel.shutdown().awaitTermination(5, TimeUnit.SECONDS)))

  run {
    for {
      _ <- Console.printLine("=== Proteus Route Guide Example ===")
      _ <- Console.printLine(routeGuideService.render(Nil))

      routeNotes <- AtomicRef.init(Map.empty[Point, List[RouteNote]])

      server = RouteGuideServer(8980, routeNotes)

      _ <- Scope.run {
             server.serverResource
               .andThen(Console.printLine("Running Route Guide demo..."))
               .andThen(channelResource.map(channel => RouteGuideClient(KyoClientBackend(channel)).runDemo))
           }
    } yield ()
  }
}
