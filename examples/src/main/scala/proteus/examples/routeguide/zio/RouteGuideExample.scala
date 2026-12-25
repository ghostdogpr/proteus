package proteus.examples.routeguide.zio

import java.util.concurrent.TimeUnit

import io.grpc.{ManagedChannel, ManagedChannelBuilder}
import zio.*

import proteus.*
import proteus.client.ZioClientBackend
import proteus.examples.routeguide.*

object RouteGuideExample extends ZIOAppDefault {

  val channelResource: ZIO[Scope, Throwable, ManagedChannel] =
    ZIO.acquireRelease(
      ZIO.attempt(ManagedChannelBuilder.forAddress("localhost", 8980).usePlaintext().build())
    )(channel => ZIO.attemptBlocking(channel.shutdown().awaitTermination(5, TimeUnit.SECONDS)).ignoreLogged)

  val run =
    for {
      _ <- ZIO.log("=== Proteus Route Guide Example ===")
      _ <- ZIO.log(routeGuideService.render(Nil))

      routeNotes <- Ref.make(Map.empty[Point, List[RouteNote]])

      server = RouteGuideServer(8980, routeNotes)

      _ <- ZIO.scoped {
             server.serverResource *>
               ZIO.log("Running Route Guide demo...") *>
               channelResource.flatMap(channel => RouteGuideClient(ZioClientBackend(channel)).runDemo)
           }
    } yield ()
}
