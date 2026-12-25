package proteus.examples.routeguide.fs2

import java.util.concurrent.TimeUnit

import cats.effect.{IO, IOApp, Ref, Resource}
import cats.effect.std.Dispatcher
import io.grpc.{ManagedChannel, ManagedChannelBuilder}

import proteus.client.Fs2ClientBackend
import proteus.examples.routeguide.*

object RouteGuideExample extends IOApp.Simple {
  val channelResource: Resource[IO, ManagedChannel] =
    Resource.make(
      IO.delay(ManagedChannelBuilder.forAddress("localhost", 8981).usePlaintext().build())
    )(channel => IO.blocking(channel.shutdown().awaitTermination(5, TimeUnit.SECONDS): Unit))

  val run: IO[Unit] =
    Dispatcher.parallel[IO].use { implicit dispatcher =>
      for {
        _ <- IO.println("=== Proteus Route Guide Example (FS2) ===")
        _ <- IO.println(routeGuideService.render(Nil))

        routeNotes <- Ref.of[IO, Map[Point, List[RouteNote]]](Map.empty)

        server = RouteGuideServer(8981, routeNotes)

        _ <- server.serverResource.flatMap(_ => channelResource).use { channel =>
               IO.println("Running Route Guide demo...") >>
                 RouteGuideClient(Fs2ClientBackend[IO](channel, dispatcher)).runDemo
             }
      } yield ()
    }
}
