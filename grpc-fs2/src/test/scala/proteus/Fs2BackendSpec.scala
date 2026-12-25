package proteus

import cats.effect.IO
import cats.effect.std.Dispatcher
import cats.effect.unsafe.implicits.global
import fs2.Stream
import io.grpc.{Metadata, ServerServiceDefinition}
import zio.test.*

import proteus.GrpcTestUtils.*
import proteus.client.Fs2ClientBackend
import proteus.server.{Fs2ServerBackend, GrpcContext, ServerService}

object Fs2BackendSpec extends ZIOSpecDefault {

  def processComplexRequestFs2(req: ComplexRequest): IO[ComplexResponse] =
    IO.pure(processComplexRequest(req))

  def processWithMetadataFs2(req: MetadataRequest, ctx: GrpcContext): IO[MetadataResponse] =
    IO.pure(processWithMetadata(req, ctx))

  def clientStreamingFs2(stream: Stream[IO, StreamRequest]): IO[StreamResponse] =
    stream.fold(0)((acc, req) => acc + req.value).compile.lastOrError.map(sum => StreamResponse(sum))

  def serverStreamingFs2(req: StreamRequest): Stream[IO, StreamResponse] =
    Stream.range(1, req.value + 1).map(i => StreamResponse(i))

  def bidiStreamingFs2(stream: Stream[IO, StreamRequest]): Stream[IO, StreamResponse] =
    stream.map(req => StreamResponse(req.value * 2))

  private def withBackend[A](services: Fs2ServerBackend[IO, IO, GrpcContext] => Seq[ServerServiceDefinition])(use: Fs2ClientBackend[IO] => IO[A]): A =
    Dispatcher
      .parallel[IO]
      .use { dispatcher =>
        IO(startServer(services(Fs2ServerBackend[IO](dispatcher))*))
          .bracket((_, channel) => use(Fs2ClientBackend[IO](channel, dispatcher)))((server, channel) => IO(stopServer(server, channel)))
      }
      .unsafeRunSync()

  def spec = suite("Fs2BackendSpec")(
    test("should list services via gRPC reflection client") {
      val reflectionService = io.grpc.protobuf.services.ProtoReflectionServiceV1.newInstance.bindService()
      val result            =
        withBackend(backend => Seq(ServerService(using backend).rpc(complexRpc, processComplexRequestFs2).build(testService), reflectionService)) {
          clientBackend =>
            val requestStream = Stream.emit(ServerReflectionRequest("localhost", MessageRequest.ListServices("")))
            reflectionClient(clientBackend)(requestStream).compile.toList
        }
      val serviceNames      = result.headOption.collect { case ServerReflectionResponse(_, _, MessageResponse.ListServicesResponse(services)) =>
        services.map(_.name)
      }

      assertTrue(serviceNames.exists(_.contains("test.package.TestService")))
    },
    test("should handle complex gRPC request/response with fs2 backend") {
      val result =
        withBackend(backend => Seq(ServerService(using backend).rpc(complexRpc, processComplexRequestFs2).build(testService))) { clientBackend =>
          val client = clientBackend.client(complexRpc, testService)
          for {
            response1 <- client(sampleRequest)
            response2 <- client(sampleRequest.copy(contact = ContactMethod.Phone("555-0123", "US"), priority = Priority.Low))
            response3 <- client(sampleRequest.copy(contact = ContactMethod.Slack("my-workspace", "#general"), count = None))
          } yield (response1, response2, response3)
        }

      assertTrue(validateComplexResponse(result._1, result._2, result._3))
    },
    test("should handle client and server metadata") {
      val result =
        withBackend(backend => Seq(ServerService(using backend).rpcWithContext(metadataRpc, processWithMetadataFs2).build(metadataService))) {
          clientBackend =>
            val requestMetadata = new Metadata()
            requestMetadata.put(Metadata.Key.of("client-id", Metadata.ASCII_STRING_MARSHALLER), "fs2-client-101")

            val client = clientBackend.clientWithMetadata(metadataRpc, metadataService)
            client(MetadataRequest("hello fs2 metadata"), requestMetadata)
        }

      assertTrue(validateMetadataResponse(result._1, result._2, "fs2-client-101", "hello fs2 metadata"))
    },
    test("should handle client streaming") {
      val service = Service("ClientStreamingService").rpc(clientStreamingRpc)
      val result  =
        withBackend(backend => Seq(ServerService(using backend).rpc(clientStreamingRpc, clientStreamingFs2).build(service))) { clientBackend =>
          val requestStream = Stream(StreamRequest(1), StreamRequest(2), StreamRequest(3), StreamRequest(4))
          clientBackend.client(clientStreamingRpc, service)(requestStream)
        }

      assertTrue(result.result == 10) // 1+2+3+4 = 10
    },
    test("should handle server streaming") {
      val service = Service("ServerStreamingService").rpc(serverStreamingRpc)
      val result  = withBackend(backend => Seq(ServerService(using backend).rpc(serverStreamingRpc, serverStreamingFs2).build(service))) {
        clientBackend => clientBackend.client(serverStreamingRpc, service)(StreamRequest(5)).compile.toList
      }

      assertTrue(result == List(StreamResponse(1), StreamResponse(2), StreamResponse(3), StreamResponse(4), StreamResponse(5)))
    },
    test("should handle bidirectional streaming") {
      val service = Service("BidiStreamingService").rpc(bidiStreamingRpc)
      val result  = withBackend(backend => Seq(ServerService(using backend).rpc(bidiStreamingRpc, bidiStreamingFs2).build(service))) { clientBackend =>
        val requestStream = Stream(StreamRequest(10), StreamRequest(20), StreamRequest(30))
        clientBackend.client(bidiStreamingRpc, service)(requestStream).compile.toList
      }

      assertTrue(result == List(StreamResponse(20), StreamResponse(40), StreamResponse(60)))
    }
  )
}
