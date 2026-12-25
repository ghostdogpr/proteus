package proteus

import java.util.concurrent.TimeUnit

import com.google.protobuf.DescriptorProtos.FileDescriptorProto
import io.grpc.{ServerInterceptor as _, *}
import io.grpc.protobuf.services.ProtoReflectionServiceV1
import zio.*
import zio.stream.*
import zio.test.*

import proteus.GrpcTestUtils.*
import proteus.client.ZioClientBackend
import proteus.server.*

object ZioBackendSpec extends ZIOSpecDefault {

  def processComplexRequestZio(req: ComplexRequest): IO[StatusException, ComplexResponse] =
    ZIO.succeed(processComplexRequest(req))

  val serverService = ServerService(using ZioServerBackend)
    .rpc(complexRpc, processComplexRequestZio)
    .build(testService)

  def processWithMetadataZio(req: MetadataRequest, ctx: GrpcContext): IO[StatusException, MetadataResponse] =
    ZIO.succeed(processWithMetadata(req, ctx))

  val metadataServerService = ServerService(using ZioServerBackend)
    .rpcWithContext(metadataRpc, processWithMetadataZio)
    .build(metadataService)

  def clientStreamingZio(stream: ZStream[Any, StatusException, StreamRequest]): IO[StatusException, StreamResponse] =
    stream.runFold(0)((acc, req) => acc + req.value).map(sum => StreamResponse(sum))

  def serverStreamingZio(req: StreamRequest): ZStream[Any, StatusException, StreamResponse] =
    ZStream.range(1, req.value + 1).map(i => StreamResponse(i))

  def bidiStreamingZio(stream: ZStream[Any, StatusException, StreamRequest]): ZStream[Any, StatusException, StreamResponse] =
    stream.map(req => StreamResponse(req.value * 2))

  val streamingServerService = ServerService(using ZioServerBackend)
    .rpc(clientStreamingRpc, clientStreamingZio)
    .rpc(serverStreamingRpc, serverStreamingZio)
    .rpc(bidiStreamingRpc, bidiStreamingZio)
    .build(streamingService)

  val firstMessageServerService = ServerService(using ZioServerBackend)
    .rpc(clientStreamingRpc, (stream: ZStream[Any, StatusException, StreamRequest]) => stream.runHead.map(h => StreamResponse(h.fold(0)(_.value))))
    .rpc(serverStreamingRpc, serverStreamingZio)
    .rpc(bidiStreamingRpc, bidiStreamingZio)
    .build(streamingService)

  private val throwOnStartInterceptor = new ClientInterceptor {
    def interceptCall[Req, Resp](method: MethodDescriptor[Req, Resp], callOptions: CallOptions, next: Channel): ClientCall[Req, Resp] =
      new ForwardingClientCall.SimpleForwardingClientCall[Req, Resp](next.newCall(method, callOptions)) {
        override def start(responseListener: ClientCall.Listener[Resp], headers: Metadata): Unit =
          throw new RuntimeException("start boom")
      }
  }

  private def withServerZio[E, A](services: ServerServiceDefinition*)(use: ManagedChannel => IO[E, A]): IO[E, A] =
    ZIO.acquireReleaseWith(ZIO.succeed(startServer(services*)))((server, channel) => ZIO.succeedBlocking(stopServer(server, channel)))((_, channel) =>
      use(channel)
    )

  private def withBackend[E, A](services: ServerServiceDefinition*)(use: ZioClientBackend => IO[E, A]): IO[E, A] =
    withServerZio(services*)(channel => use(ZioClientBackend(channel)))

  def spec = suite("ZioBackendSpec")(
    test("should list services via gRPC reflection client") {
      withBackend(serverService, ProtoReflectionServiceV1.newInstance.bindService()) { clientBackend =>
        val client         = reflectionClient(clientBackend)
        val requestStream  = ZStream.succeed(ServerReflectionRequest("localhost", MessageRequest.ListServices("")))
        val responseStream = client(requestStream)
        val program        =
          for {
            responses <- responseStream.runCollect
          } yield responses.headOption
            .flatMap {
              case ServerReflectionResponse(_, _, MessageResponse.ListServicesResponse(services)) =>
                Some(services.map(_.name))
              case _                                                                              => None
            }
            .getOrElse(List.empty)

        program
          .flatMap(serviceNames => assertTrue(serviceNames.contains("test.package.TestService")))
      }
    },
    test("should handle bytes fields via gRPC reflection") {
      withBackend(serverService, ProtoReflectionServiceV1.newInstance.bindService()) { clientBackend =>
        val client  = reflectionClient(clientBackend)
        val program = for {
          responses <- client(
                         ZStream.succeed(
                           ServerReflectionRequest("localhost", MessageRequest.FileContainingSymbol("grpc.reflection.v1.ServerReflection"))
                         )
                       ).runCollect

          result = responses.headOption.collect { case ServerReflectionResponse(_, _, MessageResponse.FileDescriptorResponse(fileDescriptorProto)) =>
                     fileDescriptorProto
                   }
        } yield result

        program
          .flatMap(descriptorBytesOpt =>
            assertTrue(
              descriptorBytesOpt.map(_.map(bytes => FileDescriptorProto.parseFrom(bytes).getPackage)).exists(_.contains("grpc.reflection.v1"))
            )
          )
      }
    },
    test("should handle complex gRPC request/response with zio backend") {
      withBackend(serverService) { clientBackend =>
        val client  = clientBackend.client(complexRpc, testService)
        val program = for {

          response1 <- client(sampleRequest)
          response2 <- client(sampleRequest.copy(contact = ContactMethod.Phone("555-0123", "US"), priority = Priority.Low))
          response3 <- client(sampleRequest.copy(contact = ContactMethod.Slack("my-workspace", "#general"), count = None))
        } yield (response1, response2, response3)

        program
          .flatMap(result => assertTrue(validateComplexResponse(result._1, result._2, result._3)))
      }
    },
    test("should handle client and server metadata") {
      withBackend(metadataServerService) { clientBackend =>
        val requestMetadata = new Metadata()
        requestMetadata.put(Metadata.Key.of("client-id", Metadata.ASCII_STRING_MARSHALLER), "zio-client-789")

        val client  = clientBackend.clientWithMetadata(metadataRpc, metadataService)
        val program = client(MetadataRequest("hello zio metadata"), requestMetadata)

        program
          .flatMap(result => assertTrue(validateMetadataResponse(result._1, result._2, "zio-client-789", "hello zio metadata")))
      }
    },
    test("should handle client streaming") {
      withBackend(streamingServerService) { clientBackend =>
        val client        = clientBackend.client(clientStreamingRpc, streamingService)
        val requestStream = ZStream(StreamRequest(1), StreamRequest(2), StreamRequest(3), StreamRequest(4))
        val program       = client(requestStream)

        program
          .flatMap(response => assertTrue(response.result == 10)) // 1+2+3+4 = 10
      }
    },
    test("should handle server streaming") {
      withBackend(streamingServerService) { clientBackend =>
        val client         = clientBackend.client(serverStreamingRpc, streamingService)
        val responseStream = client(StreamRequest(5))
        val program        = responseStream.runCollect

        program
          .flatMap(responses =>
            assertTrue(responses == Chunk(StreamResponse(1), StreamResponse(2), StreamResponse(3), StreamResponse(4), StreamResponse(5)))
          )
      }
    },
    test("should handle bidirectional streaming") {
      withBackend(streamingServerService) { clientBackend =>
        val client         = clientBackend.client(bidiStreamingRpc, streamingService)
        val requestStream  = ZStream(StreamRequest(10), StreamRequest(20), StreamRequest(30))
        val responseStream = client(requestStream)
        val program        = responseStream.runCollect

        program
          .flatMap(responses => assertTrue(responses == Chunk(StreamResponse(20), StreamResponse(40), StreamResponse(60))))
      }
    },
    test("should handle server interceptor that changes the effect type") {
      val backend       = ZioServerBackend(
        new ServerInterceptor[
          IO[StatusException, *],
          IO[String, *],
          ZStream[Any, StatusException, *],
          ZStream[Any, String, *],
          GrpcContext,
          GrpcContext
        ] {
          def unary[Req: ProtobufCodec, Resp: ProtobufCodec](
            io: GrpcContext => IO[String, Resp]
          ): (Req => GrpcContext => IO[StatusException, Resp])                                          =
            _ => ctx => io(ctx).mapError(error => Status.INTERNAL.withDescription(error).asException())
          def clientStreaming[Req: ProtobufCodec, Resp: ProtobufCodec](
            io: ZStream[Any, String, Req] => GrpcContext => IO[String, Resp]
          ): (ZStream[Any, StatusException, Req] => GrpcContext => IO[StatusException, Resp])           =
            stream => ctx => io(stream.mapError(_.getMessage))(ctx).mapError(error => Status.INTERNAL.withDescription(error).asException())
          def serverStreaming[Req: ProtobufCodec, Resp: ProtobufCodec](
            io: GrpcContext => ZStream[Any, String, Resp]
          ): (Req => GrpcContext => ZStream[Any, StatusException, Resp])                                =
            _ => ctx => io(ctx).mapError(error => Status.INTERNAL.withDescription(error).asException())
          def bidiStreaming[Req: ProtobufCodec, Resp: ProtobufCodec](
            io: ZStream[Any, String, Req] => GrpcContext => ZStream[Any, String, Resp]
          ): (ZStream[Any, StatusException, Req] => GrpcContext => ZStream[Any, StatusException, Resp]) =
            stream => ctx => io(stream.mapError(_.getMessage))(ctx).mapError(error => Status.INTERNAL.withDescription(error).asException())
        },
        Runtime.default,
        16
      )
      val serverService = ServerService(using backend)
        .rpc(complexRpc, _ => ZIO.fail("boom"))
        .build(testService)

      withBackend(serverService) { clientBackend =>
        val client  = clientBackend.client(complexRpc, testService)
        val program = client(sampleRequest).either

        program
          .flatMap(result => assertTrue(result.left.map(_.getStatus().getDescription()) == Left("boom")))
      }
    },
    test("client streaming should fail with StatusException, not die, when call.start throws") {
      withServerZio(streamingServerService) { channel =>
        val intercepted   = ClientInterceptors.intercept(channel, throwOnStartInterceptor)
        val clientBackend = ZioClientBackend(intercepted)

        val client        = clientBackend.client(clientStreamingRpc, streamingService)
        val requestStream = ZStream(StreamRequest(1), StreamRequest(2))

        client(requestStream).exit
          .flatMap(exit => assertTrue(exit.causeOption.exists(_.failureOption.isDefined)))
      }
    },
    test("client streaming should not hang when the request stream dies with a defect") {
      withBackend(streamingServerService) { clientBackend =>
        val client        = clientBackend.client(clientStreamingRpc, streamingService)
        val requestStream = ZStream(StreamRequest(1)).map[StreamRequest](_ => throw new RuntimeException("stream boom"))

        client(requestStream).exit
          .timeout(Duration.fromSeconds(10))
          .flatMap(result => assertTrue(result.exists(_.isFailure)))
      }
    } @@ TestAspect.withLiveClock,
    test("client streaming should return when the server replies before the request stream ends") {
      withBackend(firstMessageServerService) { clientBackend =>
        val client        = clientBackend.client(clientStreamingRpc, streamingService)
        val requestStream = ZStream.succeed(StreamRequest(5)) ++ ZStream.never

        client(requestStream).disconnect
          .timeout(Duration.fromSeconds(10))
          .flatMap(result => assertTrue(result.map(_.result) == Some(5)))
      }
    } @@ TestAspect.withLiveClock,
    test("client streaming should be interruptible while the request stream is pending") {
      withBackend(streamingServerService) { clientBackend =>
        val client = clientBackend.client(clientStreamingRpc, streamingService)

        client(ZStream.never)
          .timeout(Duration.fromMillis(500))
          .disconnect
          .timeout(Duration.fromSeconds(10))
          .flatMap(result => assertTrue(result == Some(None)))
      }
    } @@ TestAspect.withLiveClock,
    test("bidi streaming should fail with StatusException, not die, when call.start throws") {
      withServerZio(streamingServerService) { channel =>
        val intercepted   = ClientInterceptors.intercept(channel, throwOnStartInterceptor)
        val clientBackend = ZioClientBackend(intercepted)

        val client        = clientBackend.client(bidiStreamingRpc, streamingService)
        val requestStream = ZStream(StreamRequest(1), StreamRequest(2))

        client(requestStream).runCollect.exit
          .flatMap(exit => assertTrue(exit.causeOption.exists(_.failureOption.isDefined)))
      }
    },
    test("call options should be evaluated when the effect runs, not when it is built") {
      withBackend(serverService, streamingServerService) { clientBackend =>
        val withDeadline: CallOptions => CallOptions = _.withDeadlineAfter(500, TimeUnit.MILLISECONDS)
        val unaryCall                                = clientBackend.client(complexRpc, testService, withDeadline)(sampleRequest)
        val streamingCall                            = clientBackend.client(serverStreamingRpc, streamingService, withDeadline)(StreamRequest(3))

        (ZIO.sleep(1.second) *> unaryCall.zip(streamingCall.runCollect))
          .flatMap { case (response, responses) =>
            assertTrue(response.processedName == "TEST-SERVICE", responses.map(_.result) == Chunk(1, 2, 3))
          }
      }
    } @@ TestAspect.withLiveClock,
    test("request metadata should not be shared or mutated across runs") {
      withBackend(serverService, metadataServerService) { clientBackend =>
        val requestMetadata = new Metadata()
        requestMetadata.put(Metadata.Key.of("client-id", Metadata.ASCII_STRING_MARSHALLER), "zio-client-789")

        val unaryClient    = clientBackend.client(complexRpc, testService)
        val metadataClient = clientBackend.clientWithMetadata(metadataRpc, metadataService)
        val unaryCall      = unaryClient(sampleRequest)
        val metadataCall   = metadataClient(MetadataRequest("hello"), requestMetadata)

        (ZIO.collectAllPar(List.fill(50)(unaryCall)) <*> metadataCall.repeatN(2))
          .flatMap { case (responses, (response, _)) =>
            assertTrue(
              responses.forall(_.processedName == "TEST-SERVICE"),
              response.clientId == "zio-client-789",
              requestMetadata.keys.size == 1
            )
          }
      }
    }
  )
}
