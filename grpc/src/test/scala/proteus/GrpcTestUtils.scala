package proteus

import java.util.concurrent.{CompletableFuture, TimeUnit}

import io.grpc.*
import io.grpc.netty.{NettyChannelBuilder, NettyServerBuilder}
import io.grpc.protobuf.services.ProtoReflectionServiceV1
import io.grpc.reflection.v1.{ServerReflectionGrpc, ServerReflectionRequest}

import proteus.server.GrpcContext

object GrpcTestUtils {

  enum Priority derives ProtobufCodec {
    case Low, Medium, High, Critical
  }

  enum ContactMethod derives ProtobufCodec {
    case Email(address: String)
    case Phone(number: String, country: String)
    case Slack(workspace: String, channel: String)
  }

  case class Address(street: String, city: String, country: String, zipCode: Int) derives ProtobufCodec

  case class ComplexRequest(
    id: Long,
    name: String,
    isActive: Boolean,
    score: Double,
    numbers: List[Int],
    tags: List[String],
    metadata: Map[String, Int],
    priority: Priority,
    contact: ContactMethod,
    address: Address,
    count: Option[Int]
  ) derives ProtobufCodec

  case class ComplexResponse(
    processedId: Long,
    processedName: String,
    wasActive: Boolean,
    adjustedScore: Double,
    processedNumbers: List[Int],
    processedTags: List[String],
    responseMetadata: Map[String, Int],
    resultPriority: Priority,
    preferredContact: ContactMethod,
    confirmedAddress: Address,
    processingNote: String
  ) derives ProtobufCodec

  case class MetadataRequest(message: String) derives ProtobufCodec
  case class MetadataResponse(echo: String, clientId: String, serverNote: String) derives ProtobufCodec

  case class StreamRequest(value: Int) derives ProtobufCodec
  case class StreamResponse(result: Int) derives ProtobufCodec

  given ProtobufDeriver = ProtobufDeriver

  val complexRpc  = Rpc.unary[ComplexRequest, ComplexResponse]("ProcessComplex")
  val testService = Service("test.package", "TestService").rpc(complexRpc)

  val metadataRpc     = Rpc.unary[MetadataRequest, MetadataResponse]("ProcessWithMetadata")
  val metadataService = Service("test.package", "MetadataService").rpc(metadataRpc)

  val failingRpc     = Rpc.unary[MetadataRequest, MetadataResponse]("AlwaysFail")
  val failingService = Service("test.package", "FailingService").rpc(failingRpc)

  val clientStreamingRpc = Rpc.clientStreaming[StreamRequest, StreamResponse]("ClientStreaming")
  val serverStreamingRpc = Rpc.serverStreaming[StreamRequest, StreamResponse]("ServerStreaming")
  val bidiStreamingRpc   = Rpc.bidiStreaming[StreamRequest, StreamResponse]("BidiStreaming")

  val streamingService = Service("test.package", "StreamingService")
    .rpc(clientStreamingRpc)
    .rpc(serverStreamingRpc)
    .rpc(bidiStreamingRpc)

  val sampleRequest = ComplexRequest(
    12345L,
    "test-service",
    true,
    95.5,
    List(1, 2, 3, 5, 8, 13),
    List("important", "test", "grpc"),
    Map("version" -> 1, "env" -> 2),
    Priority.High,
    ContactMethod.Email("test@example.com"),
    Address("123 Test St", "Test City", "Test Country", 12345),
    Some(42)
  )

  def processComplexRequest(req: ComplexRequest): ComplexResponse =
    ComplexResponse(
      processedId = req.id * 2,
      processedName = req.name.toUpperCase,
      wasActive = req.isActive,
      adjustedScore = req.score + 10.0,
      processedNumbers = req.numbers.map(_ + 1),
      processedTags = req.tags.map(_.reverse),
      responseMetadata = req.metadata ++ Map("processed" -> 1, "server" -> 2),
      resultPriority = req.priority match {
        case Priority.Low      => Priority.Medium
        case Priority.Medium   => Priority.High
        case Priority.High     => Priority.Critical
        case Priority.Critical => Priority.Critical
      },
      preferredContact = req.contact,
      confirmedAddress = req.address.copy(zipCode = req.address.zipCode + 1000),
      processingNote = req.count.map(c => s"Count was $c").getOrElse("No count provided")
    )

  def processWithMetadata(req: MetadataRequest, ctx: GrpcContext): MetadataResponse = {
    val clientId = Option(ctx.requestMetadata.get(Metadata.Key.of("client-id", Metadata.ASCII_STRING_MARSHALLER))).getOrElse("unknown")
    ctx.responseMetadata.put(Metadata.Key.of("server-response", Metadata.ASCII_STRING_MARSHALLER), "processed")
    MetadataResponse(req.message.toUpperCase, clientId, "Server processed with metadata")
  }

  private val expectedResponse = ComplexResponse(
    processedId = 24690L,
    processedName = "TEST-SERVICE",
    wasActive = true,
    adjustedScore = 105.5,
    processedNumbers = List(2, 3, 4, 6, 9, 14),
    processedTags = List("tnatropmi", "tset", "cprg"),
    responseMetadata = Map("version" -> 1, "env" -> 2, "processed" -> 1, "server" -> 2),
    resultPriority = Priority.Critical,
    preferredContact = ContactMethod.Email("test@example.com"),
    confirmedAddress = Address("123 Test St", "Test City", "Test Country", 13345),
    processingNote = "Count was 42"
  )

  def validateComplexResponse(response: ComplexResponse, response2: ComplexResponse, response3: ComplexResponse): Boolean =
    response == expectedResponse &&
      response2 == expectedResponse.copy(resultPriority = Priority.Medium, preferredContact = ContactMethod.Phone("555-0123", "US")) &&
      response3 == expectedResponse.copy(preferredContact = ContactMethod.Slack("my-workspace", "#general"), processingNote = "No count provided")

  def validateMetadataResponse(response: MetadataResponse, responseMetadata: Metadata, expectedClientId: String, expectedMessage: String): Boolean =
    response.echo == expectedMessage.toUpperCase &&
      response.clientId == expectedClientId &&
      response.serverNote == "Server processed with metadata" &&
      responseMetadata.get(Metadata.Key.of("server-response", Metadata.ASCII_STRING_MARSHALLER)) == "processed"

  def startServer(services: ServerServiceDefinition*): (Server, ManagedChannel) = {
    val builder = NettyServerBuilder.forPort(0)
    services.foreach(builder.addService(_))
    val server  = builder.build().start()
    (server, NettyChannelBuilder.forAddress("localhost", server.getPort).usePlaintext().build())
  }

  def stopServer(server: Server, channel: ManagedChannel): Unit = {
    server.shutdown().awaitTermination(5, TimeUnit.SECONDS)
    channel.shutdown().awaitTermination(5, TimeUnit.SECONDS): Unit
  }

  def withServer[A](services: ServerServiceDefinition*)(use: ManagedChannel => A): A = {
    val (server, channel) = startServer(services*)
    try use(channel)
    finally stopServer(server, channel)
  }

  def resolveServiceSymbol(serverDefinitions: List[ServerServiceDefinition], symbolToResolve: String): Boolean =
    withServer((ProtoReflectionServiceV1.newInstance.bindService() :: serverDefinitions)*) { channel =>
      val reflectionStub  = ServerReflectionGrpc.newStub(channel)
      val future          = new CompletableFuture[Boolean]()
      val requestObserver = reflectionStub.serverReflectionInfo(new io.grpc.stub.StreamObserver[io.grpc.reflection.v1.ServerReflectionResponse] {
        def onNext(response: io.grpc.reflection.v1.ServerReflectionResponse): Unit =
          if (response.hasFileDescriptorResponse) future.complete(true): Unit
          else if (response.hasErrorResponse) future.complete(false): Unit
          else ()
        def onError(throwable: Throwable): Unit                                    = future.completeExceptionally(throwable): Unit
        def onCompleted(): Unit                                                    = if (!future.isDone) future.complete(false): Unit
      })
      requestObserver.onNext(ServerReflectionRequest.newBuilder().setFileContainingSymbol(symbolToResolve).build())
      requestObserver.onCompleted()
      future.get(2, TimeUnit.SECONDS)
    }
}
