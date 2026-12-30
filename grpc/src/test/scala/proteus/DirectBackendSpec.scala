package proteus

import io.grpc.{Metadata, Status}
import zio.test.*

import proteus.GrpcTestUtils.*
import proteus.client.DirectClientBackend
import proteus.server.{DirectServerBackend, GrpcContext, ServerService}

object DirectBackendSpec extends ZIOSpecDefault {

  val testServiceDef = ServerService(using DirectServerBackend)
    .rpc(complexRpc, processComplexRequest)
    .build(testService)

  val metadataServiceDef = ServerService(using DirectServerBackend)
    .rpcWithContext(metadataRpc, processWithMetadata)
    .build(metadataService)

  val failingServiceDef = ServerService(using DirectServerBackend)
    .rpc(failingRpc, _ => throw Status.NOT_FOUND.withDescription("missing").asRuntimeException())
    .build(failingService)

  // Same-named services in different packages
  case class SimpleRequest(value: String) derives ProtobufCodec
  case class SimpleResponse(result: String) derives ProtobufCodec
  val simpleRpc       = Rpc.unary[SimpleRequest, SimpleResponse]("Process")
  val serviceAlpha    = Service("pkg.alpha", "MyService").rpc(simpleRpc)
  val serviceBeta     = Service("pkg.beta", "MyService").rpc(simpleRpc)
  val serviceAlphaDef = ServerService(using DirectServerBackend)
    .rpc(simpleRpc, req => SimpleResponse(req.value))
    .build(serviceAlpha)
  val serviceBetaDef  = ServerService(using DirectServerBackend)
    .rpc(simpleRpc, req => SimpleResponse(req.value))
    .build(serviceBeta)

  def spec = suite("DirectBackendSpec")(
    test("should handle complex gRPC request/response with direct backend") {
      withServer(testServiceDef) { channel =>
        val client = new DirectClientBackend(channel).client(complexRpc, testService)

        val testRequest = sampleRequest
        val response    = client(testRequest)

        val testRequest2 = testRequest.copy(contact = ContactMethod.Phone("555-0123", "US"), priority = Priority.Low)
        val response2    = client(testRequest2)

        val testRequest3 = testRequest.copy(contact = ContactMethod.Slack("my-workspace", "#general"), count = None)
        val response3    = client(testRequest3)

        assertTrue(validateComplexResponse(response, response2, response3))
      }
    },
    test("should handle client and server metadata") {
      withServer(metadataServiceDef) { channel =>
        val client = new DirectClientBackend(channel).clientWithMetadata(metadataRpc, metadataService)

        val requestMetadata = new Metadata()
        requestMetadata.put(Metadata.Key.of("client-id", Metadata.ASCII_STRING_MARSHALLER), "test-client-123")

        val request                      = MetadataRequest("hello metadata")
        val (response, responseMetadata) = client(request, requestMetadata)

        assertTrue(validateMetadataResponse(response, responseMetadata, "test-client-123", "hello metadata"))
      }
    },
    test("should preserve explicit gRPC statuses") {
      withServer(failingServiceDef) { channel =>
        val client = new DirectClientBackend(channel).client(failingRpc, failingService)

        val error =
          try {
            client(MetadataRequest("boom"))
            None
          } catch {
            case ex: io.grpc.StatusRuntimeException => Some(ex)
          }

        assertTrue(error.exists(_.getStatus.getCode == Status.Code.NOT_FOUND)) &&
          assertTrue(error.exists(_.getStatus.getDescription == "missing"))
      }
    },
    test("should resolve same-named services in different packages via reflection") {
      val services = List(serviceAlphaDef, serviceBetaDef)
      assertTrue(
        resolveServiceSymbol(services, "pkg.alpha.MyService"),
        resolveServiceSymbol(services, "pkg.beta.MyService")
      )
    },
    test("should resolve a service that uses the request of another service via reflection") {
      case class BatchRequest(requests: List[SimpleRequest]) derives ProtobufCodec
      val batchRpc = Rpc.unary[BatchRequest, SimpleResponse]("ProcessAll")
      val batch    = Service("pkg.alpha", "BatchService").rpc(batchRpc).dependsOn(serviceAlpha.toDependency("my_service"))
      val batchDef = ServerService(using DirectServerBackend)
        .rpc(batchRpc, req => SimpleResponse(req.requests.map(_.value).mkString))
        .build(batch)

      val services = List(batchDef, serviceAlphaDef)
      assertTrue(
        resolveServiceSymbol(services, "pkg.alpha.MyService"),
        resolveServiceSymbol(services, "pkg.alpha.BatchService"),
        resolveServiceSymbol(services, "pkg.alpha.SimpleRequest"),
        resolveServiceSymbol(List(batchDef), "pkg.alpha.SimpleRequest")
      )
    }
  )
}
