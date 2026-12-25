package proteus
package server

import scala.util.control.NonFatal

import io.grpc.{Metadata, ServerCall, ServerCallHandler, Status, StatusException, StatusRuntimeException}

/**
  * An interface for a server backend that can handle RPCs.
  * The backend is parameterized by the type of unary and streaming RPCs it can handle, and the context type for the server.
  */
trait ServerBackend[Unary[_], Streaming[_], Context] {
  type Tag[A]

  def handler[Request, Response](rpc: ServerRpc[Unary, Streaming, Tag, Context, Request, Response]): ServerCallHandler[Request, Response]
}

object ServerBackend {
  private[server] def sendUnaryResponse[Response](call: ServerCall[?, Response], response: Response): Unit = {
    call.sendHeaders(new Metadata())
    call.sendMessage(response)
  }

  /**
    * Merges any `StatusException` trailers into `responseMetadata` (preserving user-set headers) before closing.
    */
  private[server] def closeCallWithError[Request, Response](
    call: ServerCall[Request, Response],
    ex: Throwable,
    responseMetadata: Metadata
  ): Unit = {
    val (status, trailers) = ex match {
      case e: StatusException        => (e.getStatus, e.getTrailers)
      case e: StatusRuntimeException => (e.getStatus, e.getTrailers)
      case e                         => (Status.INTERNAL.withDescription(e.getMessage).withCause(e), null)
    }
    if (trailers != null) responseMetadata.merge(trailers)
    call.close(status, responseMetadata)
  }

  private[server] def directUnaryHandler[Request, Response](run: (Request, GrpcContext) => Response): ServerCallHandler[Request, Response] =
    new ServerCallHandler[Request, Response] {
      def startCall(call: ServerCall[Request, Response], headers: Metadata): ServerCall.Listener[Request] = {
        val responseMetadata = new Metadata()
        val ctx              = GrpcContext.fromCall(call, headers, responseMetadata)
        call.request(2)
        new UnaryInputListener[Request, Response](call) {
          protected def onRequest(req: Request): Unit =
            try {
              sendUnaryResponse(call, run(req, ctx))
              call.close(Status.OK, responseMetadata)
            } catch {
              case NonFatal(ex) => closeCallWithError(call, ex, responseMetadata)
            }
        }
      }
    }
}
