package proteus
package server

import io.grpc.ServerCallHandler

/**
  * A server backend that uses direct style to handle RPCs (no wrapper monad is used).
  * Streaming is not supported.
  *
  * @param interceptor an interceptor that can run on every request.
  */
class DirectServerBackend[Context](interceptor: ServerContextInterceptor[[A] =>> A, [A] =>> A, GrpcContext, Context])
  extends ServerBackend[[A] =>> A, [A] =>> A, Context] {
  type Tag[A] = NoTag[A]

  def handler[Request, Response](rpc: ServerRpc[[A] =>> A, [A] =>> A, Tag, Context, Request, Response]): ServerCallHandler[Request, Response] =
    rpc match {
      case server.ServerRpc.Unary(rpc, logic) =>
        ServerBackend.directUnaryHandler((req, ctx) => interceptor.unary(c => logic(req, c))(using rpc.requestCodec, rpc.responseCodec)(req)(ctx))
      case _                                  =>
        throw new UnsupportedOperationException("The direct backend only supports unary RPCs")
    }
}

/**
  * A server backend that uses direct style to handle RPCs (no wrapper monad is used).
  * Streaming is not supported.
  * This backend doesn't have any interceptors.
  */
object DirectServerBackend extends DirectServerBackend(ServerInterceptor.empty)
