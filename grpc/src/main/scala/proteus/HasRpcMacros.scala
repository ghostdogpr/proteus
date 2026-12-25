package proteus

import scala.quoted.*

object HasRpcMacros {

  private def decomposeIntersection(using Quotes)(tpe: quotes.reflect.TypeRepr): List[quotes.reflect.TypeRepr] = {
    import quotes.reflect.*
    tpe.dealias match {
      case AndType(left, right)        => decomposeIntersection(left) ++ decomposeIntersection(right)
      case t if t =:= TypeRepr.of[Any] => Nil
      case t                           => List(t)
    }
  }

  private def rpcName(using Quotes)(tpe: quotes.reflect.TypeRepr): String = {
    import quotes.reflect.*
    tpe match {
      case TermRef(_, name) => name
      case _                => tpe.show
    }
  }

  private def checkMissing[S: Type, R: Type](message: String => String)(using Quotes): Unit = {
    import quotes.reflect.*
    if (!(TypeRepr.of[S] <:< TypeRepr.of[R])) {
      val sComponents = decomposeIntersection(TypeRepr.of[S])
      val missing     = decomposeIntersection(TypeRepr.of[R]).filterNot(r => sComponents.exists(s => s =:= r))
      report.errorAndAbort(message(missing.map(rpcName).mkString(", ")))
    }
  }

  def checkAllRpcs[S: Type, R: Type](using Quotes): Expr[HasAllRpcs[S, R]] = {
    checkMissing[S, R](names =>
      s"The service definition is missing the following RPCs that were registered on the server: $names. " +
        "Make sure all RPCs added via .rpc(...) are also defined in the Service."
    )
    '{ null.asInstanceOf[HasAllRpcs[S, R]] }
  }

  def checkAllServerRpcs[S: Type, R: Type](using Quotes): Expr[HasAllServerRpcs[S, R]] = {
    checkMissing[S, R](names =>
      s"The server is missing implementations for the following RPCs: $names. " +
        "Make sure all RPCs in the Service definition are registered on the server via .rpc(...)."
    )
    '{ null.asInstanceOf[HasAllServerRpcs[S, R]] }
  }

  def checkRpc[S: Type, R: Type](using Quotes): Expr[HasRpc[S, R]] = {
    checkMissing[S, R](name =>
      s"The RPC '$name' is not registered in the service. " +
        "Make sure the RPC is included in the Service definition."
    )
    '{ null.asInstanceOf[HasRpc[S, R]] }
  }
}
