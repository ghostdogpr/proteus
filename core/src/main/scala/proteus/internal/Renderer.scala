package proteus
package internal

import proteus.ProtoIR.*
import proteus.internal.Text.*

private[proteus] object Renderer {

  def render(compilationUnit: CompilationUnit): String = {
    val text = many(
      statement(s"""syntax = "proto3""""),
      emptyLine,
      maybe(
        compilationUnit.packageName.map(packageName => many(statement(s"package $packageName"), emptyLine))
      ),
      many(
        compilationUnit.options.map(o => renderOptionStatement(o.name, o.value)) ++
          compilationUnit.options.headOption.toList.map(_ => emptyLine)
      ),
      intersperse(
        many(compilationUnit.statements.map(renderStatement)),
        emptyLine
      ),
      emptyLine
    )

    renderText(text)
  }

  def renderTopLevelDef(topLevelDef: TopLevelDef): Text =
    topLevelDef match {
      case TopLevelDef.MessageDef(message) => renderMessage(message)
      case TopLevelDef.EnumDef(enumDef)    => renderEnum(enumDef)
      case TopLevelDef.ServiceDef(service) => renderService(service)
    }

  private def renderComment(comment: String): Text = {
    val lines = comment.split("\n")
    if (lines.length == 1) {
      line(s"// $comment")
    } else {
      many(lines.map(l => line(s"// $l")).toList)
    }
  }

  private def commentLine(comment: Option[String]): Text =
    comment.map(renderComment).getOrElse(many())

  private def lineWithComment(comment: Option[String], baseLine: String): Text =
    comment match {
      case Some(c) if c.contains("\n") => many(renderComment(c), line(baseLine))
      case Some(c)                     => line(s"$baseLine // $c")
      case None                        => line(baseLine)
    }

  private def renderOptionValCompact(v: OptionVal): String = v match {
    case OptionVal.Identifier(value)                      => value
    case OptionVal.IntLit(value)                          => value.toString
    case OptionVal.FloatLit(value)                        => renderFloatLit(value)
    case OptionVal.StringLit(value)                       => s""""$value""""
    case OptionVal.BoolLit(value)                         => value.toString
    case OptionVal.MessageValue(fields) if fields.isEmpty => "{}"
    case OptionVal.MessageValue(fields)                   =>
      fields.map { case (k, v) => s"$k: ${renderOptionValCompact(v)}" }.mkString("{ ", ", ", " }")
    case OptionVal.ScalarList(values)                     => values.map(renderOptionValCompact).mkString("[", ", ", "]")
    case OptionVal.MessageList(values)                    => values.map(renderOptionValCompact).mkString("[", ", ", "]")
  }

  private def renderFloatLit(value: Double): String =
    if (value == Double.PositiveInfinity) "inf"
    else if (value == Double.NegativeInfinity) "-inf"
    else if (value.isNaN) "nan"
    else value.toString

  private def renderOptionValue(prefix: String, value: OptionVal, suffix: String): Text = value match {
    case OptionVal.MessageValue(fields) if fields.nonEmpty =>
      many(
        line(s"$prefix{"),
        indent(fields.map { case (k, v) => renderOptionValue(s"$k: ", v, "") }),
        line(s"}$suffix")
      )
    case other                                             =>
      line(s"$prefix${renderOptionValCompact(other)}$suffix")
  }

  private def renderInlineOptions(options: List[OptionValue]): String =
    if (options.isEmpty) "" else options.map(o => s"${o.name.render} = ${renderOptionValCompact(o.value)}").mkString(" [", ", ", "]")

  private def renderStatementOptions(options: List[OptionValue]): List[Text] =
    options.map(o => renderOptionStatement(o.name, o.value))

  private def renderOptionStatement(name: OptionName, value: OptionVal): Text =
    renderOptionValue(s"option ${name.render} = ", value, ";")

  private def renderStatement(st: Statement): Text =
    st match {
      case Statement.ImportStatement(path, modifier) =>
        val prefix = modifier.fold("")(_ + " ")
        statement(s"""import $prefix"$path"""")
      case Statement.TopLevelStatement(tld)          => renderTopLevelDef(tld)
    }

  private def renderEnumElement(enumValue: EnumValue): Text = {
    val opts = renderInlineOptions(enumValue.options)
    lineWithComment(enumValue.comment, s"${enumValue.name} = ${enumValue.intValue}$opts;")
  }

  private def block(comment: Option[String], header: String, body: Text*): Text = {
    val content = if (body.forall(toLines(_).isEmpty)) line(s"$header {}") else many(line(s"$header {"), indent(body*), line("}"))
    many(commentLine(comment), content)
  }

  private def renderEnum(enumeration: Enum): Text =
    block(
      enumeration.comment,
      s"enum ${enumeration.name}",
      many(renderStatementOptions(enumeration.options)),
      renderReserved(enumeration.reserved),
      many(enumeration.values.map(renderEnumElement))
    )

  private def renderMessage(message: Message): Text = {
    val hasOtherContent = message.reserved.nonEmpty || message.elements.exists(_ != ProtoIR.excludedMessageElement)
    block(
      message.comment,
      s"message ${message.name}",
      many(renderStatementOptions(message.options)),
      if (message.options.nonEmpty && hasOtherContent) emptyLine else many(),
      renderReserved(message.reserved),
      many(message.elements.map(renderMessageElement))
    )
  }

  private def renderOneOf(oneOf: OneOf): Text =
    block(
      oneOf.comment,
      s"oneof ${oneOf.name}",
      many(renderStatementOptions(oneOf.options)),
      many(oneOf.fields.map(renderField(_, isOneOf = true)))
    )

  private def renderMessageElement(element: MessageElement): Text =
    element match {
      case MessageElement.FieldElement(field)           => renderField(field)
      case MessageElement.OneOfElement(oneOf)           => renderOneOf(oneOf)
      case MessageElement.NestedMessageElement(message) => many(renderMessage(message), emptyLine)
      case MessageElement.NestedEnumElement(enumDef)    => many(renderEnum(enumDef), emptyLine)
    }

  private def renderReserved(reserved: List[Reserved]): Text = {
    val numeric = reserved.collect { case r @ (_: Reserved.Number | _: Reserved.Range) => renderReservedValue(r) }
    val names   = reserved.collect { case r: Reserved.Name => renderReservedValue(r) }

    many(
      maybe(
        if (numeric.nonEmpty)
          Some(many(line(numeric.mkString("reserved ", ", ", ";")), emptyLine))
        else None
      ),
      maybe(
        if (names.nonEmpty) Some(many(line(names.mkString("reserved ", ", ", ";")), emptyLine))
        else None
      )
    )
  }

  private def renderField(field: Field, isOneOf: Boolean = false): Text =
    if (field == ProtoIR.excludedField) many()
    else {
      val ty       = renderType(field.ty)
      val opts     = renderInlineOptions(field.options)
      val optional = field.ty match {
        case _: Type.PrimitiveType | _: Type.EnumRefType | _: Type.RefType =>
          if (field.optional && !isOneOf) "optional " else ""
        case _: Type.ListType | _: Type.MapType                            =>
          ""
      }

      lineWithComment(field.comment, s"$optional$ty ${field.name} = ${field.number}$opts;")
    }

  private def renderService(service: Service): Text =
    block(
      service.comment,
      s"service ${service.name}",
      many(renderStatementOptions(service.options)),
      if (service.options.nonEmpty && service.rpcs.nonEmpty) emptyLine else many(),
      many(service.rpcs.map(renderRpc))
    )

  private def renderRpc(rpc: Rpc): Text = {
    val requestType  = if (rpc.streamingRequest) s"stream ${rpc.request.fqn.render}" else rpc.request.fqn.render
    val responseType = if (rpc.streamingResponse) s"stream ${rpc.response.fqn.render}" else rpc.response.fqn.render
    block(rpc.comment, s"rpc ${rpc.name} ($requestType) returns ($responseType)", many(renderStatementOptions(rpc.options)))
  }

  private[proteus] def renderReservedValue(r: Reserved): String = r match {
    case Reserved.Number(n)   => n.toString
    case Reserved.Name(name)  => s""""$name""""
    case Reserved.Range(s, e) => s"$s to $e"
  }

  private[proteus] def renderType(ty: Type): String = {
    import Type._
    ty match {
      case Double                      => "double"
      case Float                       => "float"
      case Int32                       => "int32"
      case Int64                       => "int64"
      case Uint32                      => "uint32"
      case Uint64                      => "uint64"
      case Sint32                      => "sint32"
      case Sint64                      => "sint64"
      case Fixed32                     => "fixed32"
      case Fixed64                     => "fixed64"
      case Sfixed32                    => "sfixed32"
      case Sfixed64                    => "sfixed64"
      case Bool                        => "bool"
      case String                      => "string"
      case Bytes                       => "bytes"
      case MapType(keyType, valueType) =>
        s"map<${renderType(keyType)}, ${renderType(valueType)}>"
      case ListType(valueType)         => s"repeated ${renderType(valueType)}"
      case r: RefType                  => r.name
      case r: EnumRefType              => r.name
    }
  }

  private def statement(string: String): Text =
    line(s"$string;")
}
