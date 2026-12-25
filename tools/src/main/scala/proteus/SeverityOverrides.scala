package proteus

import scala.compiletime.constValueTuple
import scala.deriving.Mirror

case class SeverityOverrides(wire: Map[String, Severity] = Map.empty, source: Map[String, Severity] = Map.empty)

object SeverityOverrides {

  val empty: SeverityOverrides = SeverityOverrides()

  private val changeMirror                  = summon[Mirror.SumOf[Change]]
  private val validChangeTypes: Set[String] = constValueTuple[changeMirror.MirroredElemLabels].toList.toSet

  def parse(entries: Seq[String]): Either[String, SeverityOverrides] =
    entries.foldLeft[Either[String, SeverityOverrides]](Right(empty))((acc, entry) => acc.flatMap(parseEntry(_, entry)))

  private def parseEntry(acc: SeverityOverrides, entry: String): Either[String, SeverityOverrides] =
    entry.split("=", 2) match {
      case Array(lhs, rhs) =>
        for {
          sev    <- parseSeverity(rhs.trim).toRight(s"invalid severity '${rhs.trim}' in '$entry' (expected: error, warning, info)")
          result <- lhs.trim.split("\\.", 2) match {
                      case Array("wire", ct)   => validChangeType(ct, entry).map(ct => acc.copy(wire = acc.wire + (ct -> sev)))
                      case Array("source", ct) => validChangeType(ct, entry).map(ct => acc.copy(source = acc.source + (ct -> sev)))
                      case _                   => Left(s"invalid override '$entry' (expected: mode.ChangeType=severity, mode is wire or source)")
                    }
        } yield result
      case _               =>
        Left(s"invalid override '$entry' (expected: mode.ChangeType=severity)")
    }

  private def validChangeType(changeType: String, entry: String): Either[String, String] =
    Either.cond(validChangeTypes.contains(changeType), changeType, s"unknown change type '$changeType' in '$entry'")

  private def parseSeverity(s: String): Option[Severity] =
    Severity.values.find(_.toString.equalsIgnoreCase(s))
}
