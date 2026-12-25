package proteus.diff

import mainargs.{arg, main, ParserForMethods, TokensReader}

import proteus.{Change, CompatMode, ProtoDiff, Severity, SeverityOverrides}

enum OutputFormat { case Text, Json, Markdown }

object Main {

  @main
  def run(
    @arg(positional = true, doc = "old proto file or directory") old: String,
    @arg(positional = true, doc = "new proto file or directory") `new`: String,
    @arg(short = 'm', doc = "compat mode: wire | source | strictest (default: strictest)")
    mode: CompatMode = CompatMode.Strictest,
    @arg(short = 's', doc = "minimum severity: error | warning | info (default: warning)")
    severity: Severity = Severity.Warning,
    @arg(short = 'o', doc = "severity override: mode.ChangeType=severity (e.g. wire.FieldRemoved=info)")
    `override`: List[String] = Nil,
    @arg(short = 'f', doc = "output format: text | json | markdown (default: text)")
    format: OutputFormat = OutputFormat.Text,
    @arg(doc = "exit 1 if any change at this severity or above: error | warning | info (default: error)")
    failOn: Severity = Severity.Error,
    @arg(doc = "color output: auto | always | never (default: auto)")
    color: String = "auto"
  ): Unit = {
    val useColor = color match {
      case "always" => true
      case "never"  => false
      case _        => System.console() != null
    }

    val overrides = SeverityOverrides.parse(`override`).fold(fail, identity)

    val (oldSrc, newSrc)       = ProtoFiles.resolvePair(old, `new`).fold(fail, identity)
    val (changes, byFile)      = compare(oldSrc, newSrc)
    val (filtered, shouldFail) = evaluate(changes, mode, overrides, severity, failOn)

    val output = format match {
      case OutputFormat.Json     => Report.formatJson(filtered, mode, overrides)
      case OutputFormat.Markdown => Report.formatMarkdown(filtered, mode, byFile, overrides)
      case OutputFormat.Text     => Report.format(filtered, mode, byFile, overrides, useColor)
    }
    print(output)
    sys.exit(if (shouldFail) 1 else 0)
  }

  private[diff] def compare(old: Resolved, `new`: Resolved): (List[Change], Boolean) =
    (old, `new`) match {
      case (Resolved.Single(_, o), Resolved.Single(_, n)) => (ProtoDiff.diff(o, n), false)
      case _                                              => (ProtoDiff.diffFiles(old.asFiles, `new`.asFiles), true)
    }

  private[diff] def evaluate(
    changes: List[Change],
    mode: CompatMode,
    overrides: SeverityOverrides,
    display: Severity,
    failOn: Severity
  ): (List[Change], Boolean) = {
    val filtered   = changes.filter(c => ProtoDiff.severity(c, mode, overrides).level >= display.level)
    val shouldFail = changes.exists(c => ProtoDiff.severity(c, mode, overrides).level >= failOn.level)
    (filtered, shouldFail)
  }

  private def fail(message: String): Nothing = {
    System.err.println(message)
    sys.exit(2)
  }

  private val helpText: String =
    """Usage: proteus-diff [options] <old> <new>
      |
      |Arguments:
      |  old                        old proto file or directory
      |  new                        new proto file or directory
      |
      |Options:
      |  -m, --mode <mode>          compat mode: wire | source | strictest (default: strictest)
      |  -s, --severity <severity>  minimum severity to display: error | warning | info (default: warning)
      |  -f, --format <format>      output format: text | json | markdown (default: text)
      |  --fail-on <severity>       exit 1 at this severity or above: error | warning | info (default: error)
      |  -o, --override <override>  severity override: mode.ChangeType=severity (repeatable)
      |  --color <mode>             color output: auto | always | never (default: auto)
      |  -v, --version              print version and exit
      |  -h, --help                 print this help""".stripMargin

  private val buildVersion: String =
    Option(getClass.getResourceAsStream("/proteus-version.txt"))
      .map(is => scala.util.Using.resource(is)(s => new String(s.readAllBytes()).trim))
      .getOrElse("dev")

  private def reader[A](name: String, values: Array[A]): TokensReader.Simple[A] = new TokensReader.Simple[A] {
    def shortName: String                          = name
    def read(strs: Seq[String]): Either[String, A] =
      values
        .find(_.toString.equalsIgnoreCase(strs.last))
        .toRight(s"unknown $name '${strs.last.toLowerCase}' (expected: ${values.map(_.toString.toLowerCase).mkString(" | ")})")
  }

  given TokensReader.Simple[CompatMode]   = reader("mode", CompatMode.values)
  given TokensReader.Simple[Severity]     = reader("severity", Severity.values)
  given TokensReader.Simple[OutputFormat] = reader("format", OutputFormat.values)

  def main(args: Array[String]): Unit =
    if (args.contains("-v") || args.contains("--version")) {
      println(s"proteus-diff $buildVersion")
      sys.exit(0)
    } else if (args.contains("-h") || args.contains("--help") || args.isEmpty) {
      println(helpText)
      sys.exit(0)
    } else ParserForMethods(this).runEither(args.toIndexedSeq).fold(fail, identity): Unit
}
