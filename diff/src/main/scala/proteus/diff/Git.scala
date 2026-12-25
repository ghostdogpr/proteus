package proteus.diff

import java.io.IOException
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

import scala.jdk.CollectionConverters.*

object Git {

  /**
    * Extracts the .proto files under `cwd` at the given ref into a temporary directory that is deleted on exit.
    * A `git archive | tar -x` pipeline is much faster than one `git show` per file.
    */
  def extractProtos(ref: String, cwd: Option[Path]): Either[String, Path] =
    if (ref.startsWith("-")) Left(s"invalid git ref: $ref")
    else {
      val tmp = Files.createTempDirectory("proteus-diff-git-")
      sys.addShutdownHook(deleteRecursively(tmp))

      val gitPb = new ProcessBuilder("git", "archive", "--format=tar", ref, "--", ":(glob)**/*.proto")
      cwd.foreach(p => gitPb.directory(p.toFile): Unit)
      val tarPb = new ProcessBuilder("tar", "-x", "-C", tmp.toString)

      try {
        val pipeline  = ProcessBuilder.startPipeline(java.util.List.of(gitPb, tarPb)).asScala.toList
        val exitCodes = pipeline.map(_.waitFor())
        if (exitCodes.forall(_ == 0)) Right(tmp)
        else {
          val gitErr = new String(pipeline.head.getErrorStream.readAllBytes(), StandardCharsets.UTF_8).trim
          Left(if (gitErr.nonEmpty) gitErr else s"git/tar pipeline failed with exit codes ${exitCodes.mkString(",")}")
        }
      } catch {
        case _: IOException => Left("git not found on PATH")
      }
    }

  private[diff] def deleteRecursively(root: Path): Unit =
    if (Files.exists(root))
      Files
        .walk(root)
        .sorted(java.util.Comparator.reverseOrder())
        .iterator()
        .asScala
        .foreach(p => Files.deleteIfExists(p): Unit)
}
