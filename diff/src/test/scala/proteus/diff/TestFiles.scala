package proteus.diff

import java.nio.file.{Files, Path}

object TestFiles {

  def withTempDir[A](f: Path => A): A = {
    val dir = Files.createTempDirectory("proteus-diff-test")
    try f(dir)
    finally Git.deleteRecursively(dir)
  }

  def writeFile(path: Path, content: String): Path = {
    Option(path.getParent).foreach(p => Files.createDirectories(p): Unit)
    Files.writeString(path, content)
  }
}
