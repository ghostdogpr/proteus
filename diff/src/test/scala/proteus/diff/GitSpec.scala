package proteus.diff

import java.nio.file.{Files, Path}

import zio.test.*

import proteus.diff.TestFiles.*

object GitSpec extends ZIOSpecDefault {

  private def run(dir: Path, cmd: String*): Int = {
    val p = new ProcessBuilder(cmd*).directory(dir.toFile).redirectErrorStream(true).start()
    p.getInputStream.readAllBytes(): Unit
    p.waitFor()
  }

  private def commit(dir: Path, message: String): Unit = {
    run(dir, "git", "add", "-A"): Unit
    run(dir, "git", "commit", "-q", "-m", message): Unit
  }

  private def withRepo[A](f: Path => A): A = withTempDir { dir =>
    run(dir, "git", "init", "-q"): Unit
    run(dir, "git", "config", "user.email", "test@example.com"): Unit
    run(dir, "git", "config", "user.name", "Test"): Unit
    run(dir, "git", "config", "commit.gpgsign", "false"): Unit
    run(dir, "git", "config", "maintenance.auto", "false"): Unit
    f(dir)
  }

  def spec =
    suite("GitSpec")(
      test("resolvePair reads a ref from the directory on the other side") {
        val keys = withRepo { dir =>
          writeFile(dir.resolve("proto/a.proto"), """syntax = "proto3"; message Foo {}"""): Unit
          commit(dir, "init")
          ProtoFiles.resolvePair("HEAD", dir.resolve("proto").toString).map((o, n) => (o.asFiles.keySet, n.asFiles.keySet))
        }
        assertTrue(keys == Right((Set("a.proto"), Set("a.proto"))))
      },
      test("extractProtos extracts the tree at a ref") {
        val result = withRepo { dir =>
          writeFile(dir.resolve("a.proto"), """syntax = "proto3"; message Foo {}"""): Unit
          writeFile(dir.resolve("sub/b.proto"), """syntax = "proto3"; message Bar {}"""): Unit
          commit(dir, "initial")
          Git.extractProtos("HEAD", Some(dir))
        }
        assertTrue(
          result.exists(p => Files.exists(p.resolve("a.proto"))),
          result.exists(p => Files.exists(p.resolve("sub/b.proto")))
        )
      },
      test("extractProtos returns error for missing ref") {
        val isLeft = withRepo { dir =>
          writeFile(dir.resolve("a.proto"), """syntax = "proto3"; message Foo {}"""): Unit
          commit(dir, "initial")
          Git.extractProtos("definitely-not-a-ref-12345", Some(dir)).isLeft
        }
        assertTrue(isLeft)
      },
      test("extractProtos rejects a ref that looks like a git option") {
        val (fileWritten, isLeft) = withRepo { dir =>
          writeFile(dir.resolve("a.proto"), """syntax = "proto3"; message Foo {}"""): Unit
          commit(dir, "initial")
          val evil   = dir.resolve("evil.tar")
          val result = Git.extractProtos(s"--output=${evil.toString}", Some(dir))
          (Files.exists(evil), result.isLeft)
        }
        assertTrue(isLeft, !fileWritten)
      }
    )
}
