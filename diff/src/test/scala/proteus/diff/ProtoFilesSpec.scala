package proteus.diff

import zio.test.*

import proteus.diff.TestFiles.*

object ProtoFilesSpec extends ZIOSpecDefault {

  def spec = suite("ProtoFilesSpec")(
    suite("loadFile")(
      test("loads and parses a valid proto file") {
        withTempDir { dir =>
          val file   = writeFile(dir.resolve("foo.proto"), """syntax = "proto3"; message Foo { string name = 1; }""")
          val result = ProtoFiles.loadFile(file)
          assertTrue(result.exists(_.statements.nonEmpty))
        }
      },
      test("returns Left with parse error containing the file path") {
        withTempDir { dir =>
          val file   = writeFile(dir.resolve("bad.proto"), "this is not a proto file")
          val result = ProtoFiles.loadFile(file)
          assertTrue(
            result.isLeft,
            result.left.exists(_.contains("bad.proto"))
          )
        }
      }
    ),
    suite("loadDirectory")(
      test("recursively loads all .proto files keyed by relative path") {
        withTempDir { dir =>
          writeFile(dir.resolve("a.proto"), """syntax = "proto3"; message A {}""")
          writeFile(dir.resolve("sub/b.proto"), """syntax = "proto3"; message B {}""")
          val result = ProtoFiles.loadDirectory(dir)
          assertTrue(
            result.exists(_.keySet == Set("a.proto", "sub/b.proto"))
          )
        }
      },
      test("ignores non-proto files") {
        withTempDir { dir =>
          writeFile(dir.resolve("a.proto"), """syntax = "proto3"; message A {}""")
          writeFile(dir.resolve("README.md"), "not a proto file")
          val result = ProtoFiles.loadDirectory(dir)
          assertTrue(result.exists(_.keySet == Set("a.proto")))
        }
      },
      test("aggregates parse errors per file") {
        withTempDir { dir =>
          writeFile(dir.resolve("a.proto"), "garbage one")
          writeFile(dir.resolve("b.proto"), "garbage two")
          val result = ProtoFiles.loadDirectory(dir)
          assertTrue(
            result.isLeft,
            result.left.exists(_.contains("a.proto")),
            result.left.exists(_.contains("b.proto"))
          )
        }
      },
      test("empty directory produces empty map") {
        withTempDir { dir =>
          val result = ProtoFiles.loadDirectory(dir)
          assertTrue(result == Right(Map.empty))
        }
      }
    )
  )
}
