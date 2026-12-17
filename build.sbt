val scala3Version = "3.9.0"
val scalaVersions = Seq(scala3Version)

val grpcVersion                 = "1.86.0"
val scalaProtobufRuntimeVersion = "0.9.1"
val zioBlocksSchemaVersion      = "0.0.58"
val zioVersion                  = "2.1.28"
val fs2Version                  = "3.16.0"
val catsEffectVersion           = "3.7.1"
val oxVersion                   = "1.1.2"
val kyoVersion                  = "1.0.0-RC7"
val chimneyVersion              = "2.1.2"
val circeVersion                = "0.14.17"
val zioSchemaVersion            = "1.9.2"
val upickleVersion              = "4.4.3"
val borerVersion                = "1.19.0"
val fastparseVersion            = "3.1.1"
val mainargsVersion             = "0.7.8"

inThisBuild(
  List(
    scalaVersion := scala3Version,
    organization := "com.github.ghostdogpr",
    homepage     := Some(uri("https://ghostdogpr.github.io/proteus/")),
    licenses     := List(License.Apache2),
    scmInfo      := Some(ScmInfo(uri("https://github.com/ghostdogpr/proteus/"), "scm:git:git@github.com:ghostdogpr/proteus.git")),
    developers   := List(Developer("ghostdogpr", "Pierre Ricadat", "ghostdogpr@gmail.com", uri("https://github.com/ghostdogpr"))),
    resolvers += Resolver.sonatypeCentralSnapshots
  )
)

addCommandAlias("fmt", "all scalafmtSbt scalafmt Test/scalafmt")
addCommandAlias("check", "all scalafmtSbtCheck scalafmtCheck Test/scalafmtCheck")
addCommandAlias(
  "mima",
  "all core/mimaReportBinaryIssues tools/mimaReportBinaryIssues json/mimaReportBinaryIssues grpc/mimaReportBinaryIssues " +
    "zioGrpc/mimaReportBinaryIssues fs2Grpc/mimaReportBinaryIssues oxGrpc/mimaReportBinaryIssues kyoGrpc/mimaReportBinaryIssues"
)

lazy val root = project
  .in(file("."))
  .settings(name := "proteus", publish / skip := true)
  .aggregate(core.projectRefs ++ tools.projectRefs ++ json.projectRefs *)
  .aggregate(diff, grpc, zioGrpc, fs2Grpc, oxGrpc, kyoGrpc, benchmarks, examples)

lazy val core = (projectMatrix in file("core"))
  .settings(name := "proteus-core")
  .settings(commonSettings)
  .settings(
    libraryDependencies ++=
      Seq(
        "dev.zio" %% "zio-blocks-schema" % zioBlocksSchemaVersion,
        "dev.zio" %% "zio-test"          % zioVersion % Test,
        "dev.zio" %% "zio-test-sbt"      % zioVersion % Test
      )
  )
  .jvmPlatform(scalaVersions, Seq(libraryDependencies += "io.grpc" % "grpc-protobuf" % grpcVersion) ++ mimaSettings)
  .jsPlatform(
    scalaVersions,
    Seq(
      dependencyOverrides += "org.scala-lang"       %% "scala3-library"         % scalaVersion.value,
      libraryDependencies += "com.thesamet.scalapb" %% "protobuf-runtime-scala" % scalaProtobufRuntimeVersion,
      Test / fork                                   := false
    )
  )

lazy val tools = (projectMatrix in file("tools"))
  .settings(name := "proteus-tools")
  .settings(commonSettings)
  .settings(
    libraryDependencies ++=
      Seq(
        "com.lihaoyi" %% "fastparse"    % fastparseVersion,
        "dev.zio"     %% "zio-test"     % zioVersion % Test,
        "dev.zio"     %% "zio-test-sbt" % zioVersion % Test
      )
  )
  .dependsOn(core % "compile->compile;test->test")
  .jvmPlatform(scalaVersions, mimaSettings)
  .jsPlatform(scalaVersions, Seq(Test / fork := false))

lazy val coreJVM  = core.jvm(scala3Version)
lazy val toolsJVM = tools.jvm(scala3Version)

lazy val diff = project
  .in(file("diff"))
  .settings(name := "proteus-diff")
  .settings(commonSettings)
  .settings(publish / skip := true)
  .settings(
    libraryDependencies ++= Seq(
      "com.lihaoyi" %% "mainargs"     % mainargsVersion,
      "dev.zio"     %% "zio-test"     % zioVersion % Test,
      "dev.zio"     %% "zio-test-sbt" % zioVersion % Test
    )
  )
  .enablePlugins(JavaAppPackaging, NativeImagePlugin)
  .settings(
    Compile / mainClass  := Some("proteus.diff.Main"),
    Test / exportJars    := false,
    executableScriptName := "proteus-diff",
    nativeImageVersion   := "25.0.1",
    nativeImageJvm       := "graalvm-community",
    nativeImageJvmIndex  := "cs",
    // In CI, GRAALVM_HOME is set by graalvm/setup-graalvm and points to an arch-correct install.
    // Prefer it to avoid Coursier cross-arch cache issues (notably on macos-15-intel).
    nativeImageGraalHome := sys.env.get("GRAALVM_HOME").map(java.nio.file.Paths.get(_)).getOrElse(nativeImageGraalHome.value),
    Global / excludeLintKeys ++= Set(nativeImageVersion, nativeImageJvm, nativeImageJvmIndex),
    nativeImageOptions ++= Seq(
      "--no-fallback",
      "--initialize-at-build-time",
      "--gc=epsilon",
      "-O2"
    ),
    Compile / resourceGenerators += Def.task {
      val file = (Compile / resourceManaged).value / "proteus-version.txt"
      IO.write(file, version.value)
      Seq(file)
    }
  )
  .dependsOn(toolsJVM)

lazy val grpc = project
  .in(file("grpc"))
  .settings(name := "proteus-grpc")
  .settings(commonSettings)
  .settings(mimaSettings)
  .settings(
    libraryDependencies ++=
      Seq(
        "io.grpc" % "grpc-stub"     % grpcVersion,
        "io.grpc" % "grpc-netty"    % grpcVersion % Test,
        "io.grpc" % "grpc-services" % grpcVersion % Test
      )
  )
  .dependsOn(coreJVM % "compile->compile;test->test")

lazy val zioGrpc = project
  .in(file("grpc-zio"))
  .settings(name := "proteus-grpc-zio")
  .settings(commonSettings)
  .settings(mimaSettings)
  .settings(
    libraryDependencies ++= Seq(
      "dev.zio" %% "zio-streams" % zioVersion
    )
  )
  .dependsOn(grpc % "compile->compile;test->test")

lazy val fs2Grpc = project
  .in(file("grpc-fs2"))
  .settings(name := "proteus-grpc-fs2")
  .settings(commonSettings)
  .settings(mimaSettings)
  .settings(
    libraryDependencies ++= Seq(
      "co.fs2"        %% "fs2-core"    % fs2Version,
      "org.typelevel" %% "cats-effect" % catsEffectVersion
    )
  )
  .dependsOn(grpc % "compile->compile;test->test")

lazy val oxGrpc = project
  .in(file("grpc-ox"))
  .settings(name := "proteus-grpc-ox")
  .settings(commonSettings)
  .settings(mimaSettings)
  .settings(
    libraryDependencies ++=
      Seq(
        "com.softwaremill.ox" %% "core" % oxVersion
      )
  )
  .dependsOn(grpc % "compile->compile;test->test")

lazy val kyoGrpc = project
  .in(file("grpc-kyo"))
  .settings(name := "proteus-grpc-kyo")
  .settings(commonSettings)
  .settings(mimaSettings)
  .settings(
    libraryDependencies ++= Seq(
      "io.getkyo" %% "kyo-core" % kyoVersion
    )
  )
  .dependsOn(grpc % "compile->compile;test->test")

lazy val json = (projectMatrix in file("json"))
  .settings(name := "proteus-json")
  .settings(commonSettings)
  .settings(libraryDependencies ++= Seq("io.circe" %% "circe-core" % circeVersion))
  .dependsOn(core % "compile->compile;test->test")
  .jvmPlatform(scalaVersions, mimaSettings)
  .jsPlatform(scalaVersions, Seq(Test / fork := false))

lazy val benchmarks = project
  .in(file("benchmarks"))
  .settings(commonSettings)
  .settings(publish / skip := true)
  .settings(
    // chimney-protobufs is built against an older scalapb-runtime. Remove once it depends on 1.0.0.
    libraryDependencySchemes += "com.thesamet.scalapb" %% "scalapb-runtime" % "always",
    libraryDependencies ++= Seq(
      "com.thesamet.scalapb" %% "scalapb-runtime"     % scalapb.compiler.Version.scalapbVersion % "protobuf",
      "io.scalaland"         %% "chimney-protobufs"   % chimneyVersion,
      "dev.zio"              %% "zio-schema-protobuf" % zioSchemaVersion,
      "com.lihaoyi"          %% "upickle"             % upickleVersion,
      "io.bullet"            %% "borer-derivation"    % borerVersion,
      "io.getkyo"            %% "kyo-schema-protobuf" % kyoVersion
    ),
    Compile / PB.targets                               := Seq(
      scalapb.gen(scala3Sources = true) -> (Compile / sourceManaged).value / "scalapb"
    ),
    scalacOptions ++= Seq(
      "-Wconf:msg=(discarded non-Unit):silent",
      "-Wconf:msg=Implicit parameters should be provided with a `using` clause:s"
    )
  )
  .dependsOn(coreJVM)
  .enablePlugins(JmhPlugin)

lazy val generateProtos = taskKey[Unit]("Generate proto files")

lazy val examples = project
  .in(file("examples"))
  .settings(name := "proteus-examples")
  .settings(commonSettings)
  .settings(publish / skip := true)
  .settings(
    // chimney-protobufs is built against an older scalapb-runtime. Remove once it depends on 1.0.0.
    libraryDependencySchemes += "com.thesamet.scalapb" %% "scalapb-runtime" % "always",
    libraryDependencies ++=
      Seq(
        "io.grpc"               % "grpc-netty"        % grpcVersion,
        "io.grpc"               % "grpc-services"     % grpcVersion,
        "com.thesamet.scalapb" %% "scalapb-runtime"   % scalapb.compiler.Version.scalapbVersion % "protobuf",
        "io.scalaland"         %% "chimney-protobufs" % chimneyVersion
      ),
    Compile / PB.targets                               := Seq(
      scalapb.gen(scala3Sources = true) -> (Compile / sourceManaged).value / "scalapb"
    ),
    scalacOptions ++= Seq("-Wconf:msg=(discarded non-Unit):silent"),
    generateProtos                                     := Def.uncached((Compile / runMain).toTask(" proteus.examples.greeter.ProtoGen").value)
  )
  .dependsOn(zioGrpc, fs2Grpc, oxGrpc, kyoGrpc)

lazy val commonSettings = Def.settings(
  scalacOptions ++= Seq(
    "-deprecation",
    "-Werror",
    "-no-indent",
    "-Wunused:imports,params,privates,implicits,explicits",
    "-Wvalue-discard",
    "-Xkind-projector"
  ),
  // Scala.js output does not run on a JVM, so the JDK release target only applies to JVM builds.
  scalacOptions ++= (if (platform.value == Platform.jvm) Seq("-release", "17") else Nil),
  Test / fork := true
)

// The JS rows share the same sources, so checking the JVM artifacts is enough.
lazy val mimaSettings = Def.settings(
  mimaPreviousArtifacts := previousStableVersion.value.map(organization.value %% moduleName.value % _).toSet
)
