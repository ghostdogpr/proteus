addSbtPlugin("com.github.sbt" % "sbt-jmh"             % "0.4.9")
addSbtPlugin("org.scalameta"  % "sbt-scalafmt"        % "2.6.2")
addSbtPlugin("org.scala-js"   % "sbt-scalajs"         % "1.23.0")
addSbtPlugin("com.thesamet"   % "sbt-protoc"          % "1.1.0-RC3")
addSbtPlugin("com.github.sbt" % "sbt-ci-release"      % "1.12.1")
addSbtPlugin("com.github.sbt" % "sbt-native-packager" % "1.13.0")
addSbtPlugin("org.scalameta"  % "sbt-native-image"    % "0.7.0")
addSbtPlugin("com.typesafe"   % "sbt-mima-plugin"     % "1.2.1")

libraryDependencies += "com.thesamet.scalapb" %% "compilerplugin" % "0.11.21"

// sbt-protoc 1.1.0-RC3 uses protoc-bridge 0.10.0 while ScalaPB 0.11.21 was built against 0.9.10.
// sbt-protoc tests this pairing, so the eviction is accepted until ScalaPB moves to protoc-bridge 0.10.
libraryDependencySchemes += "com.thesamet.scalapb" %% "protoc-bridge" % VersionScheme.Always
