// The library's JVM measures (src/main) and their specs (src/test), built on their own for the library's CI. A consumer does not
// run this build: it compiles these source trees inside one of its own modules (core: its `quality` module), so the versions
// below are the ones the measures were written against, not a pin a consumer must match.
name := "ratchets-jvm"
organization := "io.github.pawelkrupinski"
version := "0.3.0"
scalaVersion := "3.10.1"

val scalametaVersion = "4.17.4"
val pmdVersion = "7.30.0"
val scalatestVersion = "3.2.20"
val scalaLoggingVersion = "3.9.6"
val circeVersion = "0.14.17"

libraryDependencies ++= Seq(
  ("org.scalameta"     %% "parsers"        % scalametaVersion).cross(CrossVersion.for3Use2_13),
  "net.sourceforge.pmd" % "pmd-scala_2.13" % pmdVersion,
  // the list-append rule reads the compiled code typed by the compiler that built it (ListAppends.scala)
  "org.scala-lang" %% "scala3-tasty-inspector" % scalaVersion.value,
  "org.scalatest"  %% "scalatest"              % scalatestVersion % Test,
  // the libraries the test fixtures (classes whose class files the measures read) use
  "com.typesafe.scala-logging" %% "scala-logging" % scalaLoggingVersion % Test,
  "io.circe"                   %% "circe-core"    % circeVersion        % Test,
  "io.circe"                   %% "circe-generic" % circeVersion        % Test
)

Test / fork := true
