// The library's JVM measures (src/main) and their specs (src/test), built on their own for the library's CI. A consumer does not
// run this build: it compiles these source trees inside one of its own modules (for example a `quality` module), so the versions
// below are the ones the measures were written against, not a pin a consumer must match.
name := "ratchets-jvm"
organization := "io.github.pawelkrupinski"
version := "0.7.1"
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

// The measures are compiled by consumers under their own strict flags: a warning here is a consumer's broken build. The main
// sources are held to the strictest consumer's set (core's sbt-tpolecat flags, read from its CI log 2026-12-20: a
// non-exhaustive match on scalameta's Parsed failed its compile only there); the specs keep the defaults.
val consumerStrictness = Seq(
  "-deprecation", "-feature", "-unchecked", "-Ycheck-all-patmat", "-Wunused:explicits", "-Wunused:imports", "-Wunused:locals",
  "-Wunused:params", "-Wunused:patvars", "-Wunused:privates", "-Wconf:msg=unused implicit parameter:s", "-Werror")
Compile / scalacOptions ++= consumerStrictness
Test / scalacOptions ~= (_.filterNot(consumerStrictness.contains))
