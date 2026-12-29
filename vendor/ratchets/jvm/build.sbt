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

// TEST SUPPORT (jvm/test-support/scala, README "Test support"): sources a consumer adds to its own test sources, compiled here as test sources so
// their specs run; not on the measures' surface (api-snapshot.txt) and not measured by measureSelf.
Test / unmanagedSourceDirectories += baseDirectory.value / "test-support" / "scala"
Test / fork := true
// THE SPECS RUN FROM A DIRECTORY THAT HOLDS NO SOURCE: a consumer runs them from its own module, never from jvm/, so a spec that reads a
// path relative to the working directory (v0.35.1's CouplingLimitsSpec read src/main/scala/... and failed core's unit job) goes red
// here first. A spec finds library files with ratchets.LibraryTree, which searches upward from wherever it runs.
Test / baseDirectory := { val directory = (ThisProject / baseDirectory).value / "target" / "consumer-cwd"; IO.createDirectory(directory); directory }

// The measures are compiled by consumers under their own strict flags: a warning here is a consumer's broken build. The main
// sources are held to the strictest consumer's set (core's sbt-tpolecat flags, read from its CI log 2026-12-20: a
// non-exhaustive match on scalameta's Parsed failed its compile only there). The specs and their fixtures too: a consumer
// compiles them as well (2026-12-25: an unused parameter in a v0.55.0 fixture failed core's quality Test compile).
val consumerStrictness = Seq(
  "-deprecation", "-feature", "-unchecked", "-Ycheck-all-patmat", "-Wunused:explicits", "-Wunused:imports", "-Wunused:locals",
  "-Wunused:params", "-Wunused:patvars", "-Wunused:privates", "-Wconf:msg=unused implicit parameter:s", "-Werror")
// A discarded value is a consumer's -Werror failure too (8 warnings measured in a consumer build 2026-12-27): a value that matters is used,
// a deliberate discard is `val _ = expr`.
val discardWarnings = Seq("-Wvalue-discard", "-Wnonunit-statement")
// A union type inferred for a type argument is a consumer's lint finding and, once it holds the flag as an error, its failed compile (2026-12-27):
// the intended type is written down. A shadowed name is read as the outer one by the next reader.
val inferenceWarnings = Seq("-Winfer-union", "-Wshadow:all")
Compile / scalacOptions ++= consumerStrictness ++ discardWarnings ++ inferenceWarnings
// the specs assert and delete without using the result (scalatest assertions, Files.deleteIfExists): only the main sources carry these two
Test / scalacOptions --= discardWarnings
// The sources and the specs compile under -language:strictEquality, as a consumer that holds its own modules to it compiles them: a type the
// measures compare derives CanEqual; a spec compares empty collections typed and gives the JDK types it compares a local CanEqual.
Compile / scalacOptions += "-language:strictEquality"

// THE LIBRARY HOLDS ITSELF TO ITS OWN JVM MEASURES (bin/ratchets, ci.yaml job `ratchets`): `sbt measureSelf` runs the quality and
// coupling measures a consumer runs (QualityReport, EffectSites, CouplingReport) over this build's own production code and writes
// their rows under <repository>/target/self/, which `python3 -m ratchets.jvm_gate` judges against quality/baselines/jvm-*.tsv. The
// repository root is the measures' root (the library's tree is its one module, `jvm`), the export is the build root's `target/ratchets`.
val measureSelf = taskKey[Unit]("write the library's own quality and coupling rows to <repository>/target/self/")
// the export records each source relative to the build root: the repository root, so a path reads jvm/src/main/scala/..., as the measures expect
ThisBuild / baseDirectory := file("..").getCanonicalFile
val selfRoot = settingKey[File]("the repository root, the root the measures read")
selfRoot := baseDirectory.value.getParentFile
// The library's public Scala surface (ratchets.ApiSurface), which `python3 -m ratchets.api_guard` compares with api-snapshot.txt: it reads
// target/self/api-surface.txt and recomputes the fingerprint of the sources the file opens with, so bin/test and measureSelf both write it.
val apiSurface = taskKey[Unit]("write the library's public Scala surface to <repository>/target/self/api-surface.txt")
apiSurface := Def.taskDyn {
  val root = selfRoot.value
  val args = Seq("--root", (root / "jvm" / "src" / "main" / "scala").getAbsolutePath, "--out", (root / "target" / "self" / "api-surface.txt").getAbsolutePath)
  IO.createDirectory(root / "target" / "self")
  (Compile / runMain).toTask(args.mkString(" ratchets.ApiSurface ", " ", ""))
}.value
measureSelf := Def.taskDyn {
  val root = selfRoot.value
  val out = root / "target" / "self"
  val exports = root / "target" / "ratchets"
  val id = thisProject.value.id
  val rules = root / "quality" / "baselines"
  val classes = (Compile / classDirectory).value
  val converter = fileConverter.value
  val classpath = (Test / dependencyClasspath).value.map(entry => converter.toPath(entry.data).toString).mkString(java.io.File.pathSeparator)
  ratchetsExport.value
  // main classes only for the list-append rule: the tests hold that rule's own positive fixtures (ListAppendShapes), which would be rows
  IO.createDirectory(out)
  IO.writeLines(exports / "coupling-modules.tsv", Seq(s"$id\t"), IO.utf8)
  IO.writeLines(out / "tasty-inputs.tsv", Seq(s"$id\t${classes.getAbsolutePath}\t$classpath"), IO.utf8)
  def words(files: Seq[(String, File)]) = files.flatMap { case (name, file) => Seq(name, file.getAbsolutePath) }
  def paths(files: File*) = files.map(_.getAbsolutePath)
  def run(main: String, args: Seq[String]) = (Compile / runMain).toTask(args.mkString(s" $main ", " ", ""))
  val shared = words(Seq("--root" -> root, "--exports" -> exports, "--measure-rules" -> (rules / "measure-rules.tsv")))
  val effects = run("ratchets.bytecode.EffectSites",
    shared ++ words(Seq("--effect-rules" -> (rules / "effect-rules.tsv"))) ++ paths(out / "sites.tsv", out / "touches.tsv"))
  val coupling = run("ratchets.bytecode.CouplingReport",
    shared ++ words(Seq("--layers" -> (rules / "coupling-layers.tsv"), "--exemptions" -> (rules / "coupling-exemptions.tsv"))) ++
      paths(out / "coupling-rows.tsv", out / "coupling-report.md", out / "coupling-edges.tsv", out / "coupling-fanouts.tsv"))
  val quality = run("ratchets.quality.QualityReport", words(Seq("--root" -> root, "--rows" -> (out / "quality-rows.tsv"),
    "--tasty-inputs" -> (out / "tasty-inputs.tsv"), "--effects" -> (out / "sites.tsv"), "--touches" -> (out / "touches.tsv"),
    "--report" -> (out / "quality-report.md"))))
  // the Scala concept units (python3 -m ratchets.concept_gate reads them: the registry's concept-scala-units)
  val concepts = run("ratchets.quality.ConceptUnits", words(Seq("--root" -> root, "--out" -> (out / "concept-units.json"))))
  Def.sequential(effects, coupling, quality, concepts, apiSurface)  // in order: the quality rows read the effect sites the first writes
}.value
