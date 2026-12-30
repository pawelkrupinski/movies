// COUPLING AND THE SCALA EFFECT SITES (the shared ratchets library's bytecode measures, vendor/ratchets/jvm, run in the `quality`
// module; scripts/coupling-report, scripts/quality-report): `couplingReport <rows out> [<markdown out> [<edges out> [<fanouts out>
// [<collaborators out> [<shapes out>]]]]]` writes the production code's coupling rows -- the shape of
// test/resources/coupling-baseline.tsv, which scripts/ci/coupling_ratchet.py compares them with -- and, given more paths, the human
// report, every class reference, every class's held fan-out (what a `Coupling: split of <X>` claim sums), every type's verdict,
// data or collaborator (only a collaborator counts in a fan-out), and what is behind every value of the data rules. The measures
// read every deployed module's Compile analysis as the library's `ratchetsExport` writes it (`ratchetsExports` below: the modules of
// `couplingModules`; testkit, itkit, repochecks and e2e are test code), the layering it must keep (test/resources/coupling-layers.tsv:
// every package's layer, an upward package edge a `layer-violation` row), the exemptions from the fan-out and distance limits
// (test/resources/coupling-exemptions.tsv) and the repository's names (quality/baselines/measure-rules.tsv).
lazy val couplingModules = Seq("geodata", "base", "http", "common", "identity", "scrapers", "worker", "web")
// each module's direct Compile dependencies (build.sbt's dependsOn: a mapping into `compile`)
lazy val couplingDeclared = Def.setting {
  def into(dep: ClasspathDep[ProjectRef]): Boolean =
    dep.configuration.forall(_.split(';').map(_.trim).exists(m => m == "compile" || m == "compile->compile" || m == "compile->default(compile)"))
  def declared(p: ResolvedProject): Set[String] = p.dependencies.filter(into).map(_.project.project).toSet
  Map(
    "geodata" -> declared((LocalProject("geodata") / thisProject).value),
    "base" -> declared((LocalProject("base") / thisProject).value),
    "http" -> declared((LocalProject("http") / thisProject).value),
    "common" -> declared((LocalProject("common") / thisProject).value),
    "identity" -> declared((LocalProject("identity") / thisProject).value),
    "scrapers" -> declared((LocalProject("scrapers") / thisProject).value),
    "worker" -> declared((LocalProject("worker") / thisProject).value),
    "web" -> declared((LocalProject("web") / thisProject).value))
}

// The production modules' exports (target/ratchets/<module>.tsv, written by the library's `ratchetsExport`) and the list of them
// with each one's declared dependencies (coupling-modules.tsv), the guard on the unit list itself: every deployed module is
// measured, and only those. What the coupling measures and `effectSites` read.
lazy val ratchetsExports = taskKey[Unit]("write the deployed modules' ratchetsExport files and coupling-modules.tsv")
ratchetsExports := {
  val exported = Seq(
    (LocalProject("geodata") / ratchetsExport).value, (LocalProject("base") / ratchetsExport).value,
    (LocalProject("http") / ratchetsExport).value, (LocalProject("common") / ratchetsExport).value,
    (LocalProject("identity") / ratchetsExport).value, (LocalProject("scrapers") / ratchetsExport).value,
    (LocalProject("worker") / ratchetsExport).value, (LocalProject("web") / ratchetsExport).value)
  val rows = couplingDeclared.value.toSeq.sortBy(_._1).map { case (module, deps) => s"$module\t${deps.toSeq.sorted.mkString(",")}" }
  if (exported.size != couplingModules.size || rows.size != couplingModules.size) sys.error(s"coupling: no export for ${couplingModules.mkString(", ")}")
  IO.writeLines((ThisBuild / baseDirectory).value / "target" / "ratchets" / "coupling-modules.tsv", rows, IO.utf8)
}

// A bytecode measure of the library: the exports first, then the main class forked in the repository root with `options` and the
// outputs the caller named.
def ratchetsMeasure(main: String, options: Seq[String], outputs: Seq[String]) = Def.taskDyn {
  ratchetsExports.value
  (LocalProject("quality") / Compile / runMain).toTask((s"ratchets.bytecode.$main" +: (options ++ outputs)).mkString(" ", " ", ""))
}
val couplingInputOptions = Seq(
  "--root", ".", "--exports", "target/ratchets", "--layers", "test/resources/coupling-layers.tsv",
  "--exemptions", "test/resources/coupling-exemptions.tsv", "--measure-rules", "quality/baselines/measure-rules.tsv")

lazy val couplingReport = inputKey[Unit](
  "the production code's coupling: couplingReport <rows out> [<markdown out> [<edges out> [<fanouts out> [<collaborators out> [<shapes out>]]]]]")
couplingReport := Def.inputTaskDyn {
  val args = Def.spaceDelimited("<rows out> [<markdown out> [<edges out> [<fanouts out> [<collaborators out> [<shapes out>]]]]]").parsed
  require(args.size >= 1 && args.size <= 6,
    "couplingReport <rows out> [<markdown out> [<edges out> [<fanouts out> [<collaborators out> [<shapes out>]]]]]")
  ratchetsMeasure("CouplingReport", couplingInputOptions, args)
}.evaluated

// `couplingClassCycles <package> <markdown out> [<order>]` (scripts/class-cycles): the strongly connected components of the class
// graph inside a package and its sub-packages, and given an order of groups of its classes -- `a<b<c`, or a `<class><TAB><group>`
// table's path -- every class edge pointing up it.
lazy val couplingClassCycles = inputKey[Unit]("couplingClassCycles <package> <markdown out> [<order: a<b<c, or a class<TAB>group table>]")
couplingClassCycles := Def.inputTaskDyn {
  val args = Def.spaceDelimited("<package> <markdown out> [<order>]").parsed
  require(args.size == 2 || args.size == 3, "couplingClassCycles <package> <markdown out> [<order: a<b<c, or a class<TAB>group table>]")
  ratchetsMeasure("ClassCyclesReport", couplingInputOptions, args)
}.evaluated

// `couplingSimulate <moves.tsv> <markdown out> [<rows out>]` (scripts/coupling-report --simulate): the coupling a set of class moves,
// folds and layer rows would leave, measured over today's graph with no code change; given a third path, the ratchet's rows after.
lazy val couplingSimulate = inputKey[Unit]("couplingSimulate <moves.tsv> <markdown out> [<rows out>]")
couplingSimulate := Def.inputTaskDyn {
  val args = Def.spaceDelimited("<moves.tsv> <markdown out> [<rows out>]").parsed
  require(args.size == 2 || args.size == 3, "couplingSimulate <moves.tsv> <markdown out> [<rows out>]")
  ratchetsMeasure("CouplingSimulate", couplingInputOptions, args)
}.evaluated

// `couplingExemptionSlack <markdown out> [<capture dir>]` (scripts/coupling-report --exemption-slack): for every fan-out exemption
// naming one class and every frozen `fanout` row, the collaborators its class could give up, read from its class files' methods, and
// its estimated fan-out after that cut.
lazy val couplingExemptionSlack = inputKey[Unit]("couplingExemptionSlack <markdown out> [<capture dir>]")
couplingExemptionSlack := Def.inputTaskDyn {
  val args = Def.spaceDelimited("<markdown out> [<capture dir>]").parsed
  require(args.size == 1 || args.size == 2, "couplingExemptionSlack <markdown out> [<capture dir>]")
  ratchetsMeasure("ExemptionSlackReport", couplingInputOptions ++ Seq("--baseline", "test/resources/coupling-baseline.tsv"), args)
}.evaluated

// `effectSites <sites out> <touches out> [<construction out>]` (the library's EffectSites, scripts/quality-report): every call of the
// production class files that performs an effect, on its source line, outside the adapters and composition roots of
// quality/baselines/effect-rules.tsv -- what QualityReport's `--effects` joins with each method's decisions (the `mixed`,
// `clock-reads` and `repeat-reads` rows) --, every direct touch of the clock, a process or the environment there (`--touches`, the
// `effect` rows) and, to the third file, every construction site (`--construction`, the `construction-io` rows).
lazy val effectSites = inputKey[Unit]("effectSites <sites out> <touches out> [<construction out>]: the production code's effect and construction sites")
effectSites := Def.inputTaskDyn {
  val args = Def.spaceDelimited("<sites out> <touches out> [<construction out>]").parsed
  require(args.size == 2 || args.size == 3, "effectSites <sites out> <touches out> [<construction out>]")
  ratchetsMeasure("EffectSites",
    Seq("--root", ".", "--exports", "target/ratchets", "--effect-rules", "quality/baselines/effect-rules.tsv",
      "--measure-rules", "quality/baselines/measure-rules.tsv"), args)
}.evaluated

// `measuredRows <effects> <touches> <construction> <quality rows> <coupling rows> <coupling md> <coupling edges> <coupling fanouts>
// <coupling collaborators>` (the pre-push hook's `sbt` check, when one push selects both reports): what `effectSites` then
// QualityReport (which reads the sites) and `couplingReport` write, in one command that runs the two chains side by side -- they read
// nothing of each other's: QualityReport reads the CHECKED-IN test/resources/coupling-collaborators.tsv, which only
// `coupling-report --update` writes, and never the `<coupling collaborators>` path, an output. Two measures hold up to 6 GB each at
// once (quality's -Xmx), so the job's governor ticket is 6 cores and 12 GB. The same files, byte for byte, as the two commands.
lazy val measuredRows = inputKey[Unit]("measuredRows: the effect sites and quality rows and the coupling rows, measured side by side")
measuredRows := Def.inputTaskDyn {
  val args = Def.spaceDelimited("<effects> <touches> <construction> <quality rows> <coupling rows> <coupling md> <coupling edges> <coupling fanouts> <coupling collaborators>").parsed
  require(args.size == 9, "measuredRows takes the 9 paths of the effect sites, the quality rows and the coupling rows")
  val siteOutputs = args.take(3)
  val root = (ThisBuild / baseDirectory).value.getAbsolutePath
  val qualityChain = Def.sequential(
    qualityTastyInputs,
    effectSites.toTask(siteOutputs.mkString(" ", " ", "")),
    (LocalProject("quality") / Compile / runMain).toTask(
      s" ratchets.quality.QualityReport --root $root --rows ${args(3)} --tasty-inputs target/quality/tasty-inputs.tsv " +
        s"--effects ${siteOutputs(0)} --touches ${siteOutputs(1)} --construction ${siteOutputs(2)} " +
        "--collaborators test/resources/coupling-collaborators.tsv"))
  val couplingChain = couplingReport.toTask(args.drop(4).mkString(" ", " ", ""))
  Def.task {
    qualityChain.value
    couplingChain.value
  }
}.evaluated

// THE LIST-APPEND RULE'S INPUTS (the library's ListAppends, `qualityRows`): every Scala source tree movies' rule holds (CLAUDE.md,
// "Lists: Nil, and prepend": production, tests, it, page, the kits), as `<module><TAB><class directories><TAB><their classpath>`,
// written to target/quality/tasty-inputs.tsv. The rule reads each line's TASTy typed against that classpath. Beside each module's
// Compile and Test code: the `it`, `page` and `fixtures` configurations and the e2e module, which the library leaves to the
// caller; the build's own project/ sources are no TASTy here and are not read.
// build.sbt's own configurations, named again here: one .sbt file's vals are not another's.
lazy val QualityIt       = config("it")
lazy val QualityPage     = config("page")
lazy val QualityFixtures = config("fixtures")
lazy val qualityTastyInputs = taskKey[Unit]("write target/quality/tasty-inputs.tsv: every Scala source tree's compiled code")
qualityTastyInputs := {
  def tastyLine(module: String, directories: Seq[File], classpath: Classpath): String =
    Seq(module, directories.mkString(java.io.File.pathSeparator), classpath.map(_.data.getAbsolutePath).mkString(java.io.File.pathSeparator)).mkString("\t")
  val lines = Seq(
    tastyLine("geodata", Seq((LocalProject("geodata") / Compile / classDirectory).value, (LocalProject("geodata") / Test / classDirectory).value), (LocalProject("geodata") / Test / fullClasspath).value),
    tastyLine("base", Seq((LocalProject("base") / Compile / classDirectory).value, (LocalProject("base") / Test / classDirectory).value), (LocalProject("base") / Test / fullClasspath).value),
    tastyLine("http", Seq((LocalProject("http") / Compile / classDirectory).value, (LocalProject("http") / Test / classDirectory).value), (LocalProject("http") / Test / fullClasspath).value),
    tastyLine("common", Seq((LocalProject("common") / Compile / classDirectory).value, (LocalProject("common") / Test / classDirectory).value), (LocalProject("common") / Test / fullClasspath).value),
    tastyLine("identity", Seq((LocalProject("identity") / Compile / classDirectory).value, (LocalProject("identity") / Test / classDirectory).value), (LocalProject("identity") / Test / fullClasspath).value),
    tastyLine("scrapers", Seq((LocalProject("scrapers") / Compile / classDirectory).value, (LocalProject("scrapers") / Test / classDirectory).value), (LocalProject("scrapers") / Test / fullClasspath).value),
    tastyLine("worker", Seq((LocalProject("worker") / Compile / classDirectory).value, (LocalProject("worker") / Test / classDirectory).value), (LocalProject("worker") / Test / fullClasspath).value),
    tastyLine("web", Seq((LocalProject("web") / Compile / classDirectory).value, (LocalProject("web") / Test / classDirectory).value), (LocalProject("web") / Test / fullClasspath).value),
    tastyLine("testkit", Seq((LocalProject("testkit") / Compile / classDirectory).value, (LocalProject("testkit") / Test / classDirectory).value), (LocalProject("testkit") / Test / fullClasspath).value),
    tastyLine("itkit", Seq((LocalProject("itkit") / Compile / classDirectory).value, (LocalProject("itkit") / Test / classDirectory).value), (LocalProject("itkit") / Test / fullClasspath).value),
    tastyLine("repochecks", Seq((LocalProject("repochecks") / Compile / classDirectory).value, (LocalProject("repochecks") / Test / classDirectory).value), (LocalProject("repochecks") / Test / fullClasspath).value),
    tastyLine("common-it", Seq((LocalProject("common") / QualityIt / classDirectory).value), (LocalProject("common") / QualityIt / fullClasspath).value),
    tastyLine("identity-it", Seq((LocalProject("identity") / QualityIt / classDirectory).value), (LocalProject("identity") / QualityIt / fullClasspath).value),
    tastyLine("worker-it", Seq((LocalProject("worker") / QualityIt / classDirectory).value), (LocalProject("worker") / QualityIt / fullClasspath).value),
    tastyLine("web-it", Seq((LocalProject("web") / QualityIt / classDirectory).value), (LocalProject("web") / QualityIt / fullClasspath).value),
    tastyLine("web-page", Seq((LocalProject("web") / QualityPage / classDirectory).value), (LocalProject("web") / QualityPage / fullClasspath).value),
    tastyLine("http-fixtures", Seq((LocalProject("http") / QualityFixtures / classDirectory).value), (LocalProject("http") / QualityFixtures / fullClasspath).value),
    tastyLine("scrapers-fixtures", Seq((LocalProject("scrapers") / QualityFixtures / classDirectory).value), (LocalProject("scrapers") / QualityFixtures / fullClasspath).value),
    tastyLine("worker-fixtures", Seq((LocalProject("worker") / QualityFixtures / classDirectory).value), (LocalProject("worker") / QualityFixtures / fullClasspath).value),
    tastyLine("repochecks-fixtures", Seq((LocalProject("repochecks") / QualityFixtures / classDirectory).value), (LocalProject("repochecks") / QualityFixtures / fullClasspath).value),
    tastyLine("e2e", Seq((LocalProject("e2e") / Test / classDirectory).value), (LocalProject("e2e") / Test / fullClasspath).value))
  IO.writeLines((ThisBuild / baseDirectory).value / "target" / "quality" / "tasty-inputs.tsv", lines.sorted, IO.utf8)
}

// The rows scripts/ci/quality_ratchet.py checks against test/resources (scripts/quality-report; the pre-push hook's `quality` step).
addCommandAlias("qualityRows",
  "qualityTastyInputs; effectSites target/quality/effects.tsv target/quality/touches.tsv target/quality/construction.tsv; " +
    "quality/runMain ratchets.quality.QualityReport --root . --rows target/quality/rows.tsv --report target/quality/report.md --files target/quality/files.tsv " +
    "--explain target/quality/explained.tsv --tasty-inputs target/quality/tasty-inputs.tsv --effects target/quality/effects.tsv " +
    "--touches target/quality/touches.tsv --construction target/quality/construction.tsv --collaborators test/resources/coupling-collaborators.tsv")
