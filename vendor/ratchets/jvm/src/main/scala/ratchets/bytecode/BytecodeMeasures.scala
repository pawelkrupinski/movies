package ratchets.bytecode

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}
import ratchets.config.MeasureRules
import scala.jdk.CollectionConverters.*

/** What the bytecode measures' entry points share: the build writes each module's compiler record
  * (`ratchetsExport`: `<exports>/<module>.tsv`, and `<module>.test.tsv` for the test configuration) and the module list
  * of the task (`coupling-modules.tsv`: `module<TAB>declared dependencies, comma separated`; `dead-code-modules.tsv`:
  * `module<TAB>production|support`), and a measure is a forked JVM over them. Options are `--name value` pairs; what
  * follows them are the outputs, written as the sbt tasks they replace wrote them.
  */
object BytecodeMeasures {

  /** The options of a command line, and the positional arguments. */
  final case class Arguments(options: Map[String, String], positional: Seq[String]) {
    def required(name: String): String =
      options.getOrElse(name, throw new IllegalArgumentException(s"missing $name"))
    def path(name: String): Path = Paths.get(required(name))
  }

  def arguments(args: Seq[String]): Arguments = {
    @scala.annotation.tailrec
    def go(rest: Seq[String], options: Map[String, String], positional: Seq[String]): Arguments = rest match {
      case Seq(name, value, tail*) if name.startsWith("--") => go(tail, options + (name -> value), positional)
      case Seq(other, tail*)                                => go(tail, options, positional :+ other)
      case _                                                => Arguments(options, positional)
    }
    go(args, Map.empty, Nil)
  }

  def readLines(path: Path): Seq[String] = Files.readAllLines(path, StandardCharsets.UTF_8).asScala.toSeq

  /** `lines`, one a line, at `path` (its folders made): sbt's `IO.writeLines`. */
  def writeLines(path: Path, lines: Seq[String]): Unit = write(path, lines.map(_ + "\n").mkString)

  def write(path: Path, text: String): Unit = {
    Option(path.getParent).foreach(Files.createDirectories(_))
    val _ = Files.write(path, text.getBytes(StandardCharsets.UTF_8))
  }

  def measureRules(arguments: Arguments): MeasureRules =
    arguments.options
      .get("--measure-rules")
      .map(p => MeasureRules.parse(readLines(Paths.get(p))))
      .getOrElse(MeasureRules.Empty)

  /** The production modules a coupling measure reads and each one's declared dependencies. */
  def couplingModules(exports: Path): Seq[(String, Set[String])] =
    readLines(exports.resolve("coupling-modules.tsv")).filter(_.nonEmpty).map { line =>
      val Array(module, deps) = line.split("\t", -1)
      module -> deps.split(',').filter(_.nonEmpty).toSet
    }

  /** Every production module's export, the module list guarding it: every module is measured, and only those. */
  def productionExports(exports: Path, task: String): (Seq[ExportedModule], Map[String, Set[String]]) = {
    val modules = couplingModules(exports)
    val units = modules.map { case (module, _) => ExportedModule.read(exports.resolve(s"$module.tsv")) }
    val missing = modules.map(_._1).diff(units.map(_.module))
    if (missing.nonEmpty || units.isEmpty) throw new IllegalStateException(s"$task: no export for ${missing.mkString(", ")}")
    (units, modules.toMap)
  }

  def milliseconds(since: Long): Long = (System.nanoTime - since) / 1000000

  /** The coupling inputs every coupling task measures: the graph over the exports, the layer table's lines and parse,
    * the exemptions, the data rules' measure.
    */
  final case class Inputs(
      declared: Map[String, Set[String]],
      units: Seq[ExportedModule],
      rules: MeasureRules,
      coupling: CouplingAnalysis.Inputs)

  def couplingInputs(a: Arguments, root: Path, task: String): Inputs = {
    val (units, declared) = productionExports(a.path("--exports"), task)
    val rules = measureRules(a)
    val layerLines = readLines(a.path("--layers"))
    val layers = Layers.parse(layerLines, rules.root)
    val (measured, data) = CouplingAnalysis.graph(root, units, rules, layers.infrastructure)
    val graph = measured.copy(units = layers.units)
    val exemptions = Exemptions.parse(readLines(a.path("--exemptions")))
    Inputs(
      declared,
      units,
      rules,
      CouplingAnalysis.Inputs(
        graph,
        layerLines,
        layers,
        exemptions,
        data.copy(graph = data.graph.copy(units = layers.units))))
  }
}

import BytecodeMeasures.*

/** `--root R --exports E --layers L --exemptions X [--measure-rules M] [--exempted OUT] <rows out> [<markdown out> [<edges out>
  * [<fanouts out> [<collaborators out> [<shapes out>]]]]]`: the production code's coupling rows (the shape of the
  * consumer's coupling baseline) and, given more paths, the human report, every class reference, every class's held
  * fan-out, every type's verdict, and what is behind every value of the data rules. `--exempted OUT` writes each
  * exemption row's measured value, limit and verdict ([[ExemptionStatus]]); a stale or gone row is refused after every
  * output is written (stderr, exit 1), a row that cannot be measured is exit 2. `limits.tsv` ([[CouplingLimits]]) is
  * written beside the fan-outs output (the rows output without one) before any gate judges.
  */
object CouplingReport {
  def main(args: Array[String]): Unit = {
    val code = run(args)
    // only a refusal exits: an in-process sbt run (measureSelf) would end its whole task chain on an exit 0
    if (code != 0) sys.exit(code)
  }

  /** The report's work, and the exit code `main` ends with (what the exemption statuses say), so a spec reads it without ending its JVM. */
  private[bytecode] def run(args: Array[String]): Int = {
    val a = arguments(args.toSeq)
    require(
      a.positional.size >= 1 && a.positional.size <= 6,
      "CouplingReport <rows out> [<markdown out> [<edges out> [<fanouts out> [<collaborators out> [<shapes out>]]]]]")
    val started = System.nanoTime
    val root = a.path("--root")
    val in = couplingInputs(a, root, "couplingReport")
    val inputs = in.coupling
    val (graph, layers, exemptions) = (inputs.graph, inputs.layers, inputs.exemptions)
    val outs = a.positional.map(Paths.get(_))
    val dataRows = DataCoupling.all(inputs.data, exemptions)
    writeLines(CouplingLimits.target(outs(0), outs.lift(3)), CouplingLimits.rows())
    writeLines(
      outs(0),
      CouplingBaseline.BaselineHeader ++
        CouplingBaseline.baselineRows(graph, layers = Some(layers), exemptions = exemptions) ++
        DataCoupling.baselineRows(dataRows, exemptions))
    if (outs.size >= 2)
      write(outs(1), CouplingBaseline.report(graph, in.declared, layers = Some(layers), exemptions = exemptions))
    if (outs.size >= 3) writeLines(outs(2), Coupling.edgeRows(graph))
    if (outs.size >= 4) writeLines(outs(3), Coupling.fanOutRows(graph, exemptions))
    if (outs.size >= 5) writeLines(outs(4), Coupling.collaboratorRows(graph))
    if (outs.size == 6) writeLines(outs(5), DataCoupling.evidenceRows(inputs.data, dataRows))
    val statuses = ExemptionStatus.statuses(ExemptionStatus.Measure(graph, inputs.data, dataRows), exemptions)
    a.options.get("--exempted").foreach(out => writeLines(Paths.get(out), ExemptionStatus.lines(statuses)))
    println(
      s"couplingReport: ${graph.types.size} classes (${graph.data.size} data), ${graph.known.size} dependencies " +
        s"(${graph.coupled.size} on collaborators), ${milliseconds(started)} ms after the compiles, " +
        s"to ${a.positional.mkString(" and ")}; ${exemptions.rows.size} exemption rows, ${statuses.count(_.refusal.isDefined)} refused")
    ExemptionStatus.refusals(statuses).foreach(System.err.println)
    ExemptionStatus.exitCode(statuses)
  }
}

/** `--root R --exports E --effect-rules F [--measure-rules M] <sites out> <touches out> [<construction out>]`: every call of
  * the production class files that performs an effect, on its source line, outside the adapters and composition roots of
  * the effect rules, and every direct touch of the clock, a process or the environment there; given a third file, every
  * construction site ([[MixedEffects.constructionSites]], what the `construction-io` measure reads).
  */
object EffectSites {
  def main(args: Array[String]): Unit = {
    val a = arguments(args.toSeq)
    require(
      a.positional.size == 2 || a.positional.size == 3,
      "EffectSites <sites out> <touches out> [<construction out>]")
    val started = System.nanoTime
    val (units, _) = productionExports(a.path("--exports"), "effectSites")
    val sources = CouplingAnalysis.sourceClasses(units)
    val rules = MixedEffects.Rules.parse(readLines(a.path("--effect-rules"))).copy(knowledge = measureRules(a).knowledge)
    val sites = MixedEffects.sites(sources, rules)
    val touches = DirectTouches.touches(sources, rules)
    // a vacuity floor: a measure that saw no site in the whole production code read nothing
    if (sites.isEmpty)
      throw new IllegalStateException(s"effectSites: no effect site in ${sources.size} sources: the class files were not read")
    writeLines(Paths.get(a.positional(0)), sites.map(_.row))
    writeLines(Paths.get(a.positional(1)), touches.map(_.row))
    val built = a.positional.lift(2).map { out =>
      val construction = MixedEffects.constructionSites(sources, rules)
      writeLines(Paths.get(out), construction.map(_.row))
      s" and ${construction.size} construction sites"
    }
    println(
      s"effectSites: ${sites.size} effect sites and ${touches.size} touches${built.getOrElse("")} in ${sources.size} sources, " +
        s"${milliseconds(started)} ms after the compiles")
  }
}

/** `<inputs> <package> <markdown out> [<order: a<b<c, or a class<TAB>group table>]`: the strongly connected
  * components of the class graph inside a package and its sub-packages, and, given an order of groups of its classes,
  * every class edge pointing up it.
  */
object ClassCyclesReport {
  def main(args: Array[String]): Unit = {
    val a = arguments(args.toSeq)
    require(a.positional.size == 2 || a.positional.size == 3, "ClassCyclesReport <package> <markdown out> [<order>]")
    val graph = couplingInputs(a, a.path("--root"), "couplingClassCycles").coupling.graph
    val order = a.positional.lift(2).map { o =>
      if (Files.isRegularFile(Paths.get(o))) ClassCycles.Order.table(readLines(Paths.get(o))) else ClassCycles.Order.inline(o)
    }
    write(Paths.get(a.positional(1)), ClassCycles.report(graph, a.positional(0), order))
  }
}

/** `<inputs> <moves.tsv> <markdown out> [<rows out>]`: the coupling a set of class moves, folds and layer rows would
  * leave, measured over today's graph with no code change; given a third path, the ratchet's rows after the moves.
  */
object CouplingSimulate {
  def main(args: Array[String]): Unit = {
    val a = arguments(args.toSeq)
    require(a.positional.size == 2 || a.positional.size == 3, "CouplingSimulate <moves.tsv> <markdown out> [<rows out>]")
    val inputs = couplingInputs(a, a.path("--root"), "couplingSimulate").coupling
    val moves = CouplingSimulation.Moves.parse(readLines(Paths.get(a.positional(0))), inputs.graph)
    write(
      Paths.get(a.positional(1)),
      CouplingSimulation.report(inputs.graph, inputs.layerLines, inputs.exemptions, moves))
    if (a.positional.size == 3)
      writeLines(
        Paths.get(a.positional(2)),
        CouplingBaseline.BaselineHeader ++
          CouplingSimulation.simulate(inputs.graph, inputs.layerLines, inputs.exemptions, moves).rowsAfter)
  }
}

/** `<inputs> --baseline B <markdown out> [<capture dir>]`: for every fan-out exemption naming one class and every
  * frozen `fanout` row, the collaborators its class could give up, read from its class files' methods, and its
  * estimated fan-out after that cut; a controller's framework seams (read from the route interpreter's class file,
  * named by the measure rules) are required; a repository whose rules name no controller has none. With a capture dir, each class's inputs are also written there
  * ([[ExemptionSlackCapture]]).
  */
object ExemptionSlackReport {
  def main(args: Array[String]): Unit = {
    val a = arguments(args.toSeq)
    require(a.positional.size == 1 || a.positional.size == 2, "ExemptionSlackReport <markdown out> [<capture dir>]")
    val root = a.path("--root")
    val in = couplingInputs(a, root, "couplingExemptionSlack")
    val (graph, exemptions) = (in.coupling.graph, in.coupling.exemptions)
    val baseline = readLines(a.path("--baseline"))
    val subjects = ExemptionSlack.subjects(graph, exemptions, baseline)
    val held = Coupling.heldTargets(graph, exemptions)
    val interpreter = in.rules.controllers.map(_._2)
    // the classes' class files, their collaborators' (what each hands out) and the route interpreter's (the seams)
    val (files, topOfBinary) = CouplingAnalysis.classFiles(
      in.units,
      subjects.map(_._1).toSet ++ subjects.flatMap(s => held(s._1)) ++ interpreter)
    val topOf: String => Option[String] = b => Coupling.foldBinary(b, topOfBinary)
    def own(cls: String) = files.getOrElse(cls, Nil).filter(c => c.name == cls || c.name == cls + "$")
    val side = ControllerSeams.controllerSide(
      in.rules.controllers,
      own,
      cls => graph.supertypes.getOrElse(cls, Set.empty[String]),
      graph.types.map(_.name),
      (controller, seam) => held(controller)(topOf(seam).getOrElse(seam)))
    val subjectsRead = subjects.map { case (cls, source) =>
      val targets = held(cls)
      ExemptionSlack.gather(
        cls,
        source,
        files.getOrElse(cls, Nil),
        ExemptionSlack.Live(
          ExemptionSlack.target(cls, targets, graph, exemptions, topOf),
          (provider, collaborator) => ExemptionSlack.handsOut(own(provider), topOf, collaborator),
          (provider, binary) => ExemptionSlack.handsOut(own(provider), b => Some(b), binary),
          held),
        if (side.isController(cls)) side.seams else Nil
      )
    }
    val why: String => String =
      t => graph.collaboratorWhy.getOrElse(t, if (t.startsWith("contract:")) "a declared contract" else "")
    write(
      Paths.get(a.positional(0)),
      ExemptionSlack.report(subjectsRead.map(ExemptionSlack.of), why, preface = side.preface))
    a.positional.drop(1).headOption.foreach { dir =>
      subjectsRead.foreach { s => writeLines(Paths.get(dir).resolve(s"${s.cls}.tsv"), ExemptionSlackCapture.write(s)) }
      side.interpreter.foreach { i =>
        writeLines(
          Paths.get(dir).resolve("EndpointInterpreter.tsv"),
          ExemptionSlackCapture.compiledLines(own(i), _ => false))
      }
    }
  }
}

/** `--root R --exports E <rows out>`: production classes no other class depends on and public methods whose name no
  * class uses, less the entry points; reads every module's Compile and Test export, and `library-jars.txt`.
  */
object DeadCodeReport {
  def main(args: Array[String]): Unit = {
    val a = arguments(args.toSeq)
    require(a.positional.size == 1, "DeadCodeReport <rows out>")
    val root = a.path("--root")
    val exports = a.path("--exports")
    val modules = readLines(exports.resolve("dead-code-modules.tsv")).filter(_.nonEmpty).map { line =>
      val Array(module, kind) = line.split("\t", -1)
      module -> (if (kind == "production") DeadCode.SourceSide.Main else DeadCode.SourceSide.Test)
    }
    val units = modules.flatMap { case (module, side) =>
      Seq(
        DeadCodeAnalysis.Analysed(module, side, ExportedModule.read(exports.resolve(s"$module.tsv"))),
        DeadCodeAnalysis.Analysed(module, DeadCode.SourceSide.Test, ExportedModule.read(exports.resolve(s"$module.test.tsv"))))
    }
    // a vacuity floor: every listed module yields both its units above, so only an empty list leaves none
    if (units.isEmpty) throw new IllegalStateException("deadCode: no analysis: dead-code-modules.tsv lists no module")
    val jars = readLines(exports.resolve("library-jars.txt")).filter(_.nonEmpty).map(p => new java.io.File(p))
    val (libraryMethods, close) = DeadCodeAnalysis.libraryMethods(jars)
    val found =
      try
        DeadCode.find(
          DeadCodeAnalysis.model(root, units),
          DeadCode.EntryPoints(DeadCode.mentions(DeadCodeAnalysis.mentionedText(root)), libraryMethods))
      finally close()
    writeLines(Paths.get(a.positional(0)), found.coverage.line +: found.candidates.map(_.row))
    println(s"deadCode: ${found.candidates.size} candidate(s) to ${a.positional(0)}; ${found.coverage.line}")
  }
}
