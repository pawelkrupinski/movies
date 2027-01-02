package ratchets.quality

import ratchets.config.{OptInKind, Parallel}

import java.nio.file.{Files, Path, Paths}


import scala.collection.immutable.VectorBuilder
import scala.quoted.Quotes
import scala.tasty.inspector.{Inspector, Tasty, TastyInspector}
import scala.util.Try

import ListAppends.{Hit, Module, Result}

/** The TASTy rules' shared reading: every rule over the compiled code (the List appends, the throwables interpolated into a
  * log message, the parameters a method reports into, the values passed on unread, an object's mutable state, the mutable signatures) walks the same `.tasty` files of the same modules, so the inspector runs ONCE per module and hands each
  * compilation unit to each rule. A new rule adds a field to [[Reading]] and a builder to the collector.
  */
private[quality] object TastyRules {

  /** Each rule's result over the same files (`tastyFiles` is the one count of all). The opt-in kinds' rows are among
    * [[rows]] once [[heldOver]] names the kinds turned on and the production sources they are held over.
    */
  final case class Reading(
      listAppends: Result,
      logThrowables: Result,
      partialGets: PartialGets.Reading,
      mutableSinks: Result,
      passThrough: PassThroughs.Facts,
      objectStates: Result,
      mutableSignatures: Seq[MutableStates.Signed],
      optIns: Set[OptInKind] = Set.empty,
      production: Set[String] = Set.empty,
      mutableAllowed: Set[String] = Set.empty) {

    /** The opt-in kinds `optIns` turns on, held over the `production` sources; `mutableAllowed` names the mutable types a
      * library demands in a signature.
      */
    def heldOver(optIns: Set[OptInKind], production: Set[String], mutableAllowed: Set[String]): Reading =
      copy(optIns = optIns, production = production, mutableAllowed = mutableAllowed)

    /** The pass-through kinds' findings, once [[heldOver]] turns them on. */
    lazy val passThroughs: Option[PassThroughs.Measured] =
      Option.when(optIns(OptInKind.PassThrough))(PassThroughs.measure(passThrough, production, PassThroughs.Limits.Default))

    /** The mutable signatures, less the allowed types and the parameters the mutable-sink kind counts when it is on. */
    private def signatures: Result =
      MutableStates.signatures(
        mutableSignatures, listAppends.tastyFiles, mutableAllowed, Option.when(optIns(OptInKind.MutableSink))(mutableSinks))

    /** Each opt-in kind turned on: its name, and its hits over every source. */
    private def optedIn: Seq[(String, Result)] = Seq(
      OptInKind.MutableSink -> (MutableSinks.Kind, mutableSinks),
      OptInKind.ObjectState -> (MutableStates.ObjectStateKind, objectStates),
      OptInKind.MutableSignature -> (MutableStates.SignatureKind, signatures)).collect { case (kind, found) if optIns(kind) => found }

    /** The rows bin/quality_ratchet.py holds, rule by rule. */
    def rows: Seq[String] = ListAppends.rows(listAppends) ++ LogThrowables.rows(logThrowables) ++
      optedIn.flatMap((kind, found) => TastyRules.rows(kind, in(found))) ++
      passThroughs.toSeq.flatMap(PassThroughs.rows(_, listAppends.tastyFiles))

    /** The lines bin/ratchet-explain reads, rule by rule. */
    def explained: Seq[String] = ListAppends.explained(listAppends) ++ LogThrowables.explained(logThrowables) ++
      optedIn.flatMap((kind, found) => TastyRules.explained(kind, in(found))(_.call)) ++ passThroughs.toSeq.flatMap(PassThroughs.explained)

    private def in(result: Result): Result = result.copy(hits = result.hits.filter(hit => production(hit.path)))

    /** The per-type pass-through report, for the quality report. */
    def report: Seq[String] = passThroughs.toSeq.flatMap(PassThroughs.report(_, PassThroughs.Limits.Default))

    /** What the quality summary line says of the compiled-code rules. */
    def summary: String =
      s"${listAppends.hits.size} List appends and ${logThrowables.hits.size} interpolated log Throwables in " +
        s"${listAppends.tastyFiles} TASTy files"
  }

  /** The rows of one kind: the vacuity floor's count, the limit, then a row per source holding a hit (its count). */
  def rows(kind: String, result: Result): Seq[String] =
    Seq(s"scanned\t$kind-tasty-files\t${result.tastyFiles}", s"limit\t$kind\t0") ++
      result.hits.groupBy(_.path).toSeq.sortBy(_._1).map((path, hits) => s"$kind\t$path\t${hits.size}")

  /** One line a hit of one kind: `<kind><TAB><path><TAB>finding<TAB><path>:<line><TAB><what>`. */
  def explained(kind: String, result: Result)(what: Hit => String): Seq[String] =
    result.hits.map(hit => s"$kind\t${hit.path}\tfinding\t${hit.path}:${hit.line}\t${what(hit)}")

  /** The module inputs `sbt qualityTastyInputs` writes: `<module><TAB><class dirs, ':'-joined><TAB><classpath>`. */
  def parseModules(lines: Seq[String]): Seq[Module] =
    lines.filter(_.trim.nonEmpty).map { line =>
      line.split('\t') match {
        case Array(name, directories, classpath) => Module(name, split(directories), split(classpath))
        case _                                   => throw new IllegalArgumentException(s"not a module input line: $line")
      }
    }

  /** The rules' results over `modules`' compiled code, each source path relative to `root`; `excluded` paths are not read
    * (a fixture holding the shapes on purpose). A module whose TASTy the inspector cannot read fails, naming it: a module
    * left out would be a hole in the ratchet.
    */
  def read(root: Path, modules: Seq[Module], excluded: Set[String] = Set.empty): Reading = {
    val read = Parallel.map(modules)(inspectModule(root, _))
    val files = read.map(_.tastyFiles).sum
    def result(hits: Seq[Hit]): Result =
      Result(hits.filterNot(hit => excluded.contains(hit.path)).distinct.sortBy(hit => (hit.path, hit.line, hit.call)), files)
    Reading(
      result(read.flatMap(_.appends)),
      result(read.flatMap(_.logThrowables)),
      read.map(_.partialGets).foldLeft(PartialGets.Empty)(_ ++ _),
      result(read.flatMap(_.mutableSinks)),
      read.map(_.passThrough).foldLeft(PassThroughs.Facts.Empty)(_ ++ _),
      result(read.flatMap(_.mutableStates.objectState)),
      read.flatMap(_.mutableStates.signatures).distinct)
  }

  private def split(paths: String): Seq[Path] =
    paths.split(java.io.File.pathSeparatorChar).toSeq.filter(_.nonEmpty).map(Paths.get(_))

  /** One module's hits for each rule and the count of its TASTy files. */
  final private case class ModuleReading(
      appends: Vector[Hit],
      logThrowables: Vector[Hit],
      partialGets: PartialGets.Reading,
      mutableSinks: Vector[Hit],
      passThrough: PassThroughs.Facts,
      mutableStates: MutableStates.Found,
      tastyFiles: Int)

  private def inspectModule(root: Path, module: Module): ModuleReading = {
    val tastyFiles = module.classDirectories.filter(Files.isDirectory(_)).flatMap(tastyUnder)
    val collector = new Collector(root)
    inspectAll(tastyFiles, module, collector)
    ModuleReading(
      collector.appends, collector.logThrowables, collector.partialGets, collector.mutableSinks, collector.passThrough, collector.mutableStates,
      tastyFiles.size)
  }

  /** The inspector throws on a TASTy it cannot unpickle (a newer compiler's, a truncated file) and answers false when
    * the compile it runs reports errors; either way the module fails, named, with that as the cause.
    */
  private def inspectAll(tastyFiles: Seq[Path], module: Module, collector: Collector): Unit =
    if (tastyFiles.nonEmpty)
      Try(
        TastyInspector.inspectAllTastyFiles(
          tastyFiles.map(_.toString).toList,
          Nil,
          module.classpath.map(_.toString).toList
        )(collector)
      )
        .filter(identity)
        .failed
        .foreach(cause =>
          throw new IllegalStateException(s"the TASTy of module ${module.name} could not be read", cause))

  private def tastyUnder(directory: Path): Seq[Path] = QualityReport.filesEnding(directory, ".tasty").sorted

  /** Reads one module's TASTy; the hits are complete once the inspector returns. Used by one thread. */
  final private class Collector(root: Path) extends Inspector {
    private val appendHits = new VectorBuilder[Hit]
    private val logThrowableHits = new VectorBuilder[Hit]
    private val partialGetReadings = new VectorBuilder[PartialGets.Reading]
    private val mutableSinkHits = new VectorBuilder[Hit]
    private val passThroughFacts = new VectorBuilder[PassThroughs.Facts]
    private val mutableStateHits = new VectorBuilder[MutableStates.Found]

    def appends: Vector[Hit] = appendHits.result()

    def logThrowables: Vector[Hit] = logThrowableHits.result()

    def partialGets: PartialGets.Reading = partialGetReadings.result().foldLeft(PartialGets.Empty)(_ ++ _)

    def mutableSinks: Vector[Hit] = mutableSinkHits.result()

    def passThrough: PassThroughs.Facts = passThroughFacts.result().foldLeft(PassThroughs.Facts.Empty)(_ ++ _)

    def mutableStates: MutableStates.Found = mutableStateHits.result().foldLeft(MutableStates.Found.Empty)(_ ++ _)

    def inspect(using quotes: Quotes)(tastys: List[Tasty[quotes.type]]): Unit =
      tastys.foreach { tasty =>
        appendHits ++= ListAppends.hits(root, tasty.ast)
        logThrowableHits ++= LogThrowables.hits(root, tasty.ast)
        partialGetReadings += PartialGets.read(root, tasty.ast)
        mutableSinkHits ++= MutableSinks.hits(root, tasty.ast)
        passThroughFacts += PassThroughFacts.of(root, tasty.ast)
        mutableStateHits += MutableStates.found(root, tasty.ast)
      }
  }
}
