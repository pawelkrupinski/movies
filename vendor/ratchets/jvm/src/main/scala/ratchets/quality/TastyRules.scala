package ratchets.quality

import ratchets.config.Parallel

import java.nio.file.{Files, Path, Paths}


import scala.collection.immutable.VectorBuilder
import scala.quoted.Quotes
import scala.tasty.inspector.{Inspector, Tasty, TastyInspector}
import scala.util.Try

import ListAppends.{Hit, Module, Result}

/** The TASTy rules' shared reading: every rule over the compiled code (the List appends, the throwables interpolated into a
  * log message) walks the same `.tasty` files of the same modules, so the inspector runs ONCE per module and hands each
  * compilation unit to each rule. A new rule adds a field to [[Reading]] and a builder to the collector.
  */
private[quality] object TastyRules {

  /** Each rule's result over the same files (`tastyFiles` is the one count of both). */
  final case class Reading(listAppends: Result, logThrowables: Result, partialGets: PartialGets.Reading) {

    /** The rows bin/quality_ratchet.py holds, rule by rule. */
    def rows: Seq[String] = ListAppends.rows(listAppends) ++ LogThrowables.rows(logThrowables)

    /** The lines bin/ratchet-explain reads, rule by rule. */
    def explained: Seq[String] = ListAppends.explained(listAppends) ++ LogThrowables.explained(logThrowables)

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
      read.map(_.partialGets).foldLeft(PartialGets.Empty)(_ ++ _))
  }

  private def split(paths: String): Seq[Path] =
    paths.split(java.io.File.pathSeparatorChar).toSeq.filter(_.nonEmpty).map(Paths.get(_))

  /** One module's hits for each rule and the count of its TASTy files. */
  final private case class ModuleReading(
      appends: Vector[Hit],
      logThrowables: Vector[Hit],
      partialGets: PartialGets.Reading,
      tastyFiles: Int)

  private def inspectModule(root: Path, module: Module): ModuleReading = {
    val tastyFiles = module.classDirectories.filter(Files.isDirectory(_)).flatMap(tastyUnder)
    val collector = new Collector(root)
    inspectAll(tastyFiles, module, collector)
    ModuleReading(collector.appends, collector.logThrowables, collector.partialGets, tastyFiles.size)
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

    def appends: Vector[Hit] = appendHits.result()

    def logThrowables: Vector[Hit] = logThrowableHits.result()

    def partialGets: PartialGets.Reading = partialGetReadings.result().foldLeft(PartialGets.Empty)(_ ++ _)

    def inspect(using quotes: Quotes)(tastys: List[Tasty[quotes.type]]): Unit =
      tastys.foreach { tasty =>
        appendHits ++= ListAppends.hits(root, tasty.ast)
        logThrowableHits ++= LogThrowables.hits(root, tasty.ast)
        partialGetReadings += PartialGets.read(root, tasty.ast)
      }
  }
}
