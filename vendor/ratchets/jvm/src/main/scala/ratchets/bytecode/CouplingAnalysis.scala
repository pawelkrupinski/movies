package ratchets.bytecode

import java.nio.file.{Files, Path, Paths}
import ratchets.config.MeasureRules

/** The production class graph (`Coupling.Graph`) read from the modules' Compile analyses -- Zinc's
  * own record, as the build's `ratchetsExport` writes it ([[ExportedModule]]): each module's classes of the sources under its `<module>/src/main/` (generated sources are left out),
  * the class->class dependencies within a module (`internalClassDep`) and across modules (`externalClassDep`, another
  * module's binary name mapped back to its source name), each class folded into its top-level class, and whether that
  * is a trait or an abstract class (its recorded API). For a source of two or more top-level classes, Zinc's record is
  * corrected from its class files: Zinc records no dependency between two classes of ONE source file, so their uses of
  * each other come from the class files (`Coupling.sameFileEdges`); and it charges every import of the file to one of
  * them (`Coupling.importOwner`), which keeps only the dependencies its own class files confirm or no other class of
  * the file accounts for (`Coupling.withoutImportCharge`).
  */
object CouplingAnalysis {

  /** What every coupling task measures (build.sbt's `couplingInputs`): the graph, the layer table's lines (a simulation
    * adds rows to them) and their parse, and the exemptions.
    */
  final case class Inputs(
      graph: Coupling.Graph,
      layerLines: Seq[String],
      layers: Coupling.Layers,
      exemptions: Coupling.Exemptions,
      data: DataCoupling.Measured)

  /** A source of two or more top-level classes: its binary names -> top-level classes, its compiled classes, its text.
    */
  final private case class SharedSource(
      tops: Map[String, String],
      compiled: Seq[ClassReferences.Compiled],
      text: String)

  /** One production source read: its class files (without bodies), what the data rules read of it, and, for a source of
    * two or more top-level classes, what corrects Zinc's record of it.
    */
  final private case class SourceRead(
      source: ProductionSource,
      compiled: Seq[ClassReferences.Compiled],
      shape: DataCoupling.SourceShape,
      shared: Option[SharedSource])

  /** The graph, and what the data rules measure over it (project/DataCoupling.scala), from one reading of the class
    * files: each source's written code is read beside them and let go with it, so the heap never holds both for the
    * whole tree.
    */
  def graph(
      repo: Path,
      all: Seq[ExportedModule],
      rules: MeasureRules,
      infrastructure: Set[String] = Set.empty): (Coupling.Graph, DataCoupling.Measured) =
    assemble(productionSources(all).map(readSource(repo, _)), all, rules, infrastructure)

  /** The only reads of [[graph]]: a source's class files and its text. */
  private def readSource(repo: Path, source: ProductionSource): SourceRead = {
    val branching = read(source.unit, source.file)
    val text = new String(bytesOf(pathOf(repo, source.file)), "UTF-8")
    sourceRead(source, branching, text)
  }

  private def sourceRead(source: ProductionSource, branching: Seq[ClassReferences.Compiled], text: String): SourceRead = {
    val compiled = branching.map(_.withoutBodies)
    val shared = Option.when(source.tops.values.toSet.size > 1) {
      val binaries = source.names
        .flatMap(n => source.unit.binariesOf.getOrElse(n, Nil).map(_ -> source.tops(Coupling.normalize(n))))
        .toMap
      SharedSource(binaries, compiled, text)
    }
    val shape = shapeOf(source, branching, new WrittenCode.Source(text, WrittenCode.Language.of(source.file)))
    SourceRead(source, compiled, shape, shared)
  }

  /** Each type of a source: abstract when its recorded API says so, under its own name or its object's. */
  private def typesOf(source: ProductionSource): Seq[Coupling.Type] =
    source.tops.values.toSeq.distinct.map { t =>
      Coupling.Type(
        t,
        source.module,
        source.names.exists(n => Coupling.normalize(n) == t && source.unit.abstractClasses(n)))
    }

  private def assemble(
      reads: Seq[SourceRead],
      all: Seq[ExportedModule],
      rules: MeasureRules,
      infrastructure: Set[String]): (Coupling.Graph, DataCoupling.Measured) = {
    // class -> its top-level class, for production sources only
    val topOf: Map[String, String] =
      reads.flatMap(r => r.source.names.map(n => n -> r.source.tops(Coupling.normalize(n)))).toMap
    val sources = reads.flatMap(_.shared)
    val sourceNameOf: Map[String, String] = binarySources(all)
    val topOfBinary: Map[String, String] = sourceNameOf.collect {
      case (binary, name) if topOf.contains(name) => binary -> topOf(name)
    }
    val raw = dependenciesOf(all, sourceNameOf, topOf)
    val zinc = raw.map { case (from, to) => topOf(from) -> topOf(to) }.toSet
    // the named types (a nested one too: `Outer.Row`) each edge's target side is, as Zinc records them
    val zincUses: Map[(String, String), Set[String]] =
      raw.groupBy { case (from, to) => (topOf(from), topOf(to)) }.map { case (k, v) =>
        k -> v.map(e => Coupling.normalize(e._2)).toSet
      }
    val edges = withoutImportCharges(zinc, sources, topOfBinary)
    // DATA OR COLLABORATOR, judged per named type -- a nested one by itself, an object apart from its companion class: a
    // binary name's named type (a local or anonymous class folds into its enclosing one), and each one's top-level type
    val compiled = reads.flatMap(_.compiled)
    val (unitOfBinary, topOfUnit) = unitsOf(sourceNameOf, topOf)
    val unitOf: String => Option[String] = Coupling.foldBinary(_, unitOfBinary)
    val reasons = Coupling.Collaborators.classify(compiled, unitOf, rules.knowledge, infrastructure)
    val classFileUses = classFileUsesOf(compiled, topOfBinary, unitOf)
    val graphEdges = edges ++ sources.flatMap(s => Coupling.sameFileEdges(s.compiled, s.tops))
    val topOfNamed: String => String = u => topOfUnit.getOrElse(u, u)
    def coupledBy(collaborator: String => Boolean): Set[(String, String)] =
      Coupling.Collaborators.coupledEdges(graphEdges, classFileUses, zincUses, topOfNamed, collaborator)
    val graph = Coupling.Graph(
      reads.flatMap(r => typesOf(r.source)).sortBy(_.name),
      graphEdges,
      Coupling.Collaborators.data(topOfUnit.keys.toSeq, reasons),
      reasons,
      Some(coupledBy(reasons.contains)),
      Coupling.supertypeClosure(parentsOf(compiled, unitOfBinary, topOfUnit, topOfBinary)),
      rootPackage = rules.root,
      abstractness = rules.abstractness
    )
    (graph, DataCoupling.measure(graph, reads.map(_.shape), coupledBy, topOfNamed, infrastructure))
  }

  /** Each binary name's named type (`unitOfBinary`) and each named type's top-level type (`topOfUnit`). */
  private def unitsOf(
      sourceNameOf: Map[String, String],
      topOf: Map[String, String]): (Map[String, String], Map[String, String]) = {
    val named = sourceNameOf.collect { case (binary, name) if topOf.contains(name) => (binary, name, Coupling.Collaborators.unitOf(binary, name)) }
    (named.map { case (binary, _, unit) => binary -> unit }.toMap, named.map { case (_, name, unit) => unit -> topOf(name) }.toMap)
  }

  /** The class -> class dependencies between two top-level classes of the production sources, Zinc's record. */
  private def dependenciesOf(
      all: Seq[ExportedModule],
      sourceNameOf: Map[String, String],
      topOf: Map[String, String]): Seq[(String, String)] =
    all
      .flatMap { a =>
        a.internalDependencies ++
          a.externalDependencies.map { case (from, to) => from -> sourceNameOf.getOrElse(to, to) }
      }
      .filter { case (from, to) => topOf.contains(from) && topOf.contains(to) && topOf(from) != topOf(to) }

  /** `zinc` with a file's import charge taken off the classes it was wrongly charged to. */
  private def withoutImportCharges(
      zinc: Set[(String, String)],
      sources: Seq[SharedSource],
      topOfBinary: Map[String, String]): Set[(String, String)] =
    sources.foldLeft(zinc) { (edges, s) =>
      Coupling.importOwner(s.text, s.tops.values.toSet).fold(edges) { owner =>
        Coupling.withoutImportCharge(
          edges,
          owner,
          Coupling.classFileUses(s.compiled, s.tops, topOfBinary).getOrElse(owner, Set.empty),
          s.tops.values.toSet)
      }
    }

  /** Each top-level class -> the named types its class files use. */
  private def classFileUsesOf(
      compiled: Seq[ClassReferences.Compiled],
      topOfBinary: Map[String, String],
      unitOf: String => Option[String]): Map[String, Set[String]] =
    compiled
      .flatMap(c => Coupling.foldBinary(c.name, topOfBinary).map(_ -> c.uses.flatMap(u => unitOf(u).toSeq)))
      .groupBy(_._1)
      .map { case (k, v) => k -> v.flatMap(_._2).toSet }

  /** Each top-level type's own parents (its class's and its object's, not a nested class's), as top-level types. */
  private def parentsOf(
      compiled: Seq[ClassReferences.Compiled],
      unitOfBinary: Map[String, String],
      topOfUnit: Map[String, String],
      topOfBinary: Map[String, String]): Map[String, Set[String]] =
    compiled
      .flatMap { c =>
        unitOfBinary
          .get(c.name)
          .filter(u => topOfUnit.get(u).contains(u.stripSuffix("$")))
          .map(u =>
            u.stripSuffix("$") ->
              (c.shape.superName +: c.shape.interfaces)
                .flatMap(p => topOfBinary.get(p))
                .filter(_ != u.stripSuffix("$"))
                .toSet)
      }
      .groupBy(_._1)
      .map { case (k, v) => k -> v.flatMap(_._2).toSet }

  /** What the data rules read of one source: `classes`, its class files with their branches, folded into named types.
    */
  private def shapeOf(
      source: ProductionSource,
      classes: Seq[ClassReferences.Compiled],
      written: WrittenCode.Source): DataCoupling.SourceShape = {
    val units: Map[String, String] = source.names
      .flatMap(n =>
        source.unit.binariesOf
          .getOrElse(n, Nil)
          .map(binary => binary -> Coupling.Collaborators.unitOf(binary, n)))
      .toMap
    val tops = source.tops.values.toSet
    DataCoupling.SourceShape(
      tops,
      written.names,
      WrittenCode.wrappedValues(written, tops, classes),
      classes
        .flatMap(c => Coupling.foldBinary(c.name, units).map(_ -> c))
        .groupBy(_._1)
        .map { case (unit, of) => unit -> WrittenCode.logic(written, of.map(_._2)) }
    )
  }

  /** Every production source (its path from the repository root) with its class files read whole: what
    * project/MixedEffects.scala places the effect sites and touches in (`sbt effectSites`).
    */
  def sourceClasses(all: Seq[ExportedModule]): Seq[MixedEffects.Source] =
    productionSources(all).map(s => MixedEffects.Source(s.file, read(s.unit, s.file)))

  /** The class files of the production classes `tops`, by top-level class (each with its object, its nested classes and
    * its anonymous ones), and every production binary name's top-level class: what ExemptionSlack reads.
    */
  def classFiles(
      all: Seq[ExportedModule],
      tops: Set[String]): (Map[String, Seq[ClassReferences.Compiled]], Map[String, String]) = {
    val (needed, topOfBinary) = neededFor(all, tops)
    val files = needed.flatMap(source => read(source.unit, source.file))
    (groupedByTop(files, tops, topOfBinary), topOfBinary)
  }

  /** The sources holding one of the production classes `tops`, and every production binary name's top-level class. */
  private def neededFor(all: Seq[ExportedModule], tops: Set[String]): (Seq[ProductionSource], Map[String, String]) = {
    val sources = productionSources(all)
    val topOf: Map[String, String] =
      sources.flatMap(source => source.names.map(n => n -> source.tops(Coupling.normalize(n)))).toMap
    val topOfBinary = binarySources(all).collect {
      case (binary, name) if topOf.contains(name) => binary -> topOf(name)
    }
    (sources.filter(_.tops.values.exists(tops)), topOfBinary)
  }

  private def groupedByTop(
      files: Seq[ClassReferences.Compiled],
      tops: Set[String],
      topOfBinary: Map[String, String]): Map[String, Seq[ClassReferences.Compiled]] =
    files
      .flatMap(c => Coupling.foldBinary(c.name, topOfBinary).filter(tops).map(_ -> c))
      .groupBy(_._1)
      .map { case (k, v) => k -> v.map(_._2) }

  /** A production source (under its module's `src/main/`; generated ones left out): its module, the module's export,
    * the source's path from the repository root, its class names and each one's top-level class (normalized).
    */
  final private case class ProductionSource(
      module: String,
      unit: ExportedModule,
      file: String,
      names: Seq[String],
      tops: Map[String, String])

  private def productionSources(all: Seq[ExportedModule]): Seq[ProductionSource] =
    all.flatMap { a =>
      a.classesBySource.toSeq.collect {
        case (src, names) if src.startsWith(s"${a.module}/src/main/") =>
          ProductionSource(a.module, a, src, names, Coupling.topLevel(names.toSet.map(Coupling.normalize)))
      }
    }

  /** Every binary name -> its source name (`a.Outer$Inner` -> `a.Outer.Inner`). */
  private def binarySources(all: Seq[ExportedModule]): Map[String, String] =
    all.flatMap(_.binaries.map { case (sourceName, binaryName) => binaryName -> sourceName }).toMap

  private def read(a: ExportedModule, src: String): Seq[ClassReferences.Compiled] =
    a.productsBySource
      .getOrElse(src, Nil)
      .map(p => ClassReferences.read(bytesOf(Paths.get(p))))

  /** The one file read of [[graph]]: a source's text or one of its class files. */
  private def bytesOf(file: Path): Array[Byte] = Files.readAllBytes(file)

  /** A source path as the export records it: from the repository root, or absolute for a source outside it. */
  def pathOf(repo: Path, source: String): Path =
    if (Paths.get(source).isAbsolute) Paths.get(source) else repo.resolve(source)
}
