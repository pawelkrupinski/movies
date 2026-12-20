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

  /** The graph, and what the data rules measure over it (project/DataCoupling.scala), from one reading of the class
    * files: each source's written code is read beside them and let go with it, so the heap never holds both for the
    * whole tree.
    */
  def graph(
      repo: Path,
      all: Seq[ExportedModule],
      rules: MeasureRules,
      infrastructure: Set[String] = Set.empty): (Coupling.Graph, DataCoupling.Measured) = {
    // class -> its top-level class, and top-level class -> (module, abstract), for production sources only
    val topOf = scala.collection.mutable.Map.empty[String, String]
    val types = Seq.newBuilder[Coupling.Type]
    val shared = Seq.newBuilder[SharedSource]
    val compiledAll = Seq.newBuilder[ClassReferences.Compiled]
    val shapes = Seq.newBuilder[DataCoupling.SourceShape]
    productionSources(all).foreach { source =>
      import source.{unit => a, names, tops}
      names.foreach(n => topOf(n) = tops(Coupling.normalize(n)))
      // a type is abstract when its recorded API says so, under its own name or its object's
      tops.values.toSeq.distinct.foreach { t =>
        types += Coupling.Type(t, source.module, names.exists(n => Coupling.normalize(n) == t && a.abstractClasses(n)))
      }
      val branching = read(a, source.file)
      val text = new String(Files.readAllBytes(pathOf(repo, source.file)), "UTF-8")
      shapes += shapeOf(source, branching, new WrittenCode.Source(text, isJava = source.file.endsWith(".java")))
      val compiled = branching.map(_.withoutBodies)
      compiledAll ++= compiled
      if (tops.values.toSet.size > 1) {
        val binaries = names
          .flatMap(n => a.binariesOf.getOrElse(n, Nil).map(_ -> tops(Coupling.normalize(n))))
          .toMap
        shared += SharedSource(binaries, compiled, text)
      }
    }
    val sourceNameOf: Map[String, String] = binarySources(all)
    val topOfBinary: Map[String, String] = sourceNameOf.collect {
      case (binary, name) if topOf.contains(name) => binary -> topOf(name)
    }
    val raw = all
      .flatMap { a =>
        a.internalDependencies ++
          a.externalDependencies.map { case (from, to) => from -> sourceNameOf.getOrElse(to, to) }
      }
      .filter { case (from, to) => topOf.contains(from) && topOf.contains(to) && topOf(from) != topOf(to) }
    val zinc = raw.map { case (from, to) => topOf(from) -> topOf(to) }.toSet
    // the named types (a nested one too: `Outer.Row`) each edge's target side is, as Zinc records them
    val zincUses: Map[(String, String), Set[String]] =
      raw.groupBy { case (from, to) => (topOf(from), topOf(to)) }.map { case (k, v) =>
        k -> v.map(e => Coupling.normalize(e._2)).toSet
      }
    val sources = shared.result()
    val edges = sources.foldLeft(zinc) { (edges, s) =>
      Coupling.importOwner(s.text, s.tops.values.toSet).fold(edges) { owner =>
        Coupling.withoutImportCharge(
          edges,
          owner,
          Coupling.classFileUses(s.compiled, s.tops, topOfBinary).getOrElse(owner, Set.empty),
          s.tops.values.toSet)
      }
    }
    // DATA OR COLLABORATOR, judged per named type -- a nested one by itself, an object apart from its companion class: a
    // binary name's named type (a local or anonymous class folds into its enclosing one), and each one's top-level type
    val compiled = compiledAll.result()
    val unitOfBinary: Map[String, String] = sourceNameOf.collect {
      case (binary, name) if topOf.contains(name) => binary -> Coupling.Collaborators.unitOf(binary, name)
    }
    val topOfUnit: Map[String, String] = sourceNameOf.collect {
      case (binary, name) if topOf.contains(name) => Coupling.Collaborators.unitOf(binary, name) -> topOf(name)
    }
    val unitOf: String => Option[String] = Coupling.foldBinary(_, unitOfBinary)
    val reasons = Coupling.Collaborators.classify(compiled, unitOf, rules.knowledge, infrastructure)
    val classFileUses: Map[String, Set[String]] = compiled
      .flatMap(c => Coupling.foldBinary(c.name, topOfBinary).map(_ -> c.uses.flatMap(u => unitOf(u).toSeq)))
      .groupBy(_._1)
      .map { case (k, v) => k -> v.flatMap(_._2).toSet }
    val typed = types.result().sortBy(_.name)
    val graphEdges = edges ++ sources.flatMap(s => Coupling.sameFileEdges(s.compiled, s.tops))
    val topOfNamed: String => String = u => topOfUnit.getOrElse(u, u)
    def coupledBy(collaborator: String => Boolean): Set[(String, String)] =
      Coupling.Collaborators.coupledEdges(graphEdges, classFileUses, zincUses, topOfNamed, collaborator)
    // each top-level type's own parents (its class's and its object's, not a nested class's), as top-level types
    val parents: Map[String, Set[String]] = compiled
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
    val graph = Coupling.Graph(
      typed,
      graphEdges,
      Coupling.Collaborators.data(topOfUnit.keys.toSeq, reasons),
      reasons,
      Some(coupledBy(reasons.contains)),
      Coupling.supertypeClosure(parents),
      rootPackage = rules.root,
      abstractness = rules.abstractness
    )
    (graph, DataCoupling.measure(graph, shapes.result(), coupledBy, topOfNamed, infrastructure))
  }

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
    val sources = productionSources(all)
    val topOf: Map[String, String] =
      sources.flatMap(source => source.names.map(n => n -> source.tops(Coupling.normalize(n)))).toMap
    val topOfBinary = binarySources(all).collect {
      case (binary, name) if topOf.contains(name) => binary -> topOf(name)
    }
    val files = sources
      .filter(_.tops.values.exists(tops))
      .flatMap(source => read(source.unit, source.file))
      .flatMap(c => Coupling.foldBinary(c.name, topOfBinary).filter(tops).map(_ -> c))
    (files.groupBy(_._1).map { case (k, v) => k -> v.map(_._2) }, topOfBinary)
  }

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
      .map(p => ClassReferences.read(Files.readAllBytes(Paths.get(p))))

  /** A source path as the export records it: from the repository root, or absolute for a source outside it. */
  def pathOf(repo: Path, source: String): Path =
    if (Paths.get(source).isAbsolute) Paths.get(source) else repo.resolve(source)
}
