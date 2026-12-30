package ratchets.bytecode

import ratchets.config.AbstractnessBase

/** COUPLING, MEASURED FROM THE COMPILER'S RECORD (`sbt couplingReport`, bin/coupling-report): the production code's
  * class graph -- every top-level class of a module's `src/main`, and the class->class dependencies Zinc records
  * between them (a name used, a type inferred, a parent, an implicit; `project/CouplingAnalysis.scala` reads them) --
  * folded into the numbers the coupling ratchet (bin/coupling_ratchet.py) holds every change to:
  *
  *   - MODULES: the cross-module edges, weighted by the class->class references across them;
  *   - PACKAGES (a class's package cut by [[packageDepth]]: `org.example.api.invoices`): afferent coupling Ca (the
  *     classes outside the package depending on one inside), efferent coupling Ce (the classes outside it that its
  *     classes depend on; and, held by the ratchet, the outside PACKAGES they depend on -- splitting a trait into
  *     roles, which raises the class count without a new dependency, leaves it), instability I = Ce / (Ca + Ce),
  *     abstractness A (traits and abstract classes / all its types) and the distance from the main sequence D = |A + I -
  *     1|; and the package CYCLES, the strongly connected components of the package graph, with every package edge
  *     inside one (its weight, and the class references that make it);
  *   - CLASSES: fan-in and fan-out (distinct production classes referencing it / referenced by it);
  *   - SPLIT PACKAGES: a (full) package whose classes live in two or more modules.
  *
  * A nested class counts as its top-level class (`Outer.Inner` is `Outer`): a class's own pieces are no coupling. Two
  * top-level classes of ONE source file are two classes: Zinc records no dependency between them (its compiler bridge
  * drops a dependency on the source being compiled), so their uses of each other are read from their class files
  * ([[sameFileEdges]], project/ClassReferences.scala) -- moving a collaborator into a class's file lowers no fan-out.
  * And Zinc charges every import of a file to the file's LAST top-level class ([[importOwner]]), on top of each real
  * use: that class keeps only the dependencies its class files confirm or no other class of the file accounts for
  * ([[withoutImportCharge]]) -- a helper class appended to a file inherits none of the file's imports.
  *
  * A consumer compiles it into a module of its own, so it is written to pass the strict flags of the build
  * (jvm/build.sbt `consumerStrictness`).
  */
object Coupling {

  /** A top-level production class: its name, its module, whether it is a trait or an abstract class. */
  final case class Type(name: String, module: String, isAbstract: Boolean)

  /** The graph: every type, the dependencies between them (`from` uses `to`; both types' names), the types that are
    * DATA ([[Collaborators]]: no coupling to depend on), why each other type is a collaborator, and each type's
    * supertypes among the types ([[supertypeClosure]]).
    */
  final case class Graph(
      types: Seq[Type],
      edges: Set[(String, String)],
      data: Set[String] = Set.empty,
      collaboratorWhy: Map[String, String] = Map.empty,
      coupledEdges: Option[Set[(String, String)]] = None,
      supertypes: Map[String, Set[String]] = Map.empty,
      units: Set[String] = Set.empty,
      rootPackage: String = "",
      abstractness: AbstractnessBase = AbstractnessBase.Types) {
    val byName: Map[String, Type] = types.map(t => t.name -> t).toMap

    /** A class's package as this graph measures it ([[Coupling.packageOf]] over `units`, the deeper packages measured
      * on their own: [[Layers.units]]).
      */
    def packageOf(name: String): String = Coupling.packageOf(name, units, rootPackage)

    /** The edges between two distinct known types. */
    val known: Set[(String, String)] = edges.filter { case (from, to) =>
      from != to && byName.contains(from) && byName.contains(to)
    }

    /** The known edges into a COLLABORATOR: what a class's fan-out and fan-in count -- `coupledEdges` when measured
      * ([[Collaborators.coupledEdges]]: a use of a nested type judged by that type), else every edge into a type not in
      * `data`. Cycles, layers, module edges and a package's Ca, Ce and D read every known edge: a data type's users do
      * make its package harder to change (a field renamed breaks them), and Ca/Ce over collaborators alone, against an
      * abstractness over every type, puts packages past the distance limit that depend only on data.
      */
    val coupled: Set[(String, String)] =
      coupledEdges.fold(known.filterNot { case (_, to) => data(to) })(known.intersect)
  }

  /** A class's full package: its name less the last segment (`<root>` for none). */
  def fullPackageOf(name: String): String = {
    val i = name.lastIndexOf('.'); if (i < 0) "<root>" else name.substring(0, i)
  }

  /** How many segments of a full package the report keeps ([[packageOf]]): under the organisation's `root` package (a
    * row of the consumer's measure rules: every package of the organisation is under it, so it is no part of the cut)
    * the root and the two segments after it (root `org.example`: `org.example.api.invoices`, `org.example.common.config`:
    * a service or library, and its area), any other package -- a library's package we add to -- its top two. No root:
    * every package's top two.
    */
  def packageDepth(full: String, root: String): Int =
    if (root.nonEmpty && (full == root || full.startsWith(root + "."))) root.count(_ == '.') + 3 else 2

  /** A class's package as the report groups it: the longest of `units` (deeper packages measured on their own,
    * [[Layers.units]]) that is its full package or holds it, else the full package cut to [[packageDepth]] segments --
    * with root `org.example`, `org.example.api.invoices.links.Link` is in `org.example.api.invoices.links` when that is a
    * unit, in `org.example.api.invoices` when it is not.
    */
  def packageOf(name: String, units: Set[String] = Set.empty, root: String = ""): String = {
    val full = fullPackageOf(name)
    val unit = units.toSeq.filter(u => full == u || full.startsWith(u + ".")).sortBy(-_.length).headOption
    if (full == "<root>") full else unit.getOrElse(full.split('.').take(packageDepth(full, root)).mkString("."))
  }

  /** A class's name without the `$` Zinc records a member of an object under (`a.Client$.Page` is `a.Client.Page`): an
    * object and its class are one type.
    */
  def normalize(name: String): String = name.split('.').map(_.stripSuffix("$")).mkString(".")

  /** The top-level class of each name in `names` (one source's classes, normalized): a name whose prefix is another of
    * them is nested.
    */
  def topLevel(names: Set[String]): Map[String, String] = {
    def outer(name: String): String = {
      val i = name.lastIndexOf('.')
      if (i < 0) name else { val prefix = name.substring(0, i); if (names(prefix)) outer(prefix) else name }
    }
    names.map(n => n -> outer(n)).toMap
  }

  /** The top-level class a compiled class (a binary name: `a.Outer$Inner`, `a.Outer$`) folds into, given one source's
    * binary names and their top-level classes: its own entry, else -- a local or an anonymous class (`a.Outer$$anon$1`,
    * `a.Outer$Local$1`) -- the nearest enclosing one, cut at each `$` from the right. None: not one of the source's.
    */
  def foldBinary(binary: String, tops: Map[String, String]): Option[String] = {
    var name = binary
    while (!tops.contains(name) && name.lastIndexOf('$') > 0) name = name.substring(0, name.lastIndexOf('$'))
    tops.get(name)
  }

  /** The dependencies between the top-level classes of ONE source file, which Zinc does not record: each compiled
    * class's uses (ClassReferences, its class file) folded as Zinc's record is -- a nested, companion, anonymous or
    * local class into its top-level class --, the self-edges dropped. `tops`: the source's binary names -> top-level
    * classes.
    */
  def sameFileEdges(compiled: Seq[ClassReferences.Compiled], tops: Map[String, String]): Set[(String, String)] =
    classFileUses(compiled, tops, Map.empty).toSeq.flatMap { case (from, uses) => uses.map(from -> _) }.toSet

  /** The top-level classes each top-level class of ONE source uses, read from its class files (ClassReferences) and
    * folded as Zinc's record is: `tops` folds the source's own binary names, `others` every other production binary
    * name (a name neither folds -- a library class -- is left out), the self-uses dropped.
    */
  def classFileUses(
      compiled: Seq[ClassReferences.Compiled],
      tops: Map[String, String],
      others: Map[String, String]): Map[String, Set[String]] =
    compiled
      .flatMap { c =>
        foldBinary(c.name, tops).toSeq.flatMap(from =>
          c.uses.toSeq.flatMap(u => foldBinary(u, tops).orElse(foldBinary(u, others))).filter(_ != from).map(from -> _))
      }
      .groupBy(_._1)
      .map { case (from, uses) => from -> uses.map(_._2).toSet }

  private val TopLevelDefinition =
    """(?m)^(?:@\w+(?:\([^)\n]*\))?\s+)*(?:(?:final|sealed|abstract|case|implicit|open|transparent|private(?:\[\w+\])?|protected(?:\[\w+\])?)\s+)*(?:class|trait|object|enum)\s+(\w+)""".r

  /** The class Zinc charges a source's imports to. Scala 3's dependency extraction charges a dependency outside every
    * class -- a top-level import's -- to the LAST top-level definition of the file (`firstClassOrModule`, which folds
    * the tree keeping the last one it meets): the top-level definitions' wrapper `<file>$package` when the source has
    * one (the compiler appends it after every class), else the last class, trait, object or enum the source text
    * defines at its first column. `tops`: the source's top-level classes. None: the text defines none of them there.
    */
  def importOwner(source: String, tops: Set[String]): Option[String] =
    tops.find(_.endsWith("$package")).orElse {
      TopLevelDefinition
        .findAllMatchIn(source)
        .map(_.group(1))
        .toSeq
        .lastOption
        .flatMap(simple => tops.find(t => t == simple || t.endsWith("." + simple)))
    }

  /** Zinc's edges with one source's import charge taken off. Zinc charges every import of the file to its
    * [[importOwner]], so an edge of the owner's is the import's, not a use of it, when the owner's own class files do
    * not use the class (`confirmed`: [[classFileUses]] of it) and another of the file's top-level classes (`classes`)
    * is recorded using it -- the import's real user (an unused import fails the build, so every import has one). The
    * owner's edges its class files confirm, or no other class of the file accounts for, stay; so does every other edge.
    */
  def withoutImportCharge(
      zinc: Set[(String, String)],
      owner: String,
      confirmed: Set[String],
      classes: Set[String]): Set[(String, String)] = {
    val usedByOthers: Set[String] = zinc.collect { case (from, to) if from != owner && classes(from) => to }
    zinc.filterNot { case (from, to) => from == owner && !confirmed(to) && usedByOthers(to) }
  }


  // ── modules ──

  /** Cross-module edges: (from module, to module) -> the class->class references across them. `foundations`: the
    * modules a consumer names as its stable foundation ([[Exemptions.moduleFoundations]]): an edge into one is the
    * dependency the stable-dependencies principle asks for, so it is no module-edge row. A name that is no module of the
    * graph is an error: a row naming nothing is a typo or a stale row.
    */
  def moduleEdges(g: Graph, foundations: Set[String] = Set.empty): Map[(String, String), Int] = {
    val unknown = foundations -- g.types.map(_.module).toSet
    if (unknown.nonEmpty)
      throw new IllegalArgumentException(
        s"coupling-exemptions.tsv: `module-foundation` rows name no module of the code: ${unknown.toSeq.sorted.mkString(", ")}")
    g.known.toSeq
      .map { case (from, to) => (g.byName(from).module, g.byName(to).module) }
      .filter { case (a, b) => a != b && !foundations(b) }
      .groupBy(identity)
      .map { case (k, v) => k -> v.size }
  }

  // ── packages ──

  /** One package's numbers: `abstracts` the abstract types A counts and `abstractnessBase` the types it is taken over
    * ([[AbstractnessBase]]); `types` is every type (the distance-min-types gate reads it).
    */
  final case class PackageStats(
      name: String,
      types: Int,
      abstracts: Int,
      ca: Int,
      ce: Int,
      cePackages: Int,
      modules: Seq[String],
      abstractnessBase: Int) {
    def instability: Double = if (ca + ce == 0) 0.0 else ce.toDouble / (ca + ce)
    def abstractness: Double = if (abstractnessBase == 0) 0.0 else abstracts.toDouble / abstractnessBase
    def distance: Double = math.abs(abstractness + instability - 1)
  }

  /** Every package's numbers. `isRoot`: the composition roots ([[Exemptions.isRoot]]), which count toward no package's
    * types, Ca, Ce or D: a root depends on everything by design, so splitting one into area modules would otherwise
    * raise the Ca, and so the D, of every concrete package the modules use, with no new dependency. Cycles, layers and
    * module edges still read every edge, roots' included.
    *
    * `ceFoundations`: the packages the consumer names as its stable foundation ([[Exemptions.ceFoundations]]): a package's
    * `cePackages` (the Ce the `ce` rows hold) leaves them out, a dependency on a foundation being the dependency the
    * stable-dependencies principle asks for. Only `cePackages` reads it: `ce` (class references, and so I and D) and Ca
    * count every package. A name that is no package of the graph is an error: a row naming nothing is a typo or a stale row.
    */
  def packages(
      g: Graph,
      isRoot: String => Boolean = _ => false,
      ceFoundations: Set[String] = Set.empty): Seq[PackageStats] = {
    val pkg = g.types.map(t => t.name -> g.packageOf(t.name)).toMap
    requireKnownPackages(ceFoundations, pkg.values.toSet)
    val roots = g.types.map(_.name).filter(isRoot).toSet // asked once a type, not twice an edge
    val cross = g.known.toSeq.filter { case (from, to) => pkg(from) != pkg(to) && !roots(from) && !roots(to) }
    val ce = cross.groupBy { case (from, _) => pkg(from) }.map { case (p, es) => p -> es.map(_._2).toSet.size }
    val ca = cross.groupBy { case (_, to) => pkg(to) }.map { case (p, es) => p -> es.map(_._1).toSet.size }
    val cePackages =
      cross.groupBy { case (from, _) => pkg(from) }.map { case (p, es) =>
        p -> es.map(e => pkg(e._2)).toSet.filterNot(ceFoundations).size
      }
    g.types
      .filterNot(t => roots(t.name))
      .groupBy(t => pkg(t.name))
      .toSeq
      .map { case (p, ts) =>
        val counted = abstractnessTypes(g, ts)
        PackageStats(
          p,
          ts.size,
          counted.count(_.isAbstract),
          ca.getOrElse(p, 0),
          ce.getOrElse(p, 0),
          cePackages.getOrElse(p, 0),
          ts.map(_.module).distinct.sorted,
          counted.size)
      }
      .sortBy(_.name)
  }

  private def requireKnownPackages(ceFoundations: Set[String], known: Set[String]): Unit = {
    val unknown = ceFoundations -- known
    if (unknown.nonEmpty)
      throw new IllegalArgumentException(
        s"coupling-exemptions.tsv: `ce-foundation` rows name no package of the code: ${unknown.toSeq.sorted.mkString(", ")}")
  }

  /** The types of a package its abstractness is counted over ([[AbstractnessBase]]). */
  private def abstractnessTypes(g: Graph, ts: Seq[Type]): Seq[Type] = g.abstractness match {
    case AbstractnessBase.Types         => ts
    case AbstractnessBase.Collaborators => ts.filterNot(t => g.data(t.name))
  }

  /** Package edges: (from package, to package) -> the class->class references making it. */
  def packageEdges(g: Graph): Map[(String, String), Seq[(String, String)]] =
    g.known.toSeq
      .map { case e @ (from, to) => (g.packageOf(from), g.packageOf(to)) -> e }
      .filter { case ((a, b), _) => a != b }
      .groupBy(_._1)
      .map { case (k, v) => k -> v.map(_._2).sorted }

  /** Every class->class dependency, one `<from package>-><to package><TAB><from class>-><to class>` line each (a
    * package's own, `p->p`, too: what a move out of it must take along), sorted: the evidence behind the rows
    * (bin/coupling-report --out keeps it as edges.tsv; the ratchet names a refused edge's references from it).
    */
  def edgeRows(g: Graph): Seq[String] =
    g.known.toSeq.map { case (x, y) => s"${g.packageOf(x)}->${g.packageOf(y)}\t$x->$y" }.sorted

  /** Every class's held fan-out ([[heldTargets]]), one `<class><TAB><fan-out><TAB><target>,<target>...` line each,
    * sorted: what a `Coupling: split of <X>` claim holds -- each piece's count, and the union of what the pieces and
    * X's remainder reference -- when a piece, or what X keeps, is at or below the limit and so has no baseline row
    * (bin/coupling_ratchet.py's `--fanouts`; `--update` records each frozen class's targets as its reference set).
    */
  def fanOutRows(g: Graph, exemptions: Exemptions): Seq[String] =
    heldTargets(g, exemptions).toSeq.sortBy(_._1).map { case (c, ts) =>
      s"$c\t${ts.size}\t${ts.toSeq.sorted.mkString(",")}"
    }

  /** Every named type's verdict (a nested type's too, an object's as `X$`), one
    * `<type><TAB>data|collaborator<TAB><why>` line each, sorted: what a dependency on it costs a class's fan-out
    * ([[Collaborators]]; bin/coupling-report --out keeps it as collaborators.tsv).
    */
  def collaboratorRows(g: Graph): Seq[String] =
    (if (g.data.isEmpty && g.collaboratorWhy.isEmpty) g.types.map(_.name)
     else (g.data ++ g.collaboratorWhy.keys).toSeq).distinct.sorted
      .map(t => if (g.data(t)) s"$t\tdata\t" else s"$t\tcollaborator\t${g.collaboratorWhy.getOrElse(t, "")}")

  /** The strongly connected components of a directed graph with two or more nodes (Tarjan), each sorted, sorted. */
  def components(nodes: Seq[String], edges: Set[(String, String)]): Seq[Seq[String]] =
    new StrongComponents(nodes, edges).components

  /** A package cycle: its packages, and every package edge inside it with the class references making it. */
  final case class Cycle(packages: Seq[String], edges: Seq[((String, String), Seq[(String, String)])])

  def cycles(g: Graph): Seq[Cycle] = {
    val edges = packageEdges(g)
    components(packages(g).map(_.name), edges.keySet).map { members =>
      val in = members.toSet
      Cycle(
        members,
        edges.toSeq.filter { case ((a, b), _) => in(a) && in(b) }.sortBy { case ((a, b), refs) => (refs.size, a, b) })
    }
  }

  // ── layers ──

  /** The package edges the layering forbids, with the class references making each: an edge into a higher layer that no
    * `allow` row names, and (as `<package>->?`) every package no `layer` row names.
    */
  def layerViolations(g: Graph, layers: Layers): Seq[((String, String), Seq[(String, String)])] = {
    def up(a: String, b: String): Boolean = {
      val from: Option[Int] = layers.layerOf(a)
      val to: Option[Int] = layers.layerOf(b)
      from.zip(to).exists { case (f, t) => t > f } && !layers.allowed((a, b))
    }
    forbiddenEdges(g, packages(g).map(_.name).filter(p => layers.layerOf(p).isEmpty), up)
  }

  /** The edges `up` forbids with the class references making each, and each of `unplaced` as `<package>-><?>`, sorted. */
  private def forbiddenEdges(
      g: Graph,
      unplaced: Seq[String],
      up: (String, String) => Boolean): Seq[((String, String), Seq[(String, String)])] = {
    val missing = unplaced.map(p => ((p, "?"), Seq.empty[(String, String)]))
    val upward = packageEdges(g).toSeq.filter { case ((a, b), _) => up(a, b) }
    (missing ++ upward).sortBy { case ((a, b), _) => (a, b) }
  }

  /** The package edges the order inside a layer forbids, with the class references making each: inside an ordered
    * layer, an edge to a package of a higher rank that no `allow` row names, and (as `<package>->?`) every package of
    * it no `rank` row names.
    */
  def rankViolations(g: Graph, layers: Layers): Seq[((String, String), Seq[(String, String)])] = {
    def up(a: String, b: String): Boolean = {
      val (la, lb, ra, rb) = (layers.layerOf(a), layers.layerOf(b), layers.rankOf(a), layers.rankOf(b))
      la.isDefined && la == lb && ra.zip(rb).exists { case (x, y) => y > x } && !layers.allowed((a, b))
    }
    val unranked = packages(g).map(_.name).filter(p => layers.layerOf(p).exists(layers.ordered) && layers.rankOf(p).isEmpty)
    forbiddenEdges(g, unranked, up)
  }

  // ── classes ──

  /** Per class: (fan-in, fan-out) over distinct production classes, a dependency on a DATA type no coupling (fan-out
    * counts the collaborators a class uses; a data type's fan-in is 0).
    */
  def fans(g: Graph): Map[String, (Int, Int)] = {
    val out = g.coupled.groupBy(_._1).map { case (k, v) => k -> v.size }
    val in = g.coupled.groupBy(_._2).map { case (k, v) => k -> v.size }
    g.types.map(t => t.name -> ((in.getOrElse(t.name, 0), out.getOrElse(t.name, 0)))).toMap
  }

  /** Per class: its fan-out as the limit counts it -- every member of a declared contract the class is a user of
    * ([[Exemptions]]: `contract` / `member` rows) counted as ONE dependency, every other class as one each. With no
    * contract it is the plain fan-out of [[fans]].
    */
  def heldFanOut(g: Graph, exemptions: Exemptions): Map[String, Int] = heldTargets(g, exemptions).map { case (c, ts) =>
    c -> ts.size
  }

  /** Per class: what its held fan-out counts -- the COLLABORATORS it references (a data type none), a declared contract
    * it uses folded into one `contract:<name>`. A `Coupling: split of <X>` claim holds the pieces' union of these to
    * X's. A type's own supertypes are no collaborator of it, and a supertype of another collaborator it uses is that
    * same collaborator ([[withoutSupertypes]]: segregating an interface out of a class costs its users nothing).
    */
  def heldTargets(g: Graph, exemptions: Exemptions): Map[String, Set[String]] = {
    val out = g.coupled.groupBy(_._1).map { case (k, v) => k -> v.map(_._2) }
    g.types.map { t =>
      val contracts = exemptions.contractsOf(t.name)
      t.name -> withoutSupertypes(t.name, out.getOrElse(t.name, Set.empty[String]), g.supertypes)
        .map(to => contracts.find(_._2(to)).fold(to)(c => "contract:" + c._1))
    }.toMap
  }

  /** `targets` of `from` less `from`'s own supertypes and every supertype of another target: a class depending on
    * `PaymentLinkServiceImpl` and on `PaymentLinkService`, the interface it implements, depends on ONE collaborator (it
    * hands the implementation on as its interface), and `PaymentLinkServiceImpl` implementing `PaymentLinkService` is
    * no dependency of its own. `supertypes`: each type's supertypes among the production types, transitively.
    */
  def withoutSupertypes(from: String, targets: Set[String], supertypes: Map[String, Set[String]]): Set[String] = {
    val own = supertypes.getOrElse(from, Set.empty[String])
    val implied = targets.flatMap(t => supertypes.getOrElse(t, Set.empty[String]))
    targets.filterNot(t => own(t) || implied(t))
  }

  /** Each type's supertypes among the production types, transitively (`direct`: each type's own parents). */
  def supertypeClosure(direct: Map[String, Set[String]]): Map[String, Set[String]] = {
    def up(t: String, seen: Set[String]): Set[String] =
      direct.getOrElse(t, Set.empty[String]).filterNot(seen).flatMap(p => up(p, seen + p) + p)
    direct.keys.map(t => t -> (up(t, Set(t)) - t)).toMap
  }


  /** Split packages: a full package whose classes live in 2+ modules -> (module, class count) per module. */
  def splitPackages(g: Graph): Seq[(String, Seq[(String, Int)])] =
    g.types
      .groupBy(t => fullPackageOf(t.name))
      .toSeq
      .map { case (p, ts) =>
        p -> ts.groupBy(_.module).toSeq.map { case (m, in) => m -> in.size }.sortBy(_._1)
      }
      .filter(_._2.size > 1)
      .sortBy(_._1)

  // ── the baseline ──

  /** The fan-out above which a class needs a row of its own: a frozen baseline row (it may only fall) or an exemption.
    */
  val DefaultFanOutLimit: Int = 9

  /** How fan-out is measured, held as a limit row so a measurement fix re-takes the frozen rows (coupling_ratchet.py's
    * `refrozen`, with its `Coupling:` trailer): 1 (2026-11-20), only COLLABORATORS counted ([[Collaborators]], a nested
    * type judged by itself), a class's uses of its own file's top-level classes counted ([[sameFileEdges]]), a file's
    * imports charged to the classes using them ([[withoutImportCharge]]). Raise it with any change to what counts.
    */
  val FanOutMeasure: Int = 1

  /** How a package is measured, held as a limit row so a measurement fix re-takes the frozen distance rows (keeping
    * their ceilings): 1 (2026-11-20), [[packageDepth]] segments, a deeper package with a layer-table row of its own
    * measured apart ([[Layers.units]]); 2 (2026-11-20), the composition roots (`root` exemption rows) counted toward no
    * package's types, Ca, Ce or D ([[packages]]).
    */
  val PackageMeasure: Int = 2

  /** The outside packages a package with no row may depend on. */
  val DefaultNewPackageCeLimit: Int = 8

  /** The distance from the main sequence, in hundredths, above which a package needs a frozen row or an exemption. */
  val DefaultDistanceLimit: Int = 20

  /** The types a package needs before its distance is held: a smaller one's D swings on one class. */
  val DefaultDistanceMinTypes: Int = 8

  /** A package's distance D in hundredths, as the baseline holds it. */
  def hundredths(d: Double): Int = math.round(d * 100).toInt
}
