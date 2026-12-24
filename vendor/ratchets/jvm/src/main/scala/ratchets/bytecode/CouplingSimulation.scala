package ratchets.bytecode

import ratchets.config.TsvRows

/** A MOVE'S COUPLING, BEFORE THE MOVE (bin/coupling-report --simulate <moves.tsv>, `sbt couplingSimulate`): the
  * coupling report's own graph with classes moved to other packages -- or folded into another class, as its nested type
  * -- and layer-table rows added, measured by the report's own functions: each package's types, A, Ca, Ce, I and D
  * (composition roots counting toward none, as [[Coupling.packages]] measures them), the baseline rows that change (a
  * cycle edge, a layer or rank violation, a Ce, a distance, a fan-out), and every affected class's held fan-out. No
  * code changes: a split's numbers are known before its first edit.
  *
  * The moves file's rows (`#` lines and blank ones comments):
  * {{{
  *   <class or pattern><TAB><package>        the class (every class a `*` pattern names) moves to that package
  *   <class><TAB>into <class>                the class folds into the other one: its uses and its users become that
  *                                           class's, so its fan-out is the UNION of the two (the split rule's union)
  *   layer|rank|allow<TAB>...                a row of quality/baselines/coupling-layers.tsv's shape, added (a `rank` or
  *                                           `layer` row for a package or prefix the table names replaces its row)
  * }}}
  * A moved class keeps its module and its exemption rows (renamed with it). A move cannot express splitting a file or a
  * class: model a split as moves of the classes it leaves.
  *
  * Ported from the earlier standalone tool.
  */
object CouplingSimulation {
  import Coupling.{Graph, Layers}

  /** The moves file: each class's new full name (a move, or for a fold the class it folds into), and the layer rows
    * added.
    */
  final case class Moves(renames: Map[String, String], folds: Set[String], layerRows: Seq[String])

  private val LayerKinds = Set("layer", "rank", "allow")

  private def isLayerRow(cols: Seq[String]): Boolean = cols.headOption.exists(LayerKinds)

  object Moves {

    /** Refuses (IllegalArgumentException, the task's exit 2) a row of no known shape, a class or host no production
      * class is, a class moved twice, and a file that moves nothing and adds no row.
      */
    def parse(lines: Seq[String], g: Graph): Moves = {
      val rows = TsvRows.numbered(lines)
      val layerRows = rows.collect { case (cols, _) if isLayerRow(cols) => cols.mkString("\t") }
      val moves = rows.filterNot { case (cols, _) => isLayerRow(cols) }.flatMap { case (cols, n) => moveRow(cols, n, g) }
      val clash = moves.groupBy(_._1).collect { case (c, ms) if ms.map(_._2).distinct.size > 1 => c }
      if (clash.nonEmpty) throw new IllegalArgumentException(s"moves: ${clash.toSeq.sorted.mkString(", ")} moved twice")
      if (moves.isEmpty && layerRows.isEmpty)
        throw new IllegalArgumentException("moves: the file moves no class and adds no layer row: nothing to measure")
      Moves(moves.map(m => m._1 -> m._2).toMap, moves.collect { case (c, _, true) => c }.toSet, layerRows)
    }
  }

  /** One moves-file row's moves: (class, its new full name or the class it folds into, whether it folds). */
  private def moveRow(cols: Seq[String], n: Int, g: Graph): Seq[(String, String, Boolean)] = {
    if (cols.size != 2 || cols(0).trim.isEmpty || cols(1).trim.isEmpty)
      throw new IllegalArgumentException(
        s"moves line $n: not `<class><TAB><package>`, `<class><TAB>into <class>` or a layer-table row")
    val (pattern, to) = (cols(0).trim, cols(1).trim)
    val named = g.types
      .map(_.name)
      .filter(c => c == pattern || (pattern.contains("*") && Coupling.Exemptions.matches(pattern, c)))
    if (named.isEmpty) throw new IllegalArgumentException(s"moves line $n: no production class is `$pattern`")
    if (to.startsWith("into ")) {
      val host = to.stripPrefix("into ").trim
      if (!g.byName.contains(host))
        throw new IllegalArgumentException(s"moves line $n: no production class is `$host` to fold into")
      named.map(c => (c, host, true))
    } else named.map(c => (c, to + "." + c.substring(c.lastIndexOf('.') + 1), false))
  }

  /** `name` -- a top-level class, an object of one (`X$`) or a type nested in one (`X.Inner`) -- under its moved
    * class's new name (a fold's: nested in the class it folds into, `Host.X`), unchanged when its class does not move.
    */
  def renamed(moves: Moves)(name: String): String =
    moves.renames.keys
      .filter(c => name == c || name.startsWith(c + ".") || name.startsWith(c + "$"))
      .toSeq
      .sortBy(-_.length)
      .headOption
      .fold(name) { c =>
        val to =
          if (moves.folds(c)) renamed(moves)(moves.renames(c)) + "." + c.substring(c.lastIndexOf('.') + 1)
          else moves.renames(c)
        to + name.substring(c.length)
      }

  /** A top-level class's name after the moves: a folded one's is its host's. */
  def topOf(moves: Moves)(name: String): String =
    if (moves.folds(name)) renamed(moves)(moves.renames(name)) else renamed(moves)(name)

  /** The graph after the moves: every name renamed, a folded class's edges its host's (its own type gone: it is
    * nested).
    */
  def moved(g: Graph, moves: Moves): Graph = {
    val r: String => String = renamed(moves)
    val top: String => String = topOf(moves)
    def edges(es: Set[(String, String)]): Set[(String, String)] =
      es.map { case (a, b) => (top(a), top(b)) }.filter { case (a, b) => a != b }
    Graph(
      g.types.filterNot(t => moves.folds(t.name)).map(t => t.copy(name = r(t.name))),
      edges(g.edges),
      g.data.map(r),
      g.collaboratorWhy.map { case (k, v) => r(k) -> v },
      g.coupledEdges.map(edges),
      g.supertypes.toSeq.filterNot(e => moves.folds(e._1)).map { case (k, v) => top(k) -> (v.map(top) - top(k)) }.toMap,
      g.units,
      g.rootPackage
    )
  }

  /** The layer table with `rows` added: a `rank` row replaces the row ranking its package, a `layer` row the row of its
    * prefix.
    */
  def layered(table: Seq[String], rows: Seq[String], root: String): Layers = {
    def key(line: String): Option[(String, String)] = line.split("\t", -1).toSeq match {
      case Seq(kind, _, name, _*) if kind == "rank" || kind == "layer" => Some((kind, name))
      case _                                                           => None
    }
    val replaced = rows.flatMap(key).toSet
    Layers.parse(table.filterNot(l => key(l).exists(replaced)) ++ rows, root)
  }

  /** The exemptions with every moved class's rows renamed. */
  def exempted(e: Coupling.Exemptions, moves: Moves): Coupling.Exemptions =
    Coupling.Exemptions(
      e.rows.map(row => if (row.pattern.contains("*")) row else row.copy(pattern = renamed(moves)(row.pattern))))

  /** The simulation over `g` (its layer table `table`, its exemptions `e`): the graph, layers and exemptions before and
    * after.
    */
  final case class Simulated(
      before: Graph,
      after: Graph,
      layersBefore: Layers,
      layersAfter: Layers,
      exemptionsBefore: Coupling.Exemptions,
      exemptionsAfter: Coupling.Exemptions) {

    /** The ratchet's rows after the moves, in `couplingReport`'s shape: what bin/coupling_ratchet.py would compare. */
    def rowsAfter: Seq[String] = CouplingBaseline.baselineRows(after, layers = Some(layersAfter), exemptions = exemptionsAfter)
    def rowsBefore: Seq[String] =
      CouplingBaseline.baselineRows(before, layers = Some(layersBefore), exemptions = exemptionsBefore)
  }

  def simulate(g: Graph, table: Seq[String], e: Coupling.Exemptions, moves: Moves): Simulated = {
    val layersAfter = layered(table, moves.layerRows, g.rootPackage)
    Simulated(
      g.copy(units = Layers.parse(table, g.rootPackage).units),
      moved(g, moves).copy(units = layersAfter.units),
      Layers.parse(table, g.rootPackage),
      layersAfter,
      e,
      exempted(e, moves))
  }

  /** The markdown report of `moves` over `g` (its layer table `table`, its exemptions `e`). */
  def report(g: Graph, table: Seq[String], e: Coupling.Exemptions, moves: Moves): String = {
    val sim = simulate(g, table, e, moves)
    (headerLines(moves) ++ packageLines(sim, e, moves) ++ rowChangeLines(sim) ++ cycleLines(sim.after) ++
      affectedLines(sim, e, moves)).mkString("\n") + "\n"
  }

  private def headerLines(moves: Moves): Seq[String] =
    Seq(
      "# Coupling simulation",
      "",
      s"${moves.renames.size - moves.folds.size} classes moved, ${moves.folds.size} folded into another, " +
        s"${moves.layerRows.size} layer-table rows added. Measured by the coupling report's own functions over its graph; no code changed."
    )

  private def packagesOf(graph: Graph, e: Coupling.Exemptions): Map[String, Coupling.PackageStats] =
    Coupling.packages(graph, e.isRoot, e.ceFoundations).map(p => p.name -> p).toMap

  /** The table of packages whose numbers move: one a class left or entered, or any whose Ca, Ce or types changed. */
  private def packageLines(sim: Simulated, e: Coupling.Exemptions, moves: Moves): Seq[String] = {
    val (pb, pa) = (packagesOf(sim.before, e), packagesOf(sim.after, sim.exemptionsAfter))
    val touched = (moves.renames.keys.map(sim.before.packageOf) ++
      moves.renames.keys.map(c => sim.after.packageOf(renamed(moves)(c))) ++
      moves.layerRows.flatMap(_.split("\t", -1).lift(2))).toSet
    def shape(p: Option[Coupling.PackageStats]) = p.map(x => (x.types, x.ca, x.ce, x.abstracts))
    val changed = (pb.keySet ++ pa.keySet).toSeq.sorted.filter(p => touched(p) || shape(pb.get(p)) != shape(pa.get(p)))
    Seq("", "## Packages that change", "", "| package | types | abstract | Ca | Ce | Ce pkgs | I | A | D |", "|---|---|---|---|---|---|---|---|---|") ++
      changed.map { p =>
        def pair(f: Coupling.PackageStats => String): String = shown(pb.get(p).fold("-")(f), pa.get(p).fold("-")(f))
        s"| `$p` | ${pair(_.types.toString)} | ${pair(_.abstracts.toString)} | ${pair(_.ca.toString)} | " +
          s"${pair(_.ce.toString)} | ${pair(_.cePackages.toString)} | ${pair(x => CouplingBaseline.f2(x.instability))} | " +
          s"${pair(x => CouplingBaseline.f2(x.abstractness))} | ${pair(x => CouplingBaseline.f2(x.distance))} |"
      }
  }

  /** `before -> after`, or just the value when it did not change. */
  private def shown(before: String, after: String): String = if (before == after) after else s"$before -> $after"

  private def rowChangeLines(sim: Simulated): Seq[String] = {
    def keyed(rows: Seq[String]): Map[(String, String), String] =
      rows.filterNot(_.startsWith("limit\t")).map(_.split("\t", -1)).map(c => (c(0), c(1)) -> c(2)).toMap
    val (kb, ka) = (keyed(sim.rowsBefore), keyed(sim.rowsAfter))
    val rowChanges = (kb.keySet ++ ka.keySet).toSeq.sorted.collect {
      case k if kb.get(k) != ka.get(k) =>
        s"- `${k._1}` `${k._2}`: ${kb.getOrElse(k, "(none)")} -> ${ka.getOrElse(k, "(none)")}"
    }
    Seq(
      "",
      s"## Baseline rows that change (${rowChanges.size})",
      "",
      "The ratchet's rows (`kind key value`, limits aside) before -> after: a new `cycle-edge`, `layer-violation` or " +
        "`rank-violation` row is refused outright; a `ce` rise needs its trailer; a `distance` past its frozen row and " +
        "ceiling, or a new one, is refused.",
      ""
    ) ++ (if (rowChanges.isEmpty) Seq("None.") else Nil) ++ rowChanges
  }

  private def cycleLines(after: Graph): Seq[String] = {
    val cyclesAfter = Coupling.cycles(after)
    Seq("", s"## Package cycles after (${cyclesAfter.size})", "") ++ (if (cyclesAfter.isEmpty) Seq("None.") else Nil) ++
      cyclesAfter.map(c => s"- ${c.packages.size} packages: ${c.packages.map(p => s"`$p`").mkString(", ")}")
  }

  private def affectedLines(sim: Simulated, e: Coupling.Exemptions, moves: Moves): Seq[String] = {
    val eAfter = sim.exemptionsAfter
    val (fb, fa) = (Coupling.heldFanOut(sim.before, e), Coupling.heldFanOut(sim.after, eAfter))
    // the moved and folded classes, the classes they fold into, and any other class whose held fan-out moves
    val affected = (moves.renames.keys.toSeq ++ moves.folds.map(moves.renames) ++
      fb.keys.filter(c => fa.get(topOf(moves)(c)) != fb.get(c))).distinct.sorted
    Seq(
      "",
      "## Affected classes' fan-out (held: collaborators, a contract one, the union of a fold)",
      "",
      "| class | after | fan-out | limit |",
      "|---|---|---|---|") ++ affected.map { b =>
      val a = topOf(moves)(b)
      val (x, y) = (fb.get(b).fold("-")(_.toString), fa.get(a).fold("-")(_.toString))
      s"| `$b` | ${if (moves.folds(b)) s"(into `$a`)" else s"`$a`"} | ${shown(x, y)} | " +
        s"${eAfter.fanOutLimit(a, Coupling.DefaultFanOutLimit).fold("exempt")(_.toString)} |"
    }
  }
}
