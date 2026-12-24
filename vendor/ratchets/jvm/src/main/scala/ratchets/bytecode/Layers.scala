package ratchets.bytecode

/** THE LAYERING (quality/baselines/coupling-layers.tsv, [[Layers.parse]]): every package's layer, bottom (0) up, the
  * order of the packages inside a layer (their ranks, bottom (0) up), and the few package edges allowed to point up
  * anyway, each with its why. A package may depend only on its own layer or one below, and inside an ORDERED layer
  * (one any `rank` row names) only on its own rank or a lower one; a package no row places is a violation too, so a
  * new package takes a place before it lands. With the package graph acyclic, the ranks are its order made explicit:
  * an edge that would close a cycle is an upward edge first, named with the direction allowed.
  */
final case class Layers(
    rows: Seq[(String, Int)],
    allowed: Set[(String, String)],
    ranks: Map[String, Int] = Map.empty,
    rootPackage: String = "",
    infrastructure: Set[String] = Set.empty) {

  /** A package's layer: the longest `prefix` row naming it (`org.example.api` names `org.example.api.invoices`),
    * None for none.
    */
  def layerOf(pkg: String): Option[Int] =
    rows
      .filter { case (prefix, _) => pkg == prefix || pkg.startsWith(prefix + ".") }
      .sortBy(-_._1.length)
      .headOption
      .map(_._2)

  /** A package's rank inside its layer: its own `rank` row (the package itself, never a prefix), None for none. */
  def rankOf(pkg: String): Option[Int] = ranks.get(pkg)

  /** Whether `layer` orders its packages: some `rank` row names a package of it. */
  def ordered(layer: Int): Boolean = ranks.keys.exists(p => layerOf(p).contains(layer))

  /** The packages deeper than [[packageDepth]] a row of their own names (`rank org.example.api.invoices.links`):
    * each is measured as a package of its own ([[packageOf]]), not as part of its parent.
    */
  def units: Set[String] = (rows.map(_._1) ++ ranks.keys).filter(p => p.split('.').length > Coupling.packageDepth(p, rootPackage)).toSet
}

object Layers {

  /** The table's rows: `layer<TAB><n><TAB><package prefix><TAB><why>`, `rank<TAB><n><TAB><package><TAB><why>` and
    * `allow<TAB><from>-><to><TAB><why>` and `infrastructure<TAB><package><TAB><why>` (a package of the repository's own
    * shared helpers the collaborator rules treat as the JDK's: [[Collaborators.infrastructureType]]; none by default);
    * `#` lines and blank lines are comments. A row of any other shape, an `allow` or `infrastructure`
    * without its why, a package ranked twice or a ranked package no `layer` row places is an error.
    */
  def parse(lines: Seq[String], rootPackage: String = ""): Layers = new LayerTableReader(rootPackage).read(lines)
}

