package ratchets.bytecode

/** THE CLASS CYCLES OF ONE PACKAGE (bin/class-cycles, `sbt couplingClassCycles`): before a package is split, which of
  * its classes cannot be pulled apart -- the strongly connected components of the class graph inside it and its
  * sub-packages ([[Coupling.components]] over the coupling report's own graph, every known edge, a data type's too: the
  * package cycles a split would make read the same edges) -- and, for a proposed order of groups of its classes (bottom
  * up), every class edge pointing UP that order: what the split must cut first.
  *
  * Ported from the earlier standalone tool.
  */
object ClassCycles {

  /** The classes of `pkg` and of its sub-packages, and the known edges between two of them. */
  def within(g: Coupling.Graph, pkg: String): (Seq[String], Set[(String, String)]) = {
    def inside(name: String): Boolean = name.startsWith(pkg + ".")
    (g.types.map(_.name).filter(inside).sorted, g.known.filter { case (a, b) => inside(a) && inside(b) })
  }

  /** A proposed order over groups of a package's classes, bottom (first) up: `groups` in order, and each class's group
    * -- the first whose patterns match it (a class name, full or relative to the package, `*` any run of characters:
    * `FooClient,Foo*Repo`, `*Service`, `sweep.*`). A class no group matches stands outside the order.
    */
  final case class Order(groups: Seq[(String, Seq[String])]) {
    def groupOf(pkg: String, name: String): Option[String] =
      groups
        .find(
          _._2.exists(p => Coupling.Exemptions.matches(p, name) || Coupling.Exemptions.matches(pkg + "." + p, name)))
        .map(_._1)
    def rankOf(group: String): Int = groups.indexWhere(_._1 == group)
  }

  object Order {

    /** `a<b<c`, each group a comma-separated list of patterns and named by them (`*Repo,*Codec<*Service<*`). */
    def inline(spec: String): Order =
      Order(
        spec
          .split('<')
          .map(_.trim)
          .filter(_.nonEmpty)
          .map(g => g -> g.split(',').map(_.trim).filter(_.nonEmpty).toSeq)
          .toSeq)

    /** A table of `<class><TAB><group>` rows (`#` lines and blank ones comments), the groups ordered bottom up by their
      * number when every group is one, else by their first row.
      */
    def table(lines: Seq[String]): Order = {
      val rows = lines.filterNot(l => l.trim.isEmpty || l.startsWith("#")).map { l =>
        val cols = l.split("\t", -1)
        if (cols.length < 2 || cols(0).trim.isEmpty || cols(1).trim.isEmpty)
          throw new IllegalArgumentException(s"not `<class><TAB><group>`: $l")
        (cols(0).trim, cols(1).trim)
      }
      val names = rows.map(_._2).distinct
      val ordered = if (names.nonEmpty && names.forall(_.forall(_.isDigit))) names.sortBy(_.toInt) else names
      Order(ordered.map(n => n -> rows.collect { case (c, `n`) => c }))
    }
  }

  /** Every class edge from a group to a higher one, by group pair (lower group first), each with its class references.
    */
  def upward(g: Coupling.Graph, pkg: String, order: Order): Seq[((String, String), Seq[(String, String)])] = {
    val (nodes, edges) = within(g, pkg)
    val group: Map[String, String] = nodes.flatMap(c => order.groupOf(pkg, c).map(c -> _)).toMap
    edges.toSeq
      .collect {
        case (a, b) if group.contains(a) && group.contains(b) && order.rankOf(group(b)) > order.rankOf(group(a)) =>
          (group(a), group(b)) -> (a, b)
      }
      .groupBy(_._1)
      .toSeq
      .map { case (k, v) => k -> v.map(_._2).sorted }
      .sortBy { case ((a, b), _) => (order.rankOf(a), order.rankOf(b)) }
  }

  private def short(pkg: String)(name: String): String = name.stripPrefix(pkg + ".")

  /** The markdown report: the package's components, then (given an order) each group's classes and the upward edges.
    * Refuses (IllegalArgumentException, the task's exit 2) a package holding no class -- a typo measures nothing -- and
    * an order with a group that matches no class.
    */
  def report(g: Coupling.Graph, pkg: String, order: Option[Order]): String = {
    val (nodes, edges) = within(g, pkg)
    if (nodes.isEmpty) throw new IllegalArgumentException(s"no production class is in `$pkg` or below it")
    val components = Coupling.components(nodes, edges).sortBy(c => (-c.size, c.min))
    (componentLines(pkg, nodes.size, edges.size, components) ++ order.toSeq.flatMap(orderLines(g, pkg, nodes, _)))
      .mkString("\n") + "\n"
  }

  private def componentLines(pkg: String, classes: Int, edges: Int, components: Seq[Seq[String]]): Seq[String] =
    Seq(
      s"# Class cycles in `$pkg`",
      "",
      s"$classes classes, $edges class->class edges between them (the coupling report's graph, every edge).",
      "",
      s"## Strongly connected components of 2+ classes (${components.size}${components.headOption.fold("")(c =>
          s"; largest ${c.size}")})",
      ""
    ) ++ (if (components.isEmpty) Seq("None: the classes can be ordered as they stand.") else Nil) ++
      components.map(c => s"- ${c.size} classes: ${c.map(short(pkg)).mkString(" ")}")

  /** Each group's classes and the edges pointing up the order; refuses a group that matches no class of the package. */
  private def orderLines(g: Coupling.Graph, pkg: String, nodes: Seq[String], order: Order): Seq[String] = {
    val s = short(pkg)(_)
    val members = order.groups.map { case (name, _) => name -> nodes.filter(c => order.groupOf(pkg, c).contains(name)) }
    val empty = members.collect { case (name, Seq()) => name }
    if (empty.nonEmpty)
      throw new IllegalArgumentException(s"order group(s) matching no class of `$pkg`: ${empty.mkString(", ")}")
    val up = upward(g, pkg, order)
    val outside = nodes.filter(c => order.groupOf(pkg, c).isEmpty)
    Seq("", s"## Upward edges under ${order.groups.map(_._1).mkString(" < ")} (${up.map(_._2.size).sum})", "") ++
      members.map { case (name, classes) => s"- group `$name` (${classes.size}): ${classes.map(s).mkString(" ")}" } ++
      Seq(s"- outside the order (${outside.size}): ${outside.map(s).mkString(" ")}", "") ++
      (if (up.isEmpty) Seq("None: the order holds.") else Nil) ++
      up.flatMap { case ((a, b), refs) =>
        s"### `$a` -> `$b`: ${refs.size} references" +: refs.map { case (x, y) => s"- ${s(x)} -> ${s(y)}" }
      }
  }
}
