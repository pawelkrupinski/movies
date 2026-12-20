package kinowo.build

/**
 * THE CLASS-NAME AND SAME-FILE HELPERS the build's own tools read (project/SameFileEdges.scala, project/DeadCode.scala):
 * a class's name without Zinc's `$`, the top-level class of a source's names, a compiled class folded into its top-level
 * class, and the class dependencies inside ONE source file, which Zinc does not record. The coupling measures themselves
 * are the shared ratchets library's (vendor/ratchets/jvm, `sbt couplingReport`).
 *
 * Compiled twice: into the build (Scala 2.12) and into common's tests (Scala 3, SameFileEdgesSpec) -- so it is written in
 * the syntax both accept.
 */
object Coupling {

  /** A class's name without the `$` Zinc records a member of an object under (`clients.TmdbClient$.Page` is
   *  `clients.TmdbClient.Page`): an object and its class are one type. */
  def normalize(name: String): String = name.split('.').map(_.stripSuffix("$")).mkString(".")

  /** The top-level class of each name in `names` (one source's classes, normalized): a name whose prefix is another of
   *  them is nested. */
  def topLevel(names: Set[String]): Map[String, String] = {
    def outer(name: String): String = {
      val i = name.lastIndexOf('.')
      if (i < 0) name else { val prefix = name.substring(0, i); if (names(prefix)) outer(prefix) else name }
    }
    names.map(n => n -> outer(n)).toMap
  }

  /** The top-level class a compiled class (a binary name: `a.Outer$Inner`, `a.Outer$`) folds into, given one source's
   *  binary names and their top-level classes: its own entry, else -- a local or an anonymous class (`a.Outer$$anon$1`,
   *  `a.Outer$Local$1`) -- the nearest enclosing one, cut at each `$` from the right. None: not one of the source's. */
  def foldBinary(binary: String, tops: Map[String, String]): Option[String] = {
    var name = binary
    while (!tops.contains(name) && name.lastIndexOf('$') > 0) name = name.substring(0, name.lastIndexOf('$'))
    tops.get(name)
  }

  /** The dependencies between the top-level classes of ONE source file, which Zinc does not record: each compiled class's
   *  uses (ClassReferences, its class file) folded as Zinc's record is -- a nested, companion, anonymous or local class
   *  into its top-level class --, the self-edges dropped. `tops`: the source's binary names -> top-level classes. */
  def sameFileEdges(compiled: Seq[ClassReferences.Compiled], tops: Map[String, String]): Set[(String, String)] =
    classFileUses(compiled, tops, Map.empty).toSeq.flatMap { case (from, uses) => uses.map(from -> _) }.toSet

  /** The top-level classes each top-level class of ONE source uses, read from its class files (ClassReferences) and
   *  folded as Zinc's record is: `tops` folds the source's own binary names, `others` every other production binary
   *  name (a name neither folds -- a library class -- is left out), the self-uses dropped. */
  def classFileUses(compiled: Seq[ClassReferences.Compiled], tops: Map[String, String], others: Map[String, String]): Map[String, Set[String]] =
    compiled.flatMap { c =>
      foldBinary(c.name, tops).toSeq.flatMap(from => c.uses.toSeq.flatMap(u => foldBinary(u, tops).orElse(foldBinary(u, others))).filter(_ != from).map(from -> _))
    }.groupBy(_._1).map { case (from, uses) => from -> uses.map(_._2).toSet }
}
