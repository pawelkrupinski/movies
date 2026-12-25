package ratchets.bytecode

/** Where an effect site sits in its method's branches ([[MixedEffects.Site]]'s `branches`): its own line in its class
  * file method, then -- when that method is a lambda -- the line of the method building it, and so on outward. Two reads
  * on lines of one method that no run executes together ([[ControlFlow]]: the arms of one `match`) are no repeat; nor
  * are reads in lambdas built on such lines, since a lambda built in one arm runs only in a run that took that arm; nor
  * are reads in two lambdas one call of a combinator runs at most one of ([[ClassReferences.Alternatives]]: an
  * `Either.fold`'s two sides).
  */
object SiteBranches {

  /** A place in a method's branches: `line` of the class file method `method`, the lines of it whose calls and lambdas
    * no run of it executes together with that line's, and -- the place being where it builds a lambda one call of a
    * combinator runs at most one of -- that lambda's `arm`. Written `method@line=l1 l2`, the arm `a<call>.<index>` after
    * the lines (a token a reader without arms skips).
    */
  final case class Branch(method: String, line: Int, exclusive: Set[Int], arm: Option[ClassReferences.Alternatives.Arm] = None) {
    def text: String =
      s"$method@$line=${(exclusive.toSeq.sorted.map(_.toString) ++ arm.map(a => s"a${a.call}.${a.index}")).mkString(" ")}"
  }

  /** Each lambda method of `c` built by exactly one of its methods on one line -> that method and line. */
  private def builders(c: ClassReferences.Compiled): Map[String, (ClassReferences.Method, Int)] =
    c.shape.methods
      .flatMap(m => m.built.collect { case (lambda, line) if MixedEffects.isLambda(lambda) => lambda -> (m, line) })
      .groupMap(_._1)(_._2)
      .collect { case (lambda, Seq(only)) => lambda -> only }

  /** A site's [[Branch]]es: `line` of `c`'s method `name`, then the line building that method if it is a lambda (with
    * its arm, when it is one of a combinator's alternatives), and so on out to a method that is no lambda.
    */
  private[bytecode] def of(c: ClassReferences.Compiled, name: String, line: Int): Seq[Branch] = {
    val built = builders(c)
    val outward = Iterator
      .iterate(Option(Branch(name, line, Set.empty)))(_.flatMap { inner =>
        built.get(inner.method).map { case (m, at) => Branch(m.name, at, Set.empty, m.alternatives.get(inner.method)) }
      })
      .takeWhile(_.nonEmpty)
      .flatten
      .take(built.size + 1) // a cycle of builders (none in a compiled class) ends here
      .toSeq
    outward.map(b => b.copy(method = s"${c.name}#${b.method}", exclusive = exclusiveAt(c, b.method, b.line)))
  }

  /** The lines of `c`'s method `name` (its overloads together) no run executes together with `line`. */
  private def exclusiveAt(c: ClassReferences.Compiled, name: String, line: Int): Set[Int] =
    c.shape.methods.filter(_.name == name).flatMap(_.exclusive.getOrElse(line, Set.empty)).toSet
}
