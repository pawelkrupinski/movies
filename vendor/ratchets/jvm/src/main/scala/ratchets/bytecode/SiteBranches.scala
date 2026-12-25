package ratchets.bytecode

/** Where an effect site sits in its method's branches ([[MixedEffects.Site]]'s `branches`): its own line in its class
  * file method, then -- when that method is a lambda -- the line of the method building it, and so on outward. Two reads
  * on lines of one method that no run executes together ([[ControlFlow]]: the arms of one `match`) are no repeat; nor
  * are reads in lambdas built on such lines, since a lambda built in one arm runs only in a run that took that arm.
  */
object SiteBranches {

  /** A place in a method's branches: `line` of the class file method `method`, and the lines of it whose calls and
    * lambdas no run of it executes together with that line's. Written `method@line=l1 l2`.
    */
  final case class Branch(method: String, line: Int, exclusive: Set[Int]) {
    def text: String = s"$method@$line=${exclusive.toSeq.sorted.mkString(" ")}"
  }

  /** Each lambda method of `c` built by exactly one of its methods on one line -> that method and line. */
  private def builders(c: ClassReferences.Compiled): Map[String, (ClassReferences.Method, Int)] =
    c.shape.methods
      .flatMap(m => m.built.collect { case (lambda, line) if MixedEffects.isLambda(lambda) => lambda -> (m, line) })
      .groupMap(_._1)(_._2)
      .collect { case (lambda, Seq(only)) => lambda -> only }

  /** A site's [[Branch]]es: `line` of `c`'s method `name`, then the line building that method if it is a lambda, and so
    * on out to a method that is no lambda.
    */
  private[bytecode] def of(c: ClassReferences.Compiled, name: String, line: Int): Seq[Branch] = {
    val built = builders(c)
    val outward = Iterator
      .iterate(Option(name -> line))(_.flatMap { case (lambda, _) => built.get(lambda).map { case (m, at) => m.name -> at } })
      .takeWhile(_.nonEmpty)
      .flatten
      .take(built.size + 1) // a cycle of builders (none in a compiled class) ends here
      .toSeq
    outward.map { case (method, at) => Branch(s"${c.name}#$method", at, exclusiveAt(c, method, at)) }
  }

  /** The lines of `c`'s method `name` (its overloads together) no run executes together with `line`. */
  private def exclusiveAt(c: ClassReferences.Compiled, name: String, line: Int): Set[Int] =
    c.shape.methods.filter(_.name == name).flatMap(_.exclusive.getOrElse(line, Set.empty)).toSet
}
