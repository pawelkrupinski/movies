package ratchets.bytecode

/** THE CONTROLLER SEAMS of the exemption-slack measure ([[ExemptionSlack]]): the framework classes every controller
  * of the repository needs (its route interpreter and what the interpreter's route methods take), derived from the
  * measure rules, and which of a class's collaborators are required for that reason.
  */
object ControllerSeams {

  /** A framework seam: a binary name (dotted) every controller needs, and why. */
  final case class Seam(binary: String, why: String)

  /** What a controller is (its routes served by the repository's api) and the route interpreter every route of one is
    * built through are the repository's (`controller-type`, `route-interpreter` and `no-auth-route-interpreter` rows of
    * its measure rules): the required seams are derived from them. A controller serving only unauthenticated endpoints
    * takes the interpreter's narrower parent, `noAuthInterpreterName`, a seam as well.
    *
    * The seams every controller needs, read from the route interpreter's own class file (`interpreter`): the
    * interpreter itself, and each class its public route methods' descriptors name (the authenticator a route checks,
    * the audit mapper it records with; data types among them map to no target and drop out). Refuses
    * (IllegalArgumentException) when the interpreter's class file is not among them: nothing would be required.
    * `interpreterName` is the interpreter's binary name where it was read (a capture keeps the name of its commit).
    */
  def controllerSeams(
      interpreter: Seq[ClassReferences.Compiled],
      interpreterName: String,
      noAuthInterpreterName: String): Seq[Seam] = {
    val own = interpreter.filter(_.name == interpreterName)
    if (own.isEmpty) throw new IllegalArgumentException(s"no class file of $interpreterName was read")
    val named = own
      .flatMap(_.shape.methods)
      .filter(m => !m.isPrivate && !BinaryNames.Initialisers(m.name) && !m.name.contains("$"))
      .flatMap(m => ClassReferences.Signatures.types(m.descriptor).map(t => t.replace('/', '.') -> m.name))
      .filter(t => t._1 != interpreterName && t._1 != noAuthInterpreterName)
      .groupBy(_._1)
      .toSeq
      .sortBy(_._1)
      .map { case (t, ms) =>
        val methods = ms.map(_._2).distinct.sorted
        Seam(
          t,
          s"controller seam: ${BinaryNames.simple(interpreterName)}'s ${methods.take(3).mkString(", ")}" +
            (if (methods.size > 3) s" and ${methods.size - 3} more" else "") + " take it; every route goes through them"
        )
      }
    Seam(interpreterName, "controller seam: the interpreter every route of a controller is built through") +:
      Seam(
        noAuthInterpreterName,
        "controller seam: the interpreter an unauthenticated controller's routes are built through") +:
      named
  }

  /** The controller side of the slack report: which classes are controllers, the seams every one needs and the report's
    * preface saying how many controllers hold each. `names` is the measure rules' (controller type, route interpreter,
    * no-auth interpreter); a repository naming none (its rows are all three or none) has no controller: no class is
    * one, nothing is a seam and the report has no preface. `own(cls)`: a class's own class files; `supertypes(cls)`:
    * its supertypes; `types`: every class the graph read; `holds(controller, seam)`: whether the controller counts the
    * seam as a target. Refuses (IllegalStateException) a named controller type no class extends, or seams no controller
    * holds: every seam verdict would be hollow.
    */
  def controllerSide(
      names: Option[(String, String, String)],
      own: String => Seq[ClassReferences.Compiled],
      supertypes: String => Set[String],
      types: Seq[String],
      holds: (String, String) => Boolean): ControllerSide =
    names.fold(ControllerSide.None) { case (controllerType, routeInterpreter, noAuthInterpreter) =>
      val seams = controllerSeams(own(routeInterpreter), routeInterpreter, noAuthInterpreter)
      val isController: String => Boolean = cls => supertypes(cls)(controllerType)
      val controllers = types.filter(isController)
      if (controllers.isEmpty)
        throw new IllegalStateException(s"couplingExemptionSlack: no subtype of $controllerType read")
      val coverage = seams.flatMap { s =>
        val holding = controllers.count(holds(_, s.binary))
        Option.when(holding > 0)(s"- `${s.binary}`: held by $holding of ${controllers.size} controllers -- ${s.why}")
      }
      if (coverage.isEmpty)
        throw new IllegalStateException("couplingExemptionSlack: no controller holds a seam of the route interpreter")
      val preface = ("Required controller seams (never cut), read from the class file of " +
        s"`$routeInterpreter` (the interpreter and what its public route methods take):") +: coverage :+
        ("- a controller's endpoint contract: a collaborator handing out a data type those methods take " +
          "(tapir's `Endpoint`, behind `StreamingEndpoint`)")
      ControllerSide(isController, seams, preface, Some(routeInterpreter))
    }

  /** [[controllerSide]]'s answer; `interpreter` the route interpreter whose class file was read, if any. */
  final case class ControllerSide(
      isController: String => Boolean,
      seams: Seq[Seam],
      preface: Seq[String],
      interpreter: Option[String])

  object ControllerSide {
    val None: ControllerSide = ControllerSide(_ => false, Nil, Nil, scala.None)
  }

  /** The required seams of a class (`seams`: the controller seams when it is a subtype of the controller type, else none), as its targets: each
    * seam's binary name mapped by `targetOf`, with its reason, and each target handing out a data type the route
    * methods take (`returns(target, binary)`: a public method of it returns that type) -- the endpoint contract the
    * controller serves (an `AdminUserEndpoints` object handing out the `StreamingEndpoint`s it routes). Library types
    * (`scala.`, `java.`: the logic's function types) make no contract.
    */
  def required(
      seams: Seq[Seam],
      targetOf: String => Option[String],
      targets: Set[String] = Set.empty,
      returns: (String, String) => Boolean = (_, _) => false): Map[String, String] =
    {
      val data = seams.filter(s =>
        targetOf(s.binary).isEmpty && !s.binary.startsWith("scala.") &&
          !s.binary.startsWith("java."))
      val contracts = targets.toSeq.sorted.flatMap { t =>
        data
          .find(d => returns(t, d.binary))
          .map(d => t -> s"endpoint contract: hands out `${BinaryNames.simple(d.binary)}`, which the route methods take")
      }
      val seamTargets = seams.flatMap(s => targetOf(s.binary).map(_ -> s.why))
      (contracts ++ seamTargets).toMap // a later pair for the same target wins, as the last of its group did
    }
}
