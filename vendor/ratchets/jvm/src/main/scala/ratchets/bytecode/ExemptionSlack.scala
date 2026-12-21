package ratchets.bytecode

/** THE SLACK IN A FAN-OUT EXEMPTION (bin/coupling-report --exemption-slack, `sbt couplingExemptionSlack`): for a class
  * the fan-out limit does not hold -- a fan-out exemption row naming it (`root`, `registry`, `config`, `class`) or a
  * frozen `fanout` row of the baseline -- which of the collaborators it counts it could give up, read from its class
  * files' methods (ClassReferences.Method: the types each method names), each collaborator mapped as the held fan-out
  * maps it ([[Coupling.heldTargets]]: a supertype of another target is that target, a contract's member the contract).
  * A method is a method of the source: a lambda's body counts as the method holding it, a nested or anonymous class as
  * one method of its own.
  *
  *   - PASS-THROUGH: a constructor parameter only forwarded -- the constructor names it and calls none of its methods,
  *     no field holds it and no method uses it: it is handed into a constructor or factory inside;
  *   - BUILDS ANOTHER: used only while the class is built (its constructor or its body's initialisers), held by no
  *     field and used by no method after: it only builds another value the class keeps;
  *   - CO-USED: two or more collaborators used by exactly the same two or more methods -- every method using either
  *     uses both (a group only ONE method uses is that method's orchestration, not one concept: the earlier version cut it,
  *     which put a composition root's 40 collaborators at 3);
  *   - REACHED THROUGH: a collaborator used only by methods that also use another one, which hands it out (a method of
  *     that one's returns it): the class reaches through that one, which could answer for it instead;
  *   - ONLY BESIDE (a hint, not cut): used only by methods that also use another one which does not hand it out;
  *   - BUILT HERE (no cut): constructed while the class is built and used by no method after -- the class is wiring it
  *     (a sub-controller, a client): injecting it instead keeps it counted, so the estimate keeps it. (The earlier version
  *     read such a product as a builder and cut it, which put a controller building two sub-controllers at 0.)
  *   - OWN STATE (no cut): no constructor parameter, yet the class constructs it or a field holds it, and a method uses
  *     it -- a cache, a ref, a client it wraps (VendorDepositReconciler's TtlCaches): wrapping it with another
  *     collaborator into a helper only moves it, so it is in no co-used group and never the one cut.
  *   - REQUIRED (no cut): a framework seam the class cannot do without -- for a controller (a subtype of
  *     the controller type) the route interpreter and every collaborator its route methods' signatures name
  *     ([[controllerSeams]]), each with its reason. Lane F (2026-11-21) cut MlroController and UserController and found
  *     the authenticator, interpreter and audit mapper, which this tool had counted as cuttable, still there.
  *
  * Each cut carries its SUM effect: the class's fall plus what any other class gains (a new holder of a co-used group
  * holds the group, and each class holding this one now builds it; the holders of a class taking injected products
  * build those products), estimated from the held fan-out of each. A cut whose sum does not fall is listed as not
  * suggested (extracting a co-used group into a new class always raises the sum: lane F measured +2 for
  * a reconciler's). A co-used group one member already holds the rest of is a real cut: the methods using
  * them could move into that member. When every collaborator is a pass-through, a required seam only forwarded, or a
  * product built here, and the class has no method of its own, the cut is to FOLD IT AWAY: its holders build the
  * products themselves (lane F's ClientController: deleting it was the honest cut).
  *
  * The estimate is the targets left after the suggested cuts (the union rule: what remains, each collaborator once); a
  * fold leaves none. An exemption within the limit after its cut may be stale; a frozen row a candidate cut.
  *
  * Ported from the earlier standalone tool, where it read `class` rows only; core has none, so it reads every
  * fan-out exemption naming one class and every frozen fan-out row. Compiled twice, as Coupling.scala is: into the
  * build and into common's tests (ExemptionSlackSpec, which replays the captured real classes:
  * [[ExemptionSlackCapture]]).
  */
object ExemptionSlack {

  /** One collaborator of the class: the methods using it (the constructor's own uses apart), whether the constructor
    * takes it, calls it, names it at all or constructs it (`new`), whether a field holds it, and why it is required
    * when it is a framework seam the class cannot do without.
    */
  final case class Use(
      target: String,
      methods: Set[String],
      parameter: Boolean,
      calledWhileBuilt: Boolean,
      builtWith: Boolean,
      held: Boolean,
      constructed: Boolean = false,
      required: Option[String] = None) {
    def passThrough: Boolean = methods.isEmpty && parameter && !calledWhileBuilt && !held
    def buildsAnother: Boolean = methods.isEmpty && !passThrough && builtWith && !held && !constructed

    /** Built here (`new` in the class): no cut -- injecting it instead (dependency inversion) keeps it counted. */
    def builtHere: Boolean = methods.isEmpty && constructed && !passThrough

    /** The class's own state: not handed in, but constructed or kept in a field, and used by a method after. */
    def ownState: Boolean = !parameter && (constructed || held) && !builtHere && !passThrough && !buildsAnother

    /** Whether any cut may take it: neither a required seam nor the class's own state. */
    def cuttable: Boolean = required.isEmpty && !ownState
  }

  /** Why a class is past the fan-out limit and read: a fan-out exemption row of its own (`kind`: root, registry,
    * config, class), or a frozen `fanout` row of the baseline.
    */
  sealed trait Source { def label: String }
  final case class Exempted(kind: String) extends Source { def label: String = s"exemption ($kind)" }
  case object Frozen extends Source { def label: String = "frozen fan-out row" }

  /** Everything a class's slack is read from, as data (what the task gathers from the live graph and
    * ExemptionSlackCapture writes and replays): the class, why it is read, its held targets, its class files (the
    * class, its object, the classes nested in it and its anonymous ones), the target each binary name they name counts
    * as (`targetOf`, only those that count), the (provider, collaborator) pairs where a method of the provider returns
    * the collaborator (`handsOut`), each required seam's reason (`required`), and the held targets of each class the
    * sum effect reads (`fanOuts`: the classes holding this one, and this one's targets).
    */
  final case class Subject(
      cls: String,
      source: Source,
      targets: Set[String],
      compiled: Seq[ClassReferences.Compiled],
      targetOf: Map[String, String],
      handsOut: Set[(String, String)] = Set.empty,
      required: Map[String, String] = Map.empty,
      fanOuts: Map[String, Set[String]] = Map.empty) {

    /** The classes holding this one: who builds it, and who would build what it builds were it folded away. */
    def holders: Seq[String] = fanOuts.collect { case (c, ts) if c != cls && ts(cls) => c }.toSeq.sorted
  }

  /** One cut: what it says, the targets the class gives up, and each other class's (or a new holder's) estimated
    * fan-out change; `sum` is the summed fan-out's change, and only a cut whose sum falls is suggested.
    */
  final case class Cut(description: String, removed: Set[String], elsewhere: Seq[(String, Int)] = Nil) {
    def sum: Int = elsewhere.map(_._2).sum - removed.size
    def falls: Boolean = sum < 0
    def effect: String =
      (s"class -${removed.size}" +: elsewhere.filter(_._2 != 0).map { case (c, n) =>
        s"${if (c.contains(' ')) c else s"`${short(c)}`"} ${if (n > 0) "+" else ""}$n"
      }).mkString(", ") + s": sum ${if (sum > 0) "+" else ""}$sum"
  }

  /** A class's slack: why it is past the limit (`source`), its held fan-out, each collaborator's use, the co-used
    * groups, the reached-through and only-beside pairs (the collaborator, the one whose methods cover its), the cuts
    * read (each with its sum effect) and the fold, when the class only forwards.
    */
  final case class Slack(
      cls: String,
      source: Source,
      fanOut: Int,
      uses: Seq[Use],
      coUsed: Seq[Seq[String]],
      through: Seq[(String, String)],
      beside: Seq[(String, String)],
      cuts: Seq[Cut] = Nil,
      fold: Option[Cut] = None) {

    /** The cuts suggested: the fold when there is one whose sum falls (it subsumes the rest), else every cut whose sum
      * falls.
      */
    def suggested: Seq[Cut] = fold.filter(_.falls).fold(cuts.filter(_.falls))(Seq(_))
    def withheld: Seq[Cut] = if (fold.exists(_.falls)) Nil else cuts.filterNot(_.falls) ++ fold.toSeq
    def folds: Boolean = fold.exists(_.falls)
    def after: Int = if (folds) 0 else fanOut - suggested.flatMap(_.removed).toSet.size
    def sum: Int = suggested.map(_.sum).sum
  }

  private val Constructors = Set("<init>", "<clinit>", "$init$")

  /** The methods a group must be used by, all of them by each, to count as co-used. */
  val MinimumCoUsingMethods = 2

  /** The classes to read: every fan-out exemption row naming one class the graph holds (its kind as the source) and
    * every frozen `fanout` row of the baseline (`baseline`: its lines) not already exempt. Patterns (`*`) name no one
    * class and are left out.
    */
  def subjects(g: Coupling.Graph, e: Coupling.Exemptions, baseline: Seq[String]): Seq[(String, Source)] = {
    val exempt = e.rows
      .filter(r => Coupling.Exemptions.FanOutKinds(r.kind) && !r.pattern.contains("*") && g.byName.contains(r.pattern))
      .map(r => r.pattern -> (Exempted(r.kind): Source))
      .distinct
    val frozen = baseline
      .map(_.split("\t", -1))
      .collect { case Array("fanout", cls, _*) if g.byName.contains(cls) => cls -> (Frozen: Source) }
      .filterNot(f => exempt.exists(_._1 == f._1))
    exempt ++ frozen
  }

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
      .filter(m => !m.isPrivate && !Constructors(m.name) && !m.name.contains("$"))
      .flatMap(m => ClassReferences.Signatures.types(m.descriptor).map(t => t.replace('/', '.') -> m.name))
      .filter(t => t._1 != interpreterName && t._1 != noAuthInterpreterName)
      .groupBy(_._1)
      .toSeq
      .sortBy(_._1)
      .map { case (t, ms) =>
        val methods = ms.map(_._2).distinct.sorted
        Seam(
          t,
          s"controller seam: ${short(interpreterName)}'s ${methods.take(3).mkString(", ")}" +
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

  /** The required seams of a class (`controller`: whether it is a subtype of the controller type), as its targets: each
    * seam's binary name mapped by `targetOf`, with its reason, and each target handing out a data type the route
    * methods take (`returns(target, binary)`: a public method of it returns that type) -- the endpoint contract the
    * controller serves (an `AdminUserEndpoints` object handing out the `StreamingEndpoint`s it routes). Library types
    * (`scala.`, `java.`: the logic's function types) make no contract.
    */
  def required(
      controller: Boolean,
      seams: Seq[Seam],
      targetOf: String => Option[String],
      targets: Set[String] = Set.empty,
      returns: (String, String) => Boolean = (_, _) => false): Map[String, String] =
    if (!controller) Map.empty
    else {
      val data = seams.filter(s =>
        targetOf(s.binary).isEmpty && !s.binary.startsWith("scala.") &&
          !s.binary.startsWith("java."))
      val contracts = targets.toSeq.sorted.flatMap { t =>
        data
          .find(d => returns(t, d.binary))
          .map(d => t -> s"endpoint contract: hands out `${short(d.binary)}`, which the route methods take")
      }
      val seamTargets = seams.flatMap(s => targetOf(s.binary).map(_ -> s.why))
      (contracts ++ seamTargets).toMap // a later pair for the same target wins, as the last of its group did
    }

  /** Every binary name `compiled` names that ExemptionSlack reads: methods' uses and call owners, fields' types and the
    * constructors' descriptors.
    */
  def namedBy(compiled: Seq[ClassReferences.Compiled]): Set[String] =
    compiled.flatMap { c =>
      c.shape.fields.flatMap(_.types) ++ c.shape.methods.flatMap { m =>
        m.uses ++ m.calls.map(_.takeWhile(_ != '#')) ++
          ClassReferences.Signatures.types(m.descriptor).map(_.replace('/', '.'))
      }
    }.toSet

  /** `cls`'s [[Subject]] from the live graph: `compiled` its class files, `target` what a binary name they name counts
    * as, `handsOut(provider, collaborator)` whether the provider returns it (asked of every pair of its targets),
    * `returns(provider, binary)` whether it returns that type (the endpoint contracts, [[required]]), `seams` the
    * controller seams when `controller`, `held` every class's held targets (the sum reads its holders' and its
    * targets').
    */
  def gather(
      cls: String,
      source: Source,
      compiled: Seq[ClassReferences.Compiled],
      target: String => Option[String],
      handsOut: (String, String) => Boolean,
      returns: (String, String) => Boolean,
      controller: Boolean,
      seams: Seq[Seam],
      held: Map[String, Set[String]]): Subject = {
    val targets = held.getOrElse(cls, Set.empty[String])
    val targetOf = (namedBy(compiled) ++ seams.map(_.binary)).toSeq.flatMap(b => target(b).map(b -> _)).toMap
    Subject(
      cls,
      source,
      targets,
      compiled,
      targetOf,
      for {
        p <- targets
        c <- targets if p != c && handsOut(p, c)
      } yield p -> c,
      required(controller, seams, targetOf.get(_), targets, returns),
      held.filter { case (c, ts) => targets(c) || (c != cls && ts(cls)) }
    )
  }

  /** The method of the source a compiled method of `cls`'s own class files is: a lambda's body (`run$$anonfun$1`,
    * `$anonfun$run$1`) its enclosing method, a default argument (`run$default$2`) or a lazy val's initialiser its own
    * method, a private method a lambda or the companion reaches (`a$X$$run`) itself, the constructor's default
    * arguments (`$lessinit$greater$default$1`) the constructor; a lambda the name does not place (`$anonfun$1`) is `a
    * lambda`, a method like any other: never read as the constructor's, which would call what it uses slack.
    */
  def enclosing(cls: String, method: String): String = {
    val mangled = cls.replace('.', '$') + "$$"
    val m = if (method.startsWith(mangled)) method.stripPrefix(mangled) else method
    val cut = Seq("$$anonfun", "$default$", "$lzyINIT", "$adapted").map(m.indexOf(_)).filter(_ > 0)
    if (m.startsWith("$lessinit$greater")) "<init>"
    else if (m.startsWith("$anonfun$")) {
      val rest = m.stripPrefix("$anonfun$").stripPrefix("adapted$").takeWhile(_ != '$')
      if (rest.isEmpty || rest.forall(_.isDigit)) "a lambda" else rest
    } else if (cut.nonEmpty) m.substring(0, cut.min)
    else m
  }

  /** `s.cls`'s slack. Refuses (IllegalArgumentException) a class whose own class files are not among `s.compiled`: its
    * slack cannot be read.
    */
  def of(s: Subject): Slack = {
    val cls = s.cls
    def own(c: ClassReferences.Compiled): Boolean = c.name == cls || c.name == cls + "$"
    if (!s.compiled.exists(own)) throw new IllegalArgumentException(s"no class file of $cls was read")
    val accessors = s.compiled.filter(own).flatMap(_.shape.fields).map(_.name).toSet
    // (method of the source, compiled method): a nested or anonymous class is one method, named after it
    val methods = s.compiled.flatMap { c =>
      c.shape.methods
        .filterNot(m => own(c) && m.descriptor.startsWith("()") && accessors(m.name))
        .map(m => (if (own(c)) enclosing(cls, m.name) else c.name.stripPrefix(cls), m))
    }
    def targetsOf(names: Iterable[String]): Set[String] = names.flatMap(s.targetOf.get).toSet
    val building = methods.filter { case (n, _) => Constructors(n) }.map(_._2)
    val constructors = s.compiled.filter(_.name == cls).flatMap(_.shape.methods.filter(_.name == "<init>"))
    val parameters =
      targetsOf(constructors.flatMap(m => ClassReferences.Signatures.types(m.descriptor).map(_.replace('/', '.'))))
    val held = targetsOf(s.compiled.filter(own).flatMap(_.shape.fields).flatMap(_.types))
    val usedBy: Map[String, Set[String]] = methods
      .filterNot { case (n, _) => Constructors(n) }
      .flatMap { case (n, m) => targetsOf(m.uses).map(_ -> n) }
      .groupBy(_._1)
      .map { case (t, ns) => t -> ns.map(_._2).toSet }
    val uses = s.targets.toSeq.sorted.map { t =>
      Use(
        t,
        usedBy.getOrElse(t, Set.empty[String]),
        parameters(t),
        building.exists(m => targetsOf(m.calls.map(_.takeWhile(_ != '#')))(t)),
        building.exists(m => targetsOf(m.uses)(t)),
        held(t),
        building.exists(m =>
          targetsOf(m.calls.collect { case c if c.endsWith("#<init>") => c.stripSuffix("#<init>") })(t)),
        s.required.get(t)
      )
    }
    val ownMethods = methods.map(_._1).filterNot(Constructors).toSet
    val used = uses.filter(_.methods.nonEmpty)
    // a group used by one method only is that method's orchestration, no evidence of one concept: not co-used; a
    // required seam or the class's own state is in no group (wrapping it into a helper only moves it)
    val coUsed = used
      .filter(_.cuttable)
      .groupBy(_.methods)
      .collect { case (ms, group) if ms.size >= MinimumCoUsingMethods && group.size > 1 => group.map(_.target).sorted }
      .toSeq
      .sortBy(_.min) // each group is sorted: its first is its minimum
    val groupCuts = coUsed.map(g => g -> groupCut(s, g, usedBy.getOrElse(g.min, Set.empty)))
    val grouped = groupCuts.filter(_._2.falls).flatMap(_._2.removed).toSet
    // each cuttable collaborator whose methods another's strictly cover: that one hands it out (reached through), or
    // does not
    val covered = used
      .filter(u => u.cuttable && !grouped(u.target))
      .flatMap { u =>
        val covers = used
          .filter(o =>
            o.target != u.target && !grouped(o.target) && u.methods.subsetOf(o.methods) && u.methods != o.methods)
          .sortBy(o => (o.methods.size, o.target))
        covers
          .find(o => s.handsOut((o.target, u.target)))
          .map(o => (u.target, o.target, true))
          .orElse(covers.headOption.map(o => (u.target, o.target, false)))
      }
      .sortBy(_._1)
    val through = covered.collect { case (a, b, true) => (a, b) }
    val products = uses.filter(_.builtHere).map(_.target).toSet
    def build(holder: String): Int = (products -- s.fanOuts.getOrElse(holder, Set.empty[String])).size
    val passThroughs = uses.filter(u => u.cuttable && u.passThrough).map(_.target)
    val cuts =
      (if (passThroughs.isEmpty) Nil
       else
         Seq(
           Cut(
             s"take what ${quoted(passThroughs)} ${if (passThroughs.size == 1) "is" else "are"} forwarded into, not " +
               (if (passThroughs.size == 1) "it" else "them"),
             passThroughs.toSet,
             s.holders.map(h => h -> build(h))
           ))) ++
        uses
          .filter(u => u.cuttable && u.buildsAnother)
          .map(u => Cut(s"take what `${short(u.target)}` builds, not `${short(u.target)}`", Set(u.target))) ++
        groupCuts.map(_._2) ++
        through.map { case (a, b) => Cut(s"ask `${short(b)}` for what `${short(a)}` answers", Set(a)) }
    // only forwards: every collaborator a pass-through or a product built here, and no method of its own
    val forwardsOnly = uses.nonEmpty && uses.forall(u => u.passThrough || u.builtHere) && ownMethods.isEmpty
    val fold = Option.when(forwardsOnly)(
      Cut(
        "fold the class away: it only forwards" +
          (if (products.isEmpty) "" else s"; its holders build ${quoted(products.toSeq.sorted)} themselves"),
        s.targets,
        s.holders.map { h =>
          val before = s.fanOuts.getOrElse(h, Set.empty[String])
          h -> ((before - cls ++ products).size - before.size)
        }
      ))
    Slack(
      cls,
      s.source,
      s.targets.size,
      uses,
      coUsed,
      through,
      covered.collect { case (a, b, false) => (a, b) },
      cuts,
      fold)
  }

  /** A co-used group's cut: when one member already holds the rest, the methods using them (`methods`) could move into
    * it (the class keeps that member: the sum falls by the rest); else one new collaborator would hold them all, which
    * holds the group and which each holder of the class now builds: the sum rises.
    */
  private def groupCut(s: Subject, group: Seq[String], methods: Set[String]): Cut =
    group.find(m => group.filter(_ != m).forall(s.fanOuts.getOrElse(m, Set.empty[String]))) match {
      case Some(keeper) =>
        val rest = group.filter(_ != keeper)
        Cut(
          s"move ${methods.toSeq.sorted.mkString(", ")} into `${short(keeper)}`, which already holds ${quoted(rest)}",
          rest.toSet)
      case None =>
        Cut(
          s"one new collaborator holding ${quoted(group)}",
          group.drop(1).toSet,
          ("a new holder" -> group.size) +: s.holders.map(_ -> 1))
    }

  /** Whether a method of `provider`'s class files (`compiled`: its class and object) other than a constructor or a
    * private one returns `collaborator`'s type (`target`: a binary name's top-level class).
    */
  def handsOut(
      compiled: Seq[ClassReferences.Compiled],
      target: String => Option[String],
      collaborator: String): Boolean =
    compiled.exists(_.shape.methods.exists { m =>
      !m.isPrivate && !Constructors(m.name) && !m.name.contains("$anonfun") &&
      ClassReferences.Signatures
        .types(m.descriptor.substring(m.descriptor.indexOf(')') + 1))
        .exists(t => target(t.replace('/', '.')).contains(collaborator))
    })

  /** The held target a binary name a class file of `cls` names counts as, as [[Coupling.heldTargets]] counts it: its
    * top-level class (`topOf`) when that is a target, the contract it is a member of, or the target it is a supertype
    * of; None for `cls` itself and anything it does not count.
    */
  def target(
      cls: String,
      targets: Set[String],
      g: Coupling.Graph,
      e: Coupling.Exemptions,
      topOf: String => Option[String])(binary: String): Option[String] =
    topOf(binary).filter(_ != cls).flatMap { top =>
      if (targets(top)) Some(top)
      else
        e.contractsOf(cls)
          .find(_._2(top))
          .map("contract:" + _._1)
          .filter(targets)
          .orElse(targets.toSeq.sorted.find(t => g.supertypes.getOrElse(t, Set.empty[String])(top)))
    }

  private def short(name: String): String = name.substring(name.lastIndexOf('.') + 1)
  private def quoted(ts: Seq[String]): String = ts.map(t => s"`${short(t)}`").mkString(", ")

  /** The markdown report of every class's slack; `why`: each collaborator's verdict (collaborators.tsv's); `preface`:
    * lines after the summary (the required seams and how many controllers hold each). Refuses
    * (IllegalArgumentException, the task's exit 2) an empty list: no class past the limit was read.
    */
  def report(
      slacks: Seq[Slack],
      why: String => String,
      limit: Int = Coupling.DefaultFanOutLimit,
      preface: Seq[String] = Nil): String = {
    if (slacks.isEmpty) throw new IllegalArgumentException("no exempt or frozen class was read: nothing measured")
    val within = slacks.filter(_.after <= limit)
    def estimate(s: Slack): String =
      s"${s.fanOut} -> ${if (s.folds) "fold away" else s.after.toString}" +
        (if (s.suggested.isEmpty) "" else s", sum ${if (s.sum > 0) "+" else ""}${s.sum}")
    val out = Seq.newBuilder[String]
    out += "# Exemption slack"
    out += ""
    out += s"Every fan-out exemption naming one class and every frozen `fanout` row: its collaborators, which of them " +
      s"it could give up, and its estimated fan-out after that cut, with the summed fan-out's change (the class's " +
      s"and every class the cut adds to; a cut whose sum does not fall is not suggested). ${slacks.size} classes " +
      s"read (${slacks.count(_.source != Frozen)} exemptions, ${slacks.count(_.source == Frozen)} frozen rows); " +
      s"${within.size} would come within the limit ($limit)" +
      (if (within.isEmpty) "."
       else ": " + within.map(s => s"`${short(s.cls)}` ${estimate(s)}").mkString(", ") + ".")
    if (preface.nonEmpty) { out += ""; out ++= preface }
    slacks.sortBy(s => (s.after - s.fanOut, s.cls)).foreach { s =>
      val verdict =
        if (s.after > limit) ""
        else
          s.source match {
            case Exempted(_) => " (within the limit: the exemption may be stale)"
            case Frozen      => " (within the limit: a candidate cut)"
          }
      out += ""
      out += s"## `${s.cls}`, ${s.source.label}: ${estimate(s)}$verdict"
      out += ""
      s.uses.foreach { u =>
        val flags = u.required
          .map(r => s"**required** ($r): never cut")
          .toSeq ++ (if (u.required.nonEmpty) Nil
                     else if (u.ownState)
                       Seq("own state: the class builds or keeps it itself -- no cut (wrapping it into a helper only moves it)")
                     else
                       Seq(
                         if (u.passThrough) Some("**pass-through**: only forwarded into a constructor or factory")
                         else None,
                         if (u.buildsAnother) Some("**builds another**: used only while the class is built") else None,
                         if (u.builtHere)
                           Some(
                             "built here: constructed while the class is built (inject it instead; it stays counted)")
                         else None,
                         s.coUsed
                           .find(_.contains(u.target))
                           .map(g => s"**co-used** with ${quoted(g.filter(_ != u.target))}"),
                         s.through
                           .find(_._1 == u.target)
                           .map(b => s"**reached through** `${short(b._2)}`, which hands it out"),
                         s.beside.find(_._1 == u.target).map(b => s"only beside `${short(b._2)}`")
                       ).flatten)
        val where = if (u.methods.isEmpty) "no method" else u.methods.toSeq.sorted.mkString(", ")
        out += s"- `${u.target}` (${why(u.target)}): $where${if (flags.isEmpty) "" else " -- " + flags.mkString("; ")}"
      }
      def listed(cuts: Seq[Cut]): String = cuts.map(c => s"${c.description} (${c.effect})").mkString("; ")
      out += ""
      out += (if (s.suggested.isEmpty) "Suggested cut: none found -- no cut lowers the summed fan-out."
              else s"Suggested cut (${estimate(s)}): ${listed(s.suggested)}.")
      if (s.withheld.nonEmpty)
        out += s"Not suggested (the summed fan-out does not fall): ${listed(s.withheld)}."
    }
    out.result().mkString("\n") + "\n"
  }
}
