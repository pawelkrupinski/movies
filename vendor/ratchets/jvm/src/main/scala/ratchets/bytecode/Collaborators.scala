package ratchets.bytecode

import ratchets.config.Knowledge

/** DATA OR COLLABORATOR (playbook 2.4: "count collaborators, not data"): which production types a dependency on
  * couples a class to. Read from every production class file ([[ClassReferences.Shape]]), each class folded into its
  * named type; a type is a COLLABORATOR when any of its classes (the class, its companion object, the classes nested
  * in it that are no named type of their own -- a nested type is judged by itself) is one of:
  *
  *   - a class holding STATE: a field some method other than a constructor writes (a `var`, a hand-rolled cache; a
  *     lazy val's own machinery aside), or a field of a mutable or effectful library type (a `stateful` row of a [[Knowledge]] profile: a
  *     mutable collection, a cache, an atomic, a clock, a stream, a logger, a client) -- an in-memory repo's buffer,
  *     a Quill repo's context; a trait val's setter (`$_setter_$`) is initialisation, no write;
  *   - a class carrying BEHAVIOUR: an instance field of a function type (a callback a service was handed);
  *   - a class that LOGS: it extends a logger mixin (a `parent` row of a profile);
  *   - a class doing IO or reading the world: a method body calling an `effect-call` of a profile (the clock, the
  *     environment, files, the network, a database, randomness, threads, logging, metrics);
  *   - a trait or abstract class with no production implementation (an interface: `PaymentLinkRepo` is implemented,
  *     by classes that hold a database, so it is one anyway; one a lambda implements, a type class's `x => ...`
  *     instance, is implemented), or with an implementation that is a collaborator;
  *   - a class holding a collaborator (a field of its type), reading an object that reads the world (itself, or
  *     through an object it reads: a `MODULE$` read), or extending one that is a collaborator by itself (not merely
  *     as the parent of a collaborator sibling). Reading an object that only keeps private state -- a memo of a pure
  *     function -- passes nothing on: the reader's results stay a function of its inputs, and a class calling that
  *     object directly counts it. Nor does a class's read of its own companion, or what an object or a trait reads
  *     only while it initialises ([[worldCalls]]: an OpenAPI example's `Instant.now()`).
  *
  * Every other type is DATA: immutable, effect-free, and holding only data -- case classes and case objects, enums,
  * hierarchies (sealed or not) of such, value classes, record-like final classes of vals, objects of constants and
  * pure functions (opaque types and type aliases live in one; a string helper), pure strategy objects. A lazy val is
  * data: computed once from its owner's fields, then never written again -- immutable, no IO. A method of a data type
  * may take a collaborator as a parameter: its caller holds that collaborator, and counts it. The verdict is the
  * greatest fixpoint: a type is data unless a rule above, or a collaborator it holds, reads or extends, or one
  * implementing it, makes it one.
  */
object Collaborators {
  private[bytecode] def any(prefixes: Seq[String])(name: String): Boolean =
    prefixes.exists(p => name == p || name.startsWith(p))

  /** Library types whose instance is state or a door to the world: a field of one is state. The JDK's and Scala's are
    * the `jdk` profile's `stateful` rows ([[Knowledge]]), a framework's are its profile's: a database context, an
    * effect system's mutable cells, an HTTP client backend, a logger, metrics, an RPC client. A value of a library
    * (an effect description, a codec, a configuration reader, an endpoint definition) is data: no profile lists it.
    */

  /** Library types under a `stateful` prefix that are values: a duration, a time unit. */
  val ValueTypes: Seq[String] = Seq("scala.concurrent.duration.", "java.util.concurrent.TimeUnit")

  private def stateful(knowledge: Knowledge)(name: String): Boolean =
    any(knowledge.statefulTypes)(name) && !any(ValueTypes)(name)

  /** Library types whose instance is a function: an instance field of one is behaviour. */
  val FunctionTypes: Seq[String] =
    (0 to 22).map(n => s"scala.Function$n") ++ Seq("scala.PartialFunction", "java.util.function.")

  // The traits a class takes state or the world from by extending them (a logger mixin) are the profiles' `parent` rows.

  // The calls that reach the world on their own (`owner#method`; a prefix ending in `.` or `#` names a package or
  // every method of a class): the static entry points -- the system clock, the environment, files, the network, a
  // database, randomness, threads, logging, metrics. They are the profiles' `effect-call` rows: the JDK's, and each
  // framework's (an effect system's own clock, randomness, console and running an effect; opening a database
  // connection; an actor system started; the logging and metrics libraries). A cache's get is none: a cache is state,
  // its holder's. A call on a handle the caller was given (`clock.instant()` on an injected `Clock`, `random.nextInt`)
  // is none: the handle's holder holds that state, and counts it. A classpath resource read (`getResourceAsStream`,
  // `Source.fromResource`) is none either: a table shipped with the code is a constant. Building an effect description
  // is none: a description, run by its caller. Nor is minting a random id (`UUID.randomUUID`): ids mint themselves in
  // their companions, and counting that made every id, error and the codecs reading them collaborators (measured
  // 2026-11-20): a fresh id is a value, not a door to the world worth a seam.

  private[bytecode] val ImplementedBy = "implemented by"

  /** Field names of a lazy val's own machinery (Scala 3: `x$lzy1`, `OFFSET$_m_0`, `0bitmap$1`; 2: `bitmap$0`). */
  private def lazyMachinery(field: String): Boolean =
    field.contains("$lzy") || field.startsWith("OFFSET$") || field.contains("bitmap$")

  private[bytecode] def isModule(c: ClassReferences.Compiled): Boolean =
    c.name.endsWith("$") && c.shape.fields.exists(f => f.name == "MODULE$" && f.isStatic)
  private def isAnonymous(c: ClassReferences.Compiled): Boolean =
    c.name.contains("$anon") || c.name.matches(".*\\$[A-Za-z_]\\w*\\$\\d+")
  private[bytecode] def isAbstractType(c: ClassReferences.Compiled): Boolean = c.shape.isInterface || c.shape.isAbstract

  /** The calls of a class that can reach the world when it is used: an object's initialisation runs once, at load, so
    * what it computes there is a constant (an OpenAPI example, `val example = ...(Instant.now(), ...)`), and a
    * trait's vals are its implementation's (`HttpParams`' Tapir query examples, mixed into the endpoint objects): the
    * calls an object or a trait makes only while it initialises are none. A class's constructor runs per instance:
    * its calls count.
    */
  private[bytecode] def worldCalls(c: ClassReferences.Compiled): Set[String] =
    if (initialisesOnce(c)) c.shape.calls -- c.shape.initialisationCalls else c.shape.calls

  /** The objects a class reads that can pass the world on to it, as [[worldCalls]] judges its calls. */
  private[bytecode] def worldModules(c: ClassReferences.Compiled): Set[String] =
    if (initialisesOnce(c)) c.shape.modules -- c.shape.initialisationModules else c.shape.modules

  private def initialisesOnce(c: ClassReferences.Compiled): Boolean = isModule(c) || c.shape.isInterface

  /** Why ONE class file makes its type a collaborator by itself, none when it does not. `all`: every production class
    * by binary name.
    */
  def ownReason(
      c: ClassReferences.Compiled,
      all: Map[String, ClassReferences.Compiled],
      knowledge: Knowledge,
      infrastructureBinary: String => Boolean = _ => false): Option[String] = {
    val s = c.shape
    // a field holding an object (an `export`ed object's alias) is a read of that object, judged as one, no state
    def holdsObject(f: ClassReferences.Field): Boolean =
      f.types.nonEmpty && f.types.forall(t => all.get(t).exists(isModule))
    val fields = s.fields.filterNot(f => lazyMachinery(f.name) || f.name == "MODULE$" || holdsObject(f))
    val state = fields.find(f =>
      s.rewritten(f.name) || f.types.exists(t => stateful(knowledge)(t) || infrastructureBinary(t)))
    val effect = worldCalls(c).toSeq.sorted.find(any(knowledge.effectCalls))
    // an anonymous class's fields are what its enclosing code captured: that code is judged itself
    val function =
      if (isModule(c) || isAnonymous(c)) None else fields.find(f => !f.isStatic && f.types.exists(any(FunctionTypes)))
    val parent = (s.superName +: s.interfaces).sorted.find(any(knowledge.collaboratorParents))
    state
      .map(f => s"state: ${c.name}.${f.name}")
      .orElse(parent.map(p => s"logs: ${c.name} extends $p"))
      .orElse(effect.map(call => s"effect: ${c.name} calls $call"))
      .orElse(function.map(f => s"behaviour: ${c.name}.${f.name} is a function"))
  }

  /** Whether a named type sits in one of the INFRASTRUCTURE packages (the layer table's `infrastructure` rows,
    * [[Layers]]): the repository's own shared helpers it treats as the JDK's `java.util.concurrent` types -- never a
    * collaborator, so a use of one costs no fan-out, while a field of one is state (its holder is a collaborator, as
    * with an `AtomicReference`). Cycles, layers, module edges, Ca and Ce still see them.
    */
  def infrastructureType(packages: Set[String])(name: String): Boolean = {
    val pkg = Coupling.fullPackageOf(name)
    packages.exists(p => pkg == p || pkg.startsWith(p + "."))
  }

  /** The classes of each key, by name: the example a reason names is the first by name, whatever order the classes came in. */
  private[bytecode] def byName(pairs: Seq[(String, ClassReferences.Compiled)]): Map[String, Seq[ClassReferences.Compiled]] =
    pairs.groupBy(_._1).map { case (k, v) => k -> v.map(_._2).sortBy(_.name) }

  /** Every production type's verdict: its name -> why it is a collaborator, absent for a DATA type. `compiled`: every
    * production class file; `topOf`: a binary name's top-level production type (None: a library class);
    * `infrastructure`: the packages judged by no rule ([[infrastructureType]]).
    */
  def classify(
      compiled: Seq[ClassReferences.Compiled],
      topOf: String => Option[String],
      knowledge: Knowledge,
      infrastructure: Set[String] = Set.empty): Map[String, String] =
    new CollaboratorClassifier(compiled, topOf, knowledge, infrastructure).verdicts

  /** The named type a compiled class is (`binary`, its source name `name`): the source name, an object's (its module
    * class, `X$`) with a `$` -- an object is judged apart from its companion class: calling `PaymentLinkId.random()`
    * uses nothing a `PaymentLinkId` holds.
    */
  def unitOf(binary: String, name: String): String = Coupling.normalize(name) + (if (binary.endsWith("$")) "$" else "")

  /** The DATA types among `types`: those [[classify]] finds no reason in. */
  def data(types: Seq[String], reasons: Map[String, String]): Set[String] = types.filterNot(reasons.contains).toSet

  /** The edges that couple: `from` -> `to` (top-level types) counts when what `from` uses of `to` is a collaborator
    * -- judged per TYPE used, a nested type by itself (`Outer.Row`, a case class, is data even though `Outer`'s own
    * functions make it a collaborator; a call of those functions counts it). What `from` uses of `to`: the types of
    * `to` (`unitsOf(to)`) its class files name (`classFileUses(from)`: the types they name, folded to their nearest
    * named type), else -- a use the class files do not show (an inline method, a type alias) -- the ones Zinc records
    * (`zincUses((from, to))`: source names, each its class and its object), else `to` itself, class and object.
    * `collaborator`: whether a named type ([[unitOf]]) is one ([[classify]] over every named type).
    */
  def coupledEdges(
      edges: Set[(String, String)],
      classFileUses: Map[String, Set[String]],
      zincUses: Map[(String, String), Set[String]],
      topOf: String => String,
      collaborator: String => Boolean): Set[(String, String)] =
    edges.filter { case e @ (from, to) =>
      val seen = classFileUses.getOrElse(from, Set.empty[String]).filter(u => topOf(u) == to)
      val used =
        if (seen.nonEmpty) seen
        else zincUses.getOrElse(e, Set.empty[String]).flatMap(u => Set(u, u + "$")).filter(u => topOf(u) == to)
      (if (used.nonEmpty) used else Set(to, to + "$")).exists(collaborator)
    }
}
