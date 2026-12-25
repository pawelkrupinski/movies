package ratchets.quality

import scala.meta.*
import scala.meta.prettyprinters.XtensionSyntax

/** THE DEFAULT ARGUMENTS WORTH COUNTING (2026-12-25; the owner: of a default argument count only a collaborator and a
  * Boolean; a data default such as a JSON field's `= None` is fine). Two kinds, each a parameter with a default:
  *
  *   - `default-boolean`: the parameter's type is `Boolean` (also `scala.Boolean`, `java.lang.Boolean`), whatever its
  *     default (`retry: Boolean = false`). `Option[Boolean]` is the `optional-boolean` kind's.
  *   - `default-collaborator`: the default builds or names something that reaches the world. Read from the source
  *     alone (no types), so the test is by NAME and says so: the parameter's type, or a name in the default's head
  *     chain (`Clock.systemUTC()` -> Clock, systemUTC; `new Foo(...)` -> Foo), ends with a collaborator role
  *     ([[Roles]]: Clock, Client, Repo, Repository, Dao, Executor, ExecutorService, ExecutionContext, Scheduler, Port,
  *     Gateway, Store, Sender, Publisher, Backend, Connection, DataSource, Pool, Random, Timer, Service, Provider), or
  *     the default calls a member that reads the world ([[WorldCalls]]: `now`, `randomUUID`, `currentTimeMillis`,
  *     `nanoTime`, `getenv`, `getProperty`), or it is `new X(...)` of a class that is no plain data ([[DataClasses]]).
  *
  * A default that is no call (no argument list, no `new`) is judged by its last name alone: `path: String =
  * SomeClient.DefaultPath` and `kind: Programme = SomeClient.Programme` are constants or enum cases selected off a
  * role-named object, so they do not count; `Clients.HttpClient` (a role-named member) does.
  *
  * Not counted: `None`, `Nil`, literals, a named constant (`DefaultTimeout`), `Seq.empty`-like values, a case class's
  * `apply`, a pure value (`Codec.UTF8`, `Duration.Zero`, `Locale.ROOT`). False positives: a domain case class whose name
  * ends in a role (a `Client` entity, a `Store` value): a row of the consumer's exception table. A default hidden behind
  * a name that carries no role (`= defaultThing`) is not seen; its type usually is.
  */
object DefaultArguments {

  val Collaborator: String = "default-collaborator"
  val Boolean: String = "default-boolean"

  /** The suffixes of a collaborator's name. */
  private val Roles = Seq(
    "Clock", "Client", "Repo", "Repository", "Dao", "Executor", "ExecutorService", "ExecutionContext", "Scheduler",
    "Port", "Gateway", "Store", "Sender", "Publisher", "Backend", "Connection", "DataSource", "Pool", "Random", "Timer",
    "Service", "Provider", "Executors")

  /** Members whose call reads the clock, the entropy or the environment. */
  private val WorldCalls = Set("now", "randomUUID", "currentTimeMillis", "nanoTime", "getenv", "getProperty")

  /** `new X(...)` of these is a value, not a collaborator: collections, strings, numbers, exceptions, arrays. */
  private val DataClasses = Set(
    "String", "StringBuilder", "BigDecimal", "BigInteger", "Array", "ArrayList", "LinkedList", "HashMap", "HashSet",
    "LinkedHashMap", "LinkedHashSet", "TreeMap", "TreeSet", "ArrayBuffer", "ListBuffer", "Date", "Object", "Tuple2",
    "Tuple3")

  /** Every counted default of a source, in tree order. */
  def of(tree: Tree): Seq[(String, Safety.Finding)] =
    SourceRules.code(tree).collect { case param: Term.Param if param.default.isDefined => param }.flatMap(kindOf)

  private def kindOf(param: Term.Param): Option[(String, Safety.Finding)] = {
    val finding = Safety.Finding(SourceRules.lineOf(param), param.syntax)
    if (param.decltpe.exists(isBoolean)) Some(Boolean -> finding)
    else if (param.default.exists(isCollaborator(param.decltpe, _))) Some(Collaborator -> finding)
    else None
  }

  private def isBoolean(tpe: Type): Boolean = tpe match {
    case Type.Name("Boolean")                 => true
    case Type.Select(_, Type.Name("Boolean")) => true
    case _                                    => false
  }

  private def hasRole(name: String): Boolean = Roles.exists(name.endsWith)

  private def isCollaborator(declared: Option[Type], default: Term): Boolean =
    declared.exists(t => hasRole(SourceRules.baseName(t))) || reachesWorld(default)

  /** The names along a default's head chain: `a.b(c).d` -> a, b, d; `new X(..)` -> X. Arguments are not read. */
  private def chain(term: Tree): Seq[String] = term match {
    case Term.Name(name)                  => Seq(name)
    case Term.Select(qualifier, name)     => chain(qualifier) :+ name.value
    case Term.Apply.After_4_6_0(fun, _)   => chain(fun)
    case Term.ApplyType.After_4_6_0(f, _) => chain(f)
    case n: Term.New                      => Seq(SourceRules.baseName(n.init.tpe))
    case _                                => Nil
  }

  /** A default that is no call names the world only by what it ends in: `SomeClient.DefaultPath` or `SomeClient.Programme` is
    * a constant or an enum case selected off a role-named object, and `Clients.HttpClient` is a role-named member. A call anywhere
    * in it (`SomeClient.default()`, `SomeClient.live(config).get`, `new X(..)`) reads its whole head chain.
    */
  private def namesOf(default: Term): Seq[String] =
    if (isPath(default)) chain(default).takeRight(1) else chain(default)

  /** A stable path of names with no call anywhere in it: `a.b.C`, not `a.b(c).d`. */
  private def isPath(term: Term): Boolean = term match {
    case _: Term.Name              => true
    case Term.Select(qualifier, _) => isPath(qualifier)
    case _                         => false
  }

  private def reachesWorld(default: Term): Boolean = {
    val names = namesOf(default)
    names.exists(hasRole) || names.exists(WorldCalls) || newOfNonData(default)
  }

  private def newOfNonData(default: Term): Boolean = default match {
    case n: Term.New => !DataClasses(SourceRules.baseName(n.init.tpe))
    case _           => false
  }
}
