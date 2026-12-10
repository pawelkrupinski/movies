package quality

import scala.meta.*
import scala.meta.classifiers.XtensionClassifiable
import scala.meta.prettyprinters.XtensionSyntax
import scala.meta.transversers.XtensionCollectionLikeUI

/**
 * THE SAFETY MEASURES (the owner, 2026-12-09: "add ratchets and start fixing the code"; CLAUDE.md, "Errors are seen, calls
 * are total, signatures are small"): four shapes read from a source's scalameta tree, each a list of FINDINGS (a line and
 * what it is) so scripts/ratchet-explain can say why a row counts.
 *
 *  1. SWALLOWED ERRORS, per method: a catch-all arm (`case _`, `case e`, `case _: Throwable` / `Exception`,
 *     `case NonFatal(_)`) of a `catch` or a `.recover` / `.recoverWith` that neither logs (a `warn` / `error` / `info` /
 *     `debug` / `trace` call), nor counts (`inc`, `increment`, `mark`, ...), nor rethrows, nor uses the caught error, nor
 *     produces a value naming the failure (`Left`, `Failure`, a name with `Fail`, `Error`, `Incomplete`, ...); and a
 *     `Try(...).toOption` or `Try(...).getOrElse(...)`, which drop the error by construction.
 *  2. PARTIAL OR UNSAFE CALLS, per source: `.get` with no argument list (Option's; a Java `get()` with its parentheses
 *     is none), `.head`, `.last`, `.tail`, `.reduce` (and `reduceLeft` / `reduceRight`), `asInstanceOf`, `isInstanceOf`
 *     and the `null` literal. Text-level: a collection proven non-empty still counts.
 *  3. BOOLEAN PARAMETERS, per method or constructor: a `Boolean` parameter of a non-private, non-override def or of a
 *     class constructor (a `using` / `implicit` clause aside). A case class field never read inside its own class is
 *     data, not a switch, and does not count.
 *  4. PARAMETERS, per method or constructor: how many explicit parameters a def or a constructor takes (its `using` /
 *     `implicit` clauses aside); the ratchet's limit is 6. A case-class record's fields are none (the data-bag rule
 *     holds a record). An `override` def's signature is its supertype's, counted there. A class constructor whose every
 *     parameter is a COLLABORATOR counts none (the owner, 2026-12-10: dependency injection makes the list the class's
 *     collaborator list, which the fan-out limit of 9 already holds); one data parameter and it counts them all. A
 *     parameter is data when its type is a [[StandardValues]] name, a production type test/resources/coupling-collaborators.tsv
 *     records as `data` (and no type of that simple name as a collaborator), an opaque alias of such (`opaque type FilmId = String`), or a container of such (`Option`, `Seq`,
 *     `Map`, ... of data); every other type, a function and a by-name parameter are collaborators.
 *
 * A method is [[MethodMeasures]]' own (a member def, val, var or given alias, what it holds folded in); a constructor is a
 * class's primary one, keyed `<Owner.Class>.this`, or a secondary `def this`, keyed the same with `#2`, ... in order.
 */
object Safety {

  /** One counted instance: its line (1-based) and what it is. */
  final case class Finding(line: Int, what: String)

  /** A def's or a constructor's signature as the rules read it: its explicit parameters, and the Boolean ones counted. */
  final case class Signature(parameters: Int, booleans: Seq[Finding])

  object Signature {
    val Empty: Signature = Signature(0, Nil)
  }

  /** A constructor: its owner (the enclosing classes and objects, dotted, the class's own name last), line and signature. */
  final case class Constructor(owner: String, line: Int, signature: Signature)

  private def line(t: Tree): Int = t.pos.startLine + 1

  // ── 1. swallowed errors ──

  private val LogCalls = Set("warn", "error", "info", "debug", "trace", "warning")
  private val MetricCalls = Set("inc", "increment", "incrementAndGet", "getAndIncrement", "addAndGet", "mark", "recordFailure")
  private val CatchAllTypes = Set("Throwable", "Exception", "RuntimeException")
  private val FailureWords = Seq("Fail", "Error", "Left", "Incomplete", "Unavailable", "Unreadable", "Invalid", "Refused",
    "Broken", "Rejected", "Unparsable", "Undecodable", "Problem")

  /** Every swallowed error in a method's body, in source order. */
  def swallowed(body: Tree): Seq[Finding] = {
    val found = Seq.newBuilder[Finding]
    def visit(t: Tree): Unit = {
      t match {
        case tr: Term.Try => tr.catchClause.foreach(block => found ++= silentArms(block.cases, "catch"))
        case Term.Apply.After_4_6_0(Term.Select(_, Term.Name(name @ ("recover" | "recoverWith"))), args) =>
          args.values.foreach {
            case pf: Term.PartialFunction => found ++= silentArms(pf.cases, s".$name")
            case Term.Block(List(pf: Term.PartialFunction)) => found ++= silentArms(pf.cases, s".$name")
            case _ => ()
          }
        case Term.Select(tried, Term.Name("toOption")) if isTry(tried) => found += Finding(line(t), "Try(...).toOption")
        case Term.Apply.After_4_6_0(Term.Select(tried, Term.Name("getOrElse")), _) if isTry(tried) =>
          found += Finding(line(t), "Try(...).getOrElse")
        case _ => ()
      }
      t.children.foreach(visit)
    }
    visit(body)
    found.result().sortBy(_.line)
  }

  private def isTry(t: Tree): Boolean = t match {
    case Term.Apply.After_4_6_0(Term.Name("Try"), _)                       => true
    case Term.Apply.After_4_6_0(Term.Select(_, Term.Name("Try")), _)       => true
    case _                                                                 => false
  }

  /** The catch-all arms of a catch or a recover that drop the error they caught. */
  private def silentArms(cases: Seq[Case], where: String): Seq[Finding] =
    cases.filter(c => c.cond.isEmpty && catchAll(c.pat).isDefined && !seen(c.body, catchAll(c.pat).flatten))
      .map(c => Finding(line(c), s"$where arm `${c.pat.syntax}` drops the error"))

  /** Some(the name the error is bound to, if any) for a pattern catching every error; None for a narrower one. */
  private def catchAll(pat: Pat): Option[Option[String]] = pat match {
    case _: Pat.Wildcard                                             => Some(None)
    case v: Pat.Var                                                  => Some(Some(v.name.value))
    case Pat.Typed(lhs, Type.Name(name)) if CatchAllTypes(name)      => Some(bound(lhs))
    case Pat.Typed(lhs, Type.Select(_, Type.Name(name))) if CatchAllTypes(name) => Some(bound(lhs))
    case Pat.Bind(v: Pat.Var, inner)                                 => catchAll(inner).map(_.orElse(Some(v.name.value)))
    case Pat.Extract.After_4_6_0(Term.Name("NonFatal"), args)        => Some(args.values.collectFirst { case v: Pat.Var => v.name.value })
    case _                                                           => None
  }

  private def bound(p: Pat): Option[String] = p match {
    case v: Pat.Var => Some(v.name.value)
    case _          => None
  }

  /** Whether an arm's body makes the error seen: logs, counts, rethrows, uses the caught error, or names a failure. */
  private def seen(body: Tree, error: Option[String]): Boolean = {
    def visible(t: Tree): Boolean = t match {
      case _: Term.Throw                                                => true
      case Term.Name(name) if error.contains(name)                      => true
      case Term.Select(_, Term.Name(name)) if LogCalls(name) || MetricCalls(name) => true
      case Term.Name(name) if FailureWords.exists(name.contains)        => true
      case Type.Name(name) if FailureWords.exists(name.contains)        => true
      case other                                                        => other.children.exists(visible)
    }
    visible(body)
  }

  // ── 2. partial or unsafe calls ──

  private val Partial = Set("head", "last", "tail", "asInstanceOf", "isInstanceOf")
  private val Reductions = Set("reduce", "reduceLeft", "reduceRight")

  /** The holders whose `.get` reads a value that is always there (a Java atomic, a supplier, a thread's future): the
   *  type or constructor a name is declared with starts with one of these. */
  private val TotalGetHolders = Seq("Atomic", "Supplier", "ThreadLocal", "CompletableFuture", "Future", "DynamicVariable", "SerialRunner")
  /** The calls whose answer is a Java future, `.get` its blocking (total) wait. */
  private val FutureCalls = Set("submit", "schedule", "supplyAsync", "invokeAny")

  /** Every partial or unsafe call of a source, in source order. */
  def partialCalls(tree: Tree): Seq[Finding] = {
    val found = Seq.newBuilder[Finding]
    val holders = totalGetHolders(tree)
    def total(receiver: Term): Boolean = receiver match {
      case Term.Name(name)                                                        => holders(name)
      case Term.Select(_: Term.This, Term.Name(name))                             => holders(name)
      case Term.Apply.After_4_6_0(Term.Select(_, Term.Name(call)), _)             => FutureCalls(call)
      case _                                                                      => false
    }
    def visit(t: Tree): Unit = {
      t match {
        case s @ Term.Select(receiver, Term.Name("get")) if !applied(s) && !total(receiver) && !lookupFunction(s) => found += Finding(line(s), ".get")
        case s @ Term.Select(_, Term.Name(name)) if Partial(name) || Reductions(name) => found += Finding(line(s), s".$name")
        case n: Lit.Null => found += Finding(line(n), "null")
        case _ => ()
      }
      t.children.foreach(visit)
    }
    visit(tree)
    found.result().sortBy(_.line)
  }

  /** The names a source declares (a val, var or parameter) with a type or constructor of a [[TotalGetHolders]] holder. */
  private def totalGetHolders(tree: Tree): Set[String] = {
    def holder(t: Tree): Boolean = {
      val head = t match {
        case Term.New(init)                     => init.tpe.syntax
        case Term.Apply.After_4_6_0(fun, _)     => fun.syntax
        case other                              => other.syntax
      }
      val simple = head.takeWhile(_ != '[').split('.').lastOption.getOrElse("")
      TotalGetHolders.exists(simple.startsWith)
    }
    def names(pats: Seq[Pat]): Seq[String] = pats.collect { case v: Pat.Var => v.name.value }
    tree.collect {
      case v: Defn.Val if v.decltpe.exists(holder) || holder(v.rhs) => names(v.pats)
      case v: Defn.Var if v.decltpe.exists(holder) || holder(v.body) => names(v.pats)
      case p: Term.Param if p.decltpe.exists(holder)                 => Seq(p.name.value)
    }.flatten.toSet
  }

  /** The higher-order calls a map's `get` is handed to as a lookup function (`ids.flatMap(byId.get)`). */
  private val HigherOrder = Set("map", "flatMap", "foreach", "filter", "filterNot", "exists", "forall", "collect", "count", "find",
    "partition", "groupBy", "sortBy", "takeWhile", "dropWhile", "flatten", "andThen", "compose", "orElse", "fold")

  /** Whether a `.get` is a lookup function handed to a higher-order call (a map's `get(key)`, eta-expanded), not a read. */
  private def lookupFunction(s: Term.Select): Boolean = s.parent.exists {
    case args: Term.ArgClause => args.parent.exists {
      case Term.Apply.After_4_6_0(Term.Select(_, Term.Name(call)), _) => HigherOrder(call)
      case _                                                          => false
    }
    case _ => false
  }

  /** Whether a selection is the function of an application (`x.get()`, `m.get(key)`): a call with an argument list. */
  private def applied(s: Term.Select): Boolean = s.parent.exists {
    case a: Term.Apply     => a.fun eq s
    case t: Term.ApplyType => t.parent.exists { case a: Term.Apply => a.fun eq t; case _ => false } // `doc.get[BsonString]("host")`
    case _                 => false
  }

  // ── 3 and 4. signatures ──

  /** A def's signature as the rules read it: an override's is its supertype's (none here), and a private def's
   *  Boolean parameters are no outside switch (its parameter count still is). */
  def signatureOf(d: Defn.Def): Signature = {
    val mods = d.mods
    if (mods.exists(_.is[Mod.Override])) Signature.Empty
    else {
      val params = explicit(d.paramClauses)
      Signature(params.size, if (isPrivate(mods)) Nil else booleans(params))
    }
  }

  /** Every constructor of a source: each class's primary one, and its secondary `def this` ones. */
  def constructors(tree: Tree, dataTypes: Set[String] = Set.empty): Seq[Constructor] = {
    val data = dataTypes ++ StandardValues
    val found = Seq.newBuilder[Constructor]
    def visit(t: Tree, owners: List[String]): Unit = t match {
      case c: Defn.Class =>
        val owner = (c.name.value :: owners).reverse.mkString(".")
        if (!isPrivate(c.ctor.mods)) found += Constructor(owner, line(c), primary(c, data))
        c.templ.body.stats.foreach {
          case s: Ctor.Secondary => found += Constructor(owner, line(s), secondary(s, data))
          case _ => ()
        }
        c.templ.children.foreach(visit(_, c.name.value :: owners))
      case o: Defn.Object => o.children.foreach(visit(_, o.name.value :: owners))
      case tr: Defn.Trait => tr.children.foreach(visit(_, tr.name.value :: owners))
      case e: Defn.Enum   => e.children.foreach(visit(_, e.name.value :: owners))
      case p: Pkg.Object  => p.children.foreach(visit(_, p.name.value :: owners))
      case _: Defn.Def | _: Defn.Val | _: Defn.Var => ()
      case other => other.children.foreach(visit(_, owners))
    }
    visit(tree, Nil)
    found.result()
  }

  /** A class constructor's signature; a case-class record's fields are data, not parameters (the owner, 2026-12-09:
   *  the data-bag rule already limits what a record references), and only the ones its own class reads are switches. */
  private def primary(c: Defn.Class, data: Set[String]): Signature = {
    val params = explicit(c.ctor.paramClauses)
    if (c.mods.exists(_.is[Mod.Case])) Signature(0, booleans(params.filter(p => readInside(c.templ, p.name.value))))
    else signature(params, data)
  }

  private def secondary(s: Ctor.Secondary, data: Set[String]): Signature = signature(explicit(s.paramClauses), data)

  /** A constructor's signature: none of its parameters count when every one is a collaborator. */
  private def signature(params: Seq[Term.Param], data: Set[String]): Signature =
    Signature(if (params.forall(p => p.decltpe.exists(collaborator(_, data)))) 0 else params.size, booleans(params))

  /** The opaque types a tree declares as an alias of data (`opaque type FilmId = String`, a settings value, an alias of a
   *  `Seq[Int]`): each stands for the primitive it is, as coupling counts a typed id (`Coupling.primitiveAliases`), so a
   *  parameter of one is data. `data`: the data type names known so far. */
  def dataAliases(tree: Tree, data: Set[String] = Set.empty): Set[String] =
    tree.collect { case d: Defn.Type if d.mods.exists(_.is[Mod.Opaque]) && !collaborator(d.body, data ++ StandardValues) => d.name.value }.toSet

  /** Names of the standard value types: a parameter of one is data, never a collaborator. */
  val StandardValues: Set[String] = Set("String", "Int", "Long", "Double", "Float", "Short", "Byte", "Char", "Boolean", "BigDecimal",
    "BigInt", "Unit", "Duration", "FiniteDuration", "Instant", "LocalDate", "LocalTime", "LocalDateTime", "ZonedDateTime", "ZoneId",
    "Path", "URI", "URL", "Regex", "UUID", "Locale", "Any", "AnyRef", "Nothing")
  private val Containers = Set("Option", "Seq", "List", "Vector", "Set", "Map", "Array", "Iterable", "IndexedSeq", "Either", "Try")

  private def collaborator(t: Type, data: Set[String]): Boolean = t match {
    case Type.Name(n)                         => !data(n)
    case Type.Select(_, Type.Name(n))         => !data(n)
    case Type.Apply.After_4_6_0(base, args)   => if (Containers(simpleName(base))) args.values.forall(collaborator(_, data)) else !data(simpleName(base))
    case _: Type.Function | _: Type.ContextFunction | _: Type.ByName => true
    case _                                    => false // a tuple, a refinement ...: counted as data, the cautious reading
  }

  private def simpleName(t: Type): String = t match {
    case Type.Name(n)                 => n
    case Type.Select(_, Type.Name(n)) => n
    case other                        => other.syntax
  }

  /** Whether a class body reads a name (a case class field branched on, or otherwise used, inside its own class); a
   *  named argument (`copy(recorded = true)`) writes the field, it does not read it. */
  private def readInside(body: Template, name: String): Boolean = {
    def reads(t: Tree): Boolean = t match {
      case Term.Name(n) if n == name                => true
      case Term.Assign(_: Term.Name, value)         => reads(value)
      case other                                    => other.children.exists(reads)
    }
    body.body.stats.exists(reads)
  }

  private def explicit(clauses: Seq[Term.ParamClause]): Seq[Term.Param] =
    clauses.filterNot(c => c.mod.exists(m => m.is[Mod.Using] || m.is[Mod.Implicit])).flatMap(_.values)

  private def booleans(params: Seq[Term.Param]): Seq[Finding] = params.collect {
    case p if p.decltpe.exists(isBoolean) => Finding(line(p), s"${p.name.value}: Boolean")
  }

  private def isBoolean(t: Type): Boolean = t match {
    case Type.Name("Boolean")                     => true
    case Type.Select(_, Type.Name("Boolean"))     => true
    case _                                        => false
  }

  private def isPrivate(mods: Seq[Mod]): Boolean = mods.exists(_.is[Mod.Private])
}
