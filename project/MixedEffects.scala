package kinowo.build

/**
 * THE EFFECT SITES of the Scala `mixed` measure (CLAUDE.md, "Side effects live at the leaves"; `sbt effectSites`,
 * scripts/quality-report): every call in the production class files that performs an effect, placed on its source line,
 * outside the adapters and the composition roots. The `quality` module's measure (quality.MixedMethods) joins them
 * with each method's cyclomatic complexity: a method holding a site and reaching the `mixed-cyclomatic` limit decides
 * AND does IO -- a `mixed` row.
 *
 * A call PERFORMS AN EFFECT when it is
 *  - an IO call of its own ([[IoCalls]]): the static entry points Coupling.Collaborators.EffectCalls lists (the system
 *    clock, the environment, files, processes, threads, randomness, the Mongo driver, an HTTP client), and a call on a
 *    handle of one the caller was given ([[HandleCalls]]: an injected `java.time.Clock`, a `Random`, an executor) -- but
 *    never logging or metrics ([[LogCalls]]: a method whose only effect is to log or count is not mixed); or
 *  - a call of a production method that reaches one: through its own calls, its lambdas' (`run$$anonfun$1`, read as
 *    the method's), a nested def's, and virtual dispatch -- a call on a trait reaches every implementation's method of
 *    that name (`movies.find(id)` on a `MovieRepository` reaches `MongoMovieRepository.find`'s driver calls).
 *
 * An ADAPTER's calls are no sites (its methods ARE the leaves): a top-level type that implements a production trait or
 * abstract class (a port) and makes an IO call itself, a type of the `clients` package (the clients layer,
 * test/resources/coupling-layers.tsv), or one whose source an `adapter<TAB>scala<TAB><path>` row of
 * test/resources/design-rules.tsv names (a source, or a directory ending in `/`). A COMPOSITION ROOT's are none either:
 * a type of the `modules` packages, and `AppLoader` (a `main` method is left out by the join, which sees its name).
 */
object MixedEffects {

  /** The logging and metrics calls: effects, but never the ones that make a method mixed. */
  val LogCalls: Seq[String] = Seq("org.slf4j.", "play.api.Logger", "io.prometheus.", "io.micrometer.",
    "java.io.PrintStream#print", "scala.Predef$#print", "scala.Console$#print")

  /** Calls on a handle to the world that the caller was handed: the clock, randomness, a process, an executor. */
  val HandleCalls: Seq[String] = Seq("java.time.Clock#", "java.time.InstantSource#", "java.time.Instant#now",
    "java.util.Random#next", "scala.util.Random#next", "java.lang.Process#", "java.util.concurrent.ExecutorService#",
    "java.util.concurrent.ScheduledExecutorService#", "java.util.concurrent.Executor#")

  /** The drivers, whose every call the coupling report counts (a class touching one is a collaborator), but of which
   *  only the calls that run a request are IO here ([[isDriverIo]]): a filter, an update or a request builder, a
   *  result's or an exception's accessor is a value. */
  val Drivers: Seq[String] = Seq("com.mongodb.", "org.mongodb.", "java.net.http.", "play.api.libs.ws.", "sttp.")

  /** Every IO call but the drivers': the coupling report's effect calls but logging and metrics, and the handles'. */
  val IoCalls: Seq[String] = Coupling.Collaborators.EffectCalls
    .filterNot(c => (LogCalls ++ Drivers).exists(l => c.startsWith(l) || l.startsWith(c))) ++ HandleCalls

  private def any(prefixes: Seq[String])(call: String): Boolean = prefixes.exists(p => call == p || call.startsWith(p))
  def isIo(call: String): Boolean = !any(LogCalls)(call) && (any(IoCalls)(call) || isDriverIo(call))

  /** A Mongo handle's own types (a collection, database, client, cursor or session), whose calls but the accessors
   *  run (or, the Scala driver's being lazy, describe) a database request. */
  private val MongoHandle = "(Mongo(Collection|Database|Client|Clients|Cursor|ChangeStreamCursor)|ClientSession|\\w*Iterable)\\$?".r
  private val Accessors = Set("namespace", "codecRegistry", "documentClass", "readPreference", "writeConcern", "readConcern", "name", "timeout")
  private def accessor(name: String): Boolean = name.startsWith("with") || name.startsWith("get") || Accessors(name)
  /** An Observable's calls that run it (`map` and `filter` only compose one). */
  private val Runs = Set("toFuture", "toFutureOption", "subscribe", "head", "headOption", "foreach")
  private val HttpRuns = Set("get", "post", "put", "patch", "delete", "head", "options", "execute", "stream", "send", "sendAsync")

  /** Whether a driver call runs a request: a Mongo handle's call but an accessor, an Observable run, an HTTP request
   *  sent (java.net.http's `HttpClient#send`, a Play WS request's verb, sttp's `send`). */
  def isDriverIo(call: String): Boolean = {
    val hash = call.indexOf('#')
    if (hash < 0) return false
    val owner = call.substring(0, hash)
    val name = call.substring(hash + 1).stripSuffix("()")
    val simple = owner.substring(owner.lastIndexOf('.') + 1)
    if (owner.startsWith("com.mongodb.") || owner.startsWith("org.mongodb."))
      MongoHandle.pattern.matcher(simple).matches && !accessor(name) || simple.contains("Observable") && Runs(name)
    else if (owner.startsWith("java.net.http.")) owner == "java.net.http.HttpClient" && name.startsWith("send")
    else (owner.startsWith("play.api.libs.ws.") && simple.contains("WSRequest") || owner.startsWith("sttp.")) && HttpRuns(name)
  }

  /** One production source: its path from the repository root and its class files. */
  final case class Source(path: String, classes: Seq[ClassReferences.Compiled])

  /** An effect performed at `path:line`, by the class file method `method` (`binary#name`), through `reaches`: the IO
   *  call itself, or `<production method> -> ... -> <IO call>`. */
  final case class Site(path: String, line: Int, method: String, reaches: String) {
    def row: String = s"$path\t$line\t$method\t$reaches"
  }

  /** A binary name's top-level class: the name to its first `$` past the package (`a.Foo$Bar$` -> `a.Foo`). */
  def topOf(binary: String): String = {
    val dot = binary.lastIndexOf('.')
    val dollar = binary.indexOf('$', dot + 1)
    if (dollar < 0) binary else binary.substring(0, dollar)
  }

  private def packageOf(name: String): String = name.substring(0, math.max(name.lastIndexOf('.'), 0))

  /** Whether `top` is a composition root: a type of the `modules` packages, or `AppLoader`. */
  def isRoot(top: String): Boolean = {
    val pkg = packageOf(top)
    pkg == "modules" || pkg.startsWith("modules.") || top.endsWith("AppLoader") && (top == "AppLoader" || top.endsWith(".AppLoader"))
  }

  /** Whether a source path is named by one of the `adapter scala` rows' paths (a source, or a directory ending `/`). */
  def adapterRow(path: String, rows: Seq[String]): Boolean = rows.exists(r => r == path || r.endsWith("/") && path.startsWith(r))

  /** The `adapter<TAB>scala<TAB><path><TAB><effects>` rows' paths of the design rules table's lines. */
  def adapterRows(designRules: Seq[String]): Seq[String] =
    designRules.map(_.split("\t")).collect { case cells if cells.length >= 3 && cells(0) == "adapter" && cells(1) == "scala" => cells(2) }

  private def isAbstractType(c: ClassReferences.Compiled): Boolean = c.shape.isInterface || c.shape.isAbstract
  private def isLambda(name: String): Boolean = name.contains("$anonfun$")

  /** The production class files, indexed: each class's methods by name, its subtypes, its supertypes. */
  private final class Index(sources: Seq[Source]) {
    val classes: Map[String, ClassReferences.Compiled] = sources.flatMap(_.classes).map(c => c.name -> c).toMap
    val methods: Map[String, Map[String, Seq[ClassReferences.Method]]] =
      classes.map { case (n, c) => n -> c.shape.methods.groupBy(_.name) }
    private def parents(c: ClassReferences.Compiled): Seq[String] = (c.shape.superName +: c.shape.interfaces).filter(classes.contains)
    val supertypes: Map[String, Seq[String]] = classes.map { case (n, c) => n -> parents(c) }
    val subtypes: Map[String, Seq[String]] =
      classes.values.toSeq.flatMap(c => parents(c).map(_ -> c.name)).groupBy(_._1).map { case (k, v) => k -> v.map(_._2) }

    private def closure(start: String, next: Map[String, Seq[String]]): Seq[String] = {
      val seen = scala.collection.mutable.LinkedHashSet(start)
      var frontier = Seq(start)
      while (frontier.nonEmpty) {
        frontier = frontier.flatMap(next.getOrElse(_, Nil)).filter(seen.add)
      }
      seen.toSeq
    }

    /** The production methods a call `owner#name` may run (`owner#name()` read as `owner#name`): the owner's own or
     *  an inherited one, and every subtype's override. */
    def targets(call: String): Seq[String] = memo.getOrElseUpdate(call, resolved(call))
    private val memo = scala.collection.mutable.Map.empty[String, Seq[String]]
    private def resolved(call: String): Seq[String] = {
      val hash = call.indexOf('#')
      if (hash < 0) return Nil
      val owner = call.substring(0, hash)
      val name = call.substring(hash + 1).stripSuffix("()")
      if (!classes.contains(owner)) return Nil
      val declaring = (closure(owner, supertypes) ++ closure(owner, subtypes)).distinct
      declaring.filter(c => methods(c).contains(name)).map(c => s"$c#$name")
    }

    /** A method's lambdas and the by-name or local bodies the compiler lifted into its class (`run$$anonfun$1`, and a
     *  bare `$anonfun$1` on its lines): its own code. */
    def lifted(owner: String, method: ClassReferences.Method): Seq[String] = {
      val (first, last) = method.lines
      // a default argument's getter only builds its lambda: it runs nothing
      if (method.name.contains("$default$")) return Nil
      methods(owner).values.flatten.toSeq.filter { m =>
        isLambda(m.name) && m.name != method.name && (m.name.startsWith(method.name + "$$anonfun$") ||
          m.name.startsWith("$anonfun$") && !isLambda(method.name) && first > 0 && m.lines._1 >= first && m.lines._1 <= last)
      }.map(m => s"$owner#${m.name}").distinct
    }
  }

  /** Each production method (`binary#name`, overloads as one) that reaches an IO call -> how: the IO call, or the
   *  production method it calls on the way. */
  private def reaching(index: Index): Map[String, String] = {
    val calls: Map[String, Seq[String]] = index.classes.toSeq.flatMap { case (owner, c) =>
      c.shape.methods.groupBy(_.name).map { case (name, ms) => s"$owner#$name" -> (ms.flatMap(_.calls) ++ ms.flatMap(index.lifted(owner, _))).distinct }
    }.toMap
    val reach = scala.collection.mutable.Map.empty[String, String]
    calls.foreach { case (m, cs) => cs.find(isIo).foreach(io => reach(m) = io) }
    // each call's production targets, once
    val edges: Map[String, Seq[String]] = calls.map { case (m, cs) =>
      m -> cs.flatMap(index.targets).distinct.filter(_ != m)
    }
    var changed = true
    while (changed) {
      changed = false
      edges.foreach { case (m, targets) =>
        if (!reach.contains(m)) targets.find(reach.contains).foreach { t => reach(m) = t; changed = true }
      }
    }
    reach.toMap
  }

  /** The IO path from a reaching method, `a#b -> c#d -> java.nio.file.Files#readAllBytes` (each method's step set
   *  once, to one reaching already: the path ends at its IO call). */
  private def path(from: String, reach: Map[String, String]): String = {
    val steps = Seq.newBuilder[String]
    var at = from
    while (reach.contains(at)) { at = reach(at); steps += at }
    steps.result().mkString(" -> ")
  }

  /** The adapters' top-level types: each implementing a production port and making an IO call itself, of the
   *  `clients` package, or in a source an `adapter scala` row names. */
  def adapters(sources: Seq[Source], rows: Seq[String]): Set[String] = {
    val all = sources.flatMap(_.classes).map(c => c.name -> c).toMap
    sources.flatMap { s =>
      s.classes.groupBy(c => topOf(c.name)).collect {
        case (top, classes) if adapterRow(s.path, rows) || packageOf(top) == "clients" || packageOf(top).startsWith("clients.") ||
          classes.exists(_.shape.methods.exists(_.calls.exists(isIo))) &&
            classes.exists(c => (c.shape.superName +: c.shape.interfaces).exists(p => all.get(p).exists(isAbstractType) && topOf(p) != top)) => top
      }
    }.toSet
  }

  /** Every effect site outside the adapters and the composition roots, by path and line (one a line). */
  def sites(sources: Seq[Source], adapterPaths: Seq[String]): Seq[Site] = {
    val index = new Index(sources)
    val reach = reaching(index)
    val skipped = adapters(sources, adapterPaths)
    val found = for {
      s <- sources
      c <- s.classes if !skipped(topOf(c.name)) && !isRoot(topOf(c.name))
      m <- c.shape.methods
      (call, line) <- m.sites if line > 0
      how <- (if (isIo(call)) Some(call) else index.targets(call).find(reach.contains).map(t => s"$t -> ${path(t, reach)}")).toSeq
    } yield Site(s.path, line, s"${c.name}#${m.name}", how)
    found.groupBy(s => (s.path, s.line)).values.map(_.minBy(s => (s.reaches.length, s.reaches))).toSeq.sortBy(s => (s.path, s.line))
  }
}
