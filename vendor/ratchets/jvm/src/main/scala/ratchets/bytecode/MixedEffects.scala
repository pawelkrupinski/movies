package ratchets.bytecode

/** THE EFFECT SITES of the Scala `mixed`, `clock-reads` and `repeat-reads` measures and THE EFFECT TOUCHES of the
  * `effect` rule (core CLAUDE.md, "Code quality ratchets"; `sbt effectSites`, bin/quality-report), read from the
  * production class files. Ported from the movies repository's project/MixedEffects.scala (2026-12-17, lane a1); the
  * quality module's ratchets.quality.MixedMethods joins the sites with each method's decisions.
  *
  * A call PERFORMS AN EFFECT when it is
  *   - an IO call of its own ([[IoCalls]]): the static entry points Coupling.Collaborators.EffectCalls lists (the
  *     system clock, the environment, files, processes, threads, the JDBC and Hikari pools, an HTTP client) and a call
  *     on a handle of one the caller was given ([[HandleCalls]]: an injected `java.time.Clock`, a `Random`, an
  *     executor), a database or HTTP request run ([[isDriverIo]]: a Quill context's `execute*` and `transaction`, a
  *     JDBC statement run, an HTTP request sent), or a vendor SDK's request ([[ClientLibraries]]) -- but never logging,
  *     metrics or error reporting ([[LogCalls]]) and never the hand-over of a task to an executor ([[HandOvers]]: the
  *     task's lambda body is the effect, charged at that body); or
  *   - a call of a production method that reaches one: through its own calls, its lambdas' (`run$$anonfun$1`, read as
  *     the method's), and virtual dispatch -- a call on a trait reaches every implementation's method of that name
  *     (`repository.find(id)` on a `DepositRepo` reaches `QuillDepositRepo.find`'s Quill call).
  *
  * Building a ZIO effect is a description, not a run, but core's IO is written as ZIO descriptions: a method composing
  * `repository.find(id)` with a decision decides and does IO in one place, as the measures mean it. ZIO's own services
  * (`zio.Clock`, `zio.System`) are injected through ZIO's environment and are no `effect` touch.
  *
  * An ADAPTER's calls are no sites (its methods ARE the leaves), and a COMPOSITION ROOT's are none either: the sources
  * an `adapter` or `root` row of quality/baselines/effect-rules.tsv names by glob, each with its reviewed reason
  * (repositories, clients, the clock port, configuration readers; `Main`, the wiring). A `main` method is left out by
  * the quality module's join, which sees its name.
  *
  * A REQUEST HANDLER (a lambda handed to an endpoint interpreter's `toRoute*` or Tapir's `serverLogic*`) is a unit of
  * work of its own, as a task is ([[requestOf]]): its sites say which handler, and a call that only builds a route
  * reaches the interpreter's per-request reads, which are none of the building method's.
  */
object MixedEffects {

  private def any(prefixes: Seq[String])(call: String): Boolean = prefixes.exists(p => call == p || call.startsWith(p))

  /** The logging, metrics and error-reporting calls: effects, but never the ones that make a method mixed. */
  val LogCalls: Seq[String] = Seq(
    "org.slf4j.",
    "com.typesafe.scalalogging.",
    "io.prometheus.",
    "io.micrometer.",
    "io.sentry.",
    "java.io.PrintStream#print",
    "scala.Predef$#print",
    "scala.Console$#print"
  )

  /** Calls on a handle to the world that the caller was handed: the clock, randomness, a process, an executor. */
  val HandleCalls: Seq[String] = Seq(
    "java.time.Clock#",
    "java.time.InstantSource#",
    "java.time.Instant#now",
    "java.util.Random#next",
    "scala.util.Random#next",
    "java.lang.Process#",
    "java.util.concurrent.ExecutorService#",
    "java.util.concurrent.ScheduledExecutorService#",
    "java.util.concurrent.Executor#"
  )

  /** The drivers, of which only the calls that run a request are IO here ([[isDriverIo]]): a query built, a request
    * built, a result's accessor is a value.
    */
  val Drivers: Seq[String] = Seq("io.getquill.", "java.sql.", "java.net.http.", "sttp.client3.")

  /** The vendor SDKs core's clients wrap, whose service calls each make a request: Kraken through XChange, bitcoind's
    * RPC, Tron's gRPC wrapper, Auth0, mail and Flyway. Only their service types are listed; their DTOs are values.
    */
  val ClientLibraries: Seq[String] = Seq(
    "org.knowm.xchange.service.",
    "org.bitcoins.rpc.client.",
    "org.tron.trident.core.ApiWrapper#",
    "com.auth0.client.",
    "com.auth0.net.Request#execute",
    "com.auth0.jwk.JwkProvider#get",
    "org.apache.commons.mail.Email#send",
    "org.flywaydb.core.Flyway#migrate",
    "org.apache.pekko.http.scaladsl.HttpExt#singleRequest"
  )

  /** Every IO call but the drivers': the coupling report's effect calls but logging and metrics, the handles' and the
    * vendor SDKs'.
    */
  val IoCalls: Seq[String] = Coupling.Collaborators.EffectCalls
    .filterNot(c => (LogCalls ++ Drivers).exists(l => c.startsWith(l) || l.startsWith(c))) ++ HandleCalls ++
    ClientLibraries

  /** The calls that hand a task (a lambda, a Runnable, a by-name body) to another thread or queue: an executor's
    * `execute`, `submit`, `invoke*` and `schedule*`, `CompletableFuture`'s `*Async` starters, a
    * `scala.concurrent.Future { ... }`. They run nothing themselves: the TASK's body is the effect, charged where the
    * lambda is defined.
    */
  val HandOvers: Seq[String] = Seq(
    "java.util.concurrent.Executor#execute",
    "java.util.concurrent.ExecutorService#submit",
    "java.util.concurrent.ExecutorService#invoke",
    "java.util.concurrent.ScheduledExecutorService#schedule",
    "java.util.concurrent.CompletableFuture#supplyAsync",
    "java.util.concurrent.CompletableFuture#runAsync",
    "scala.concurrent.Future$#apply"
  )

  /** Whether a call performs IO: a direct touch of the clock, a process or the environment ([[touchOf]]) always does.
    */
  def isIo(call: String): Boolean =
    !any(LogCalls)(call) && !any(HandOvers)(call) && (any(IoCalls)(call) || isDriverIo(call) || touchOf(call).nonEmpty)

  private val HttpRuns = Set("send", "sendAsync")

  /** A dynamic Quill query's run (`RunDynamicExecution`, what `ctx.run` of a `DynamicQuery` compiles to): IO the sites
    * do not see yet (making it a site is a re-measure of every effect measure). It counts only where an adapter method
    * is asked whether it does IO of its own besides the clock (`stamping`): QuillOrdersRepo.getOpenOrders' query window
    * read the clock as its callers' second read (lane r-rd, 2026-12-17).
    */
  def runsDynamicQuery(call: String): Boolean = call.startsWith("io.getquill.context.RunDynamicExecution$#")

  /** Whether a driver call runs a request: a Quill context's `execute*` or `transaction`, a JDBC statement or
    * connection run, an HTTP request sent (java.net.http's `HttpClient#send`, sttp's `send`).
    */
  def isDriverIo(call: String): Boolean = {
    val hash = call.indexOf('#')
    if (hash < 0) return false
    val owner = call.substring(0, hash)
    val name = call.substring(hash + 1).stripSuffix("()")
    if (owner.startsWith("io.getquill.")) name.startsWith("execute") || name == "transaction"
    else if (owner.startsWith("java.sql."))
      name.startsWith("execute") || name == "prepareStatement" || name == "commit" || name == "rollback"
    else if (owner.startsWith("java.net.http.")) owner == "java.net.http.HttpClient" && HttpRuns(name)
    else owner.startsWith("sttp.client3.") && HttpRuns(name)
  }

  /** One production source: its path from the repository root and its class files. */
  final case class Source(path: String, classes: Seq[ClassReferences.Compiled])

  /** An effect performed at `path:line`, by the class file method `method` (`binary#name`), through `reaches`: the IO
    * call itself, or `<production method> -> ... -> <IO call>`. `entry`: the source it reads or writes ([[entryOf]]).
    * `stamping`: the entry is an adapter's method that performs other IO too. `task`: `body` or `through` ([[taskOf]]),
    * else `request:<handler>` or `serving` ([[requestOf]]). `operands`: what the call in `method` itself reads as its
    * receiver and arguments (ClassReferences.Operands; empty when none is resolved).
    */
  final case class Site(
      path: String,
      line: Int,
      method: String,
      reaches: String,
      entry: String = "",
      stamping: Boolean = false,
      task: String = "",
      operands: String = "") {
    def row: String =
      s"$path\t$line\t$method\t$reaches\t$entry\t${if (stamping) "stamping" else ""}\t$task\t$operands"
  }

  /** How a site relates to a TASK handed to a scheduler or executor: `body` when its own method is a task's, `through`
    * when its path runs into one (the call that arms a task reaches the task's reads, which run later, as a unit of
    * work of their own), else empty.
    */
  def taskOf(method: String, steps: Seq[String], taskBodies: Set[String]): String = {
    def within(name: String): Boolean = taskBodies.exists(t => name == t || name.startsWith(t + "$$anonfun$"))
    if (within(method)) "body" else if (steps.exists(within)) "through" else ""
  }

  /** The calls that turn a REQUEST HANDLER into a route: the repository's endpoint interpreters' `toRoute*` (its
    * `route-builder` prefixes, rows of the effect rules) and Tapir's `serverLogic*`. The handler runs once a request, a unit of work of its own (a Play action in movies is one method
    * per request; a Tapir controller's `routes` value builds every endpoint's handler in one member), and the route
    * built runs the interpreter's own reads (authentication) per request too, never while the route is built.
    */
  def isRouteBuilder(call: String, ownPrefixes: Seq[String]): Boolean = {
    val hash = call.indexOf('#')
    hash > 0 && (ownPrefixes.exists(call.startsWith) || call.startsWith("sttp.tapir.")) && {
      val name = call.substring(hash + 1).stripSuffix("()")
      name.startsWith("toRoute") || name.startsWith("serverLogic")
    }
  }

  /** The prefix of a site's `task` naming the request handler (`owner#lambda`) its method is or is nested in. */
  val RequestPrefix = "request:"

  /** The `task` of a site that only BUILDS a route: its path runs into a [[isRouteBuilder]] call, whose reads run per
    * request, in the interpreter, never in the method building the route.
    */
  val Serving = "serving"

  /** How a site relates to a REQUEST HANDLER: `request:<handler>` when its own method is a handler's lambda (or the
    * `$anonfun$adapted$N` bridge calling it, [[Index]]'s requestHandlers) or nested in one, [[Serving]] when its path
    * runs into a route builder or a handler (a method building routes, called by the member that serves them), else
    * empty.
    */
  def requestOf(method: String, steps: Seq[String], handlers: Set[String], routePrefixes: Seq[String]): String = {
    def handlerOf(name: String): Option[String] =
      handlers.find(h => name == h || name.startsWith(h + "$$anonfun$"))
    handlerOf(method) match {
      case Some(handler)                                                                  => RequestPrefix + handler
      case None if steps.exists(step => isRouteBuilder(step, routePrefixes) || handlerOf(step).nonEmpty) => Serving
      case None                                                                           => ""
    }
  }

  /** The wall-clock reads: an injected clock's calls, `System.currentTimeMillis`, a `java.time` type's `now`. */
  def isClockCall(call: String): Boolean =
    call.startsWith("java.time.Clock#") || call.startsWith("java.time.InstantSource#") ||
      call.startsWith("java.lang.System#currentTimeMillis") ||
      call.startsWith("java.time.") && call.stripSuffix("()").endsWith("#now")

  /** The source a site reads or writes (the repeated-read measure's unit): the first method of its path in an adapter's
    * type, else the last production method before the IO call, else the IO call itself.
    */
  def entryOf(reaches: String, adapter: String => Boolean): String = {
    val steps = reaches.split(" -> ").map(_.stripSuffix("()")).toSeq
    steps.init
      .find(step => adapter(topOf(step.takeWhile(_ != '#'))))
      .orElse(steps.init.lastOption)
      .getOrElse(steps.last)
  }

  /** A binary name's top-level class: the name to its first `$` past the package (`a.Foo$Bar$` -> `a.Foo`). */
  def topOf(binary: String): String = {
    val dot = binary.lastIndexOf('.')
    val dollar = binary.indexOf('$', dot + 1)
    if (dollar < 0) binary else binary.substring(0, dollar)
  }

  /** THE EFFECT RULES TABLE (quality/baselines/effect-rules.tsv): which sources are adapters and composition roots,
    * each a glob over the source's path from the repository root, the repository's own helpers that arm a by-name task
    * on an executor or scheduler (`task-armer`: a lambda handed to one is a task, a unit of work of its own, as the
    * `Runnable` a scheduler is handed is), the package prefixes whose `toRoute*` calls turn a request handler into a
    * route (`route-builder`), and the `mixed-cyclomatic` limit.
    */
  final case class Rules(
      adapters: Seq[String],
      roots: Seq[String],
      taskArmers: Set[String] = Set.empty,
      routeBuilderPrefixes: Seq[String] = Nil) {
    private def matchers(globs: Seq[String]) =
      globs.map(g => java.nio.file.FileSystems.getDefault.getPathMatcher("glob:" + g))
    private lazy val adapterMatchers = matchers(adapters)
    private lazy val rootMatchers = matchers(roots)
    private def matches(path: String, of: Seq[java.nio.file.PathMatcher]): Boolean = {
      val p = java.nio.file.Paths.get(path)
      of.exists(_.matches(p))
    }
    def isAdapter(path: String): Boolean = matches(path, adapterMatchers)
    def isRoot(path: String): Boolean = matches(path, rootMatchers)
  }

  object Rules {

    /** The table's `adapter<TAB><glob><TAB><why>`, `repository` (the repository layer: an adapter too) and
      * `root<TAB><glob><TAB><why>` rows; a row without its why is refused, as is a table naming no adapter (an empty
      * table would count every repository as mixed).
      */
    def parse(lines: Seq[String]): Rules = {
      val rows = lines.filterNot(l => l.trim.isEmpty || l.startsWith("#")).map(_.split("\t", -1).toSeq)
      val bad = rows.filter(r =>
        Set("adapter", "repository", "root", "task-armer", "route-builder")(r.head) && (r.size < 3 || r(2).trim.length < 20))
      if (bad.nonEmpty)
        throw new IllegalArgumentException(s"effect-rules.tsv: rows without a reason: ${bad.map(_.mkString(" "))}")
      val rules = Rules(
        rows.collect { case r if r.head == "adapter" || r.head == "repository" => r(1) },
        rows.collect { case r if r.head == "root" => r(1) },
        rows.collect { case r if r.head == "task-armer" => r(1) }.toSet,
        rows.collect { case r if r.head == "route-builder" => r(1) })
      if (rules.adapters.isEmpty) throw new IllegalArgumentException("effect-rules.tsv names no adapter")
      rules
    }
  }

  private def isLambda(name: String): Boolean = name.contains("$anonfun$")

  /** The production class files, indexed: each class's methods by name, its subtypes, its supertypes. */
  final private class Index(sources: Seq[Source], rules: Rules) {
    val classes: Map[String, ClassReferences.Compiled] = sources.flatMap(_.classes).map(c => c.name -> c).toMap
    val methods: Map[String, Map[String, Seq[ClassReferences.Method]]] =
      classes.map { case (n, c) => n -> c.shape.methods.groupBy(_.name) }
    private def parents(c: ClassReferences.Compiled): Seq[String] =
      (c.shape.superName +: c.shape.interfaces).filter(classes.contains)

    /** Every task's body (`owner#name`): a lambda built as a `Runnable` or `Callable` or handed to a task armer of the rules
      * member, the `run` or `call` of a class implementing one.
      */
    val taskBodies: Set[String] = classes.flatMap { case (owner, c) =>
      c.shape.methods
        .flatMap(m => m.tasks ++ m.handedTo.collect { case (lambda, callee) if rules.taskArmers(callee) => lambda })
        .map(t => s"$owner#$t") ++
        c.shape.interfaces.collect {
          case "java.lang.Runnable"            => s"$owner#run"
          case "java.util.concurrent.Callable" => s"$owner#call"
        }
    }.toSet

    /** Every request handler's body (`owner#name`): a lambda handed to a [[isRouteBuilder]] call, and the lambda an
      * `$anonfun$adapted$N` bridge calls (the bridge only casts the erased arguments; the handler's own body, which a
      * method reference makes a call of the method, is the `$anonfun$M` it calls: M is no N, the two are counted
      * apart).
      */
    val requestHandlers: Set[String] = classes.flatMap { case (owner, c) =>
      c.shape.methods.flatMap(_.handedTo.collect { case (lambda, callee) if isRouteBuilder(callee, rules.routeBuilderPrefixes) => lambda }).flatMap {
        lambda =>
          s"$owner#$lambda" +: bridgedTo(owner, lambda)
      }
    }.toSet

    /** The lambdas of `owner` an `$anonfun$adapted$N` bridge calls (`owner#name`); none for another method. */
    private def bridgedTo(owner: String, bridge: String): Seq[String] =
      if (!bridge.contains("$anonfun$adapted$")) Nil
      else
        methods(owner)
          .getOrElse(bridge, Nil)
          .flatMap(_.calls)
          .toSeq
          .collect {
            case call if call.startsWith(owner + "#") && isLambda(call) && !call.contains("$anonfun$adapted$") =>
              call.stripSuffix("()")
          }
          .distinct
    val supertypes: Map[String, Seq[String]] = classes.map { case (n, c) => n -> parents(c) }
    val subtypes: Map[String, Seq[String]] =
      classes.values.toSeq.flatMap(c => parents(c).map(_ -> c.name)).groupBy(_._1).map { case (k, v) =>
        k -> v.map(_._2)
      }

    private def closure(start: String, next: Map[String, Seq[String]]): Seq[String] = {
      val seen = scala.collection.mutable.LinkedHashSet(start)
      var frontier = Seq(start)
      while (frontier.nonEmpty) frontier = frontier.flatMap(next.getOrElse(_, Nil)).filter(seen.add)
      seen.toSeq
    }

    /** The production methods a call `owner#name` may run: a method of the receiver's static type -- its own, else the
      * nearest ancestors' that it inherits -- and every subtype's override. A constructor, a lambda and a private
      * method are never virtual: they run in the one class that declares them.
      */
    def targets(call: String): Seq[String] = memo.getOrElseUpdate(call, resolved(call))
    private val memo = scala.collection.mutable.Map.empty[String, Seq[String]]
    private def resolved(call: String): Seq[String] = {
      val hash = call.indexOf('#')
      if (hash < 0) return Nil
      val owner = call.substring(0, hash)
      val name = call.substring(hash + 1).stripSuffix("()")
      if (!classes.contains(owner)) return Nil
      if (nonVirtual(owner, name)) return if (methods(owner).contains(name)) Seq(s"$owner#$name") else Nil
      val inherited = if (methods(owner).contains(name)) Seq(owner) else nearestDeclaring(owner, name)
      (inherited ++ closure(owner, subtypes).filter(c => methods(c).contains(name))).distinct.map(c => s"$c#$name")
    }

    private def nonVirtual(owner: String, name: String): Boolean =
      name == "<init>" || name == "<clinit>" || isLambda(name) ||
        methods.get(owner).flatMap(_.get(name)).exists(_.forall(_.isPrivate))

    /** The first ancestors (by distance) that declare `name`: the ones an inheriting class runs. */
    private def nearestDeclaring(owner: String, name: String): Seq[String] = {
      var frontier = supertypes.getOrElse(owner, Nil)
      val seen = scala.collection.mutable.Set(owner)
      while (frontier.nonEmpty) {
        val found = frontier.filter(c => methods(c).contains(name))
        if (found.nonEmpty) return found
        seen ++= frontier
        frontier = frontier.flatMap(supertypes.getOrElse(_, Nil)).filterNot(seen).distinct
      }
      Nil
    }

    /** Whether a call `owner#<init>` builds a production class taking a `scala.Function0` (a by-name parameter). */
    private def takesThunk(call: String): Boolean = {
      val hash = call.indexOf('#')
      // only a constructor keeps a thunk; a by-name argument of a method runs at once, like a library combinator's
      // (`getOrElse`, `Try`), and stays its caller's
      hash > 0 && call.substring(hash + 1).stripSuffix("()") == "<init>" && methods
        .get(call.substring(0, hash))
        .flatMap(_.get("<init>"))
        .exists(_.exists(m => m.descriptor.takeWhile(_ != ')').contains("Lscala/Function0;")))
    }

    /** The lambdas a method hands to a production constructor as a by-name argument or thunk: kept and evaluated by the
      * built object, not here -- its `Function0#apply` is where their effect is charged.
      */
    def deferred(method: ClassReferences.Method): Seq[String] =
      if (method.thunks.nonEmpty && method.calls.exists(takesThunk)) method.thunks else Nil

    /** Every deferred thunk of a class, with the lambdas nested in it. */
    def deferredIn(owner: String): Set[String] = deferredMemo.getOrElseUpdate(owner, deferredOf(owner))
    private val deferredMemo = scala.collection.mutable.Map.empty[String, Set[String]]
    private def deferredOf(owner: String): Set[String] = {
      val roots = methods(owner).values.flatten.flatMap(deferred).toSet
      methods(owner).keys.filter(n => roots.exists(r => n == r || n.startsWith(r + "$$anonfun$"))).toSet
    }

    /** Each method evaluating a thunk handed to its class's constructor -> the thunks (`owner#lambda`) it may evaluate.
      */
    lazy val evaluators: Map[String, Seq[String]] = {
      val pairs = for {
        (owner, byName) <- methods.toSeq
        method <- byName.values.flatten
        thunk <- deferred(method)
        call <- method.calls.filter(takesThunk).toSeq
        target = call.substring(0, call.indexOf('#'))
        evaluating <- methods(target).keys.filter(applies(target, _)).toSeq
      } yield s"$target#$evaluating" -> s"$owner#$thunk"
      pairs.groupBy(_._1).map { case (k, v) => k -> v.map(_._2).distinct }
    }
    private def applies(owner: String, name: String): Boolean =
      methods(owner)(name).exists(_.calls.exists(c => c == "scala.Function0#apply" || c == "scala.Function0#apply()"))

    /** A lazy val's initializer: a class's `x$lzyINITn`, or a trait's `x` that a subtype's `x$lzyINITn` runs. */
    private def isLazyInit(owner: String, method: ClassReferences.Method): Boolean =
      method.name.contains("$lzyINIT") || classes(owner).shape.isInterface && lazyInitNames(owner).contains(method.name)
    private def lazyInitNames(owner: String): Set[String] = lazyMemo.getOrElseUpdate(
      owner,
      closure(owner, subtypes)
        .flatMap(c => methods(c).keys)
        .collect { case name if name.contains("$lzyINIT") => name.substring(0, name.indexOf("$lzyINIT")) }
        .toSet
    )
    private val lazyMemo = scala.collection.mutable.Map.empty[String, Set[String]]

    /** The lambdas a LAZY VAL's initializer hands to a production method or constructor: the built object keeps them,
      * the initializer runs none, so they are not its code.
      */
    def keptLambdas(owner: String, method: ClassReferences.Method): Set[String] =
      if (!isLazyInit(owner, method)) Set.empty
      else
        method.handedTo.collect {
          case (lambda, callee) if classes.contains(callee.takeWhile(_ != '#')) => lambda
        }.toSet

    /** A method's lambdas and the by-name or local bodies the compiler lifted into its class (`run$$anonfun$1`, and a
      * bare `$anonfun$1` on its lines): its own code, but the thunks it hands to production code.
      */
    def lifted(owner: String, method: ClassReferences.Method): Seq[String] = {
      val handedOn = deferredIn(owner)
      val keptHere = keptLambdas(owner, method)
      val (first, last) = method.lines
      // a default argument's getter only builds its lambda: it runs nothing
      if (method.name.contains("$default$")) return Nil
      methods(owner).values.flatten.toSeq
        .filter { m =>
          isLambda(m.name) && m.name != method.name && (m.name.startsWith(method.name + "$$anonfun$") ||
            m.name.startsWith("$anonfun$") && !isLambda(method.name) && first > 0 && m.lines._1 >= first &&
            m.lines._1 <= last)
        }
        .filterNot(m => handedOn(m.name) || keptHere.exists(k => m.name == k || m.name.startsWith(k + "$$anonfun$")))
        .map(m => s"$owner#${m.name}")
        .distinct
    }
  }

  /** Each production method (`binary#name`, overloads as one) that reaches an IO call -> how: the IO call, or the
    * production method it calls on the way.
    */
  private def reaching(index: Index, io: String => Boolean): Map[String, String] = {
    val calls: Map[String, Seq[String]] = index.classes.toSeq.flatMap { case (owner, c) =>
      c.shape.methods.groupBy(_.name).map { case (name, ms) =>
        // a lambda a lazy val's initializer only hands on is named by its call (the indy's method handle) too
        val keptCalls = ms.flatMap(m => index.keptLambdas(owner, m)).map(l => s"$owner#$l").toSet
        s"$owner#$name" -> (ms.flatMap(_.calls).filterNot(keptCalls) ++ ms.flatMap(index.lifted(owner, _))).distinct
      }
    }.toMap
    val reach = scala.collection.mutable.Map.empty[String, String]
    calls.foreach { case (m, cs) => cs.find(io).foreach(call => reach(m) = call) }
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

  /** The IO path from a reaching method, `a#b -> c#d -> java.nio.file.Files#readAllBytes`. */
  private def path(from: String, reach: Map[String, String]): String = {
    val steps = Seq.newBuilder[String]
    var at = from
    while (reach.contains(at)) { at = reach(at); steps += at }
    steps.result().mkString(" -> ")
  }

  /** The top-level types of the sources `of` names (the adapters: each in a source an `adapter` row names). */
  def skippedTypes(sources: Seq[Source], of: String => Boolean): Set[String] =
    sources.filter(s => of(s.path)).flatMap(_.classes.map(c => topOf(c.name))).toSet

  /** The method a site's path starts with: `a.Stamps#now -> java.time.Clock#instant` is `now`. */
  def calledName(reaches: String): String = {
    val first = reaches.split(" -> ").head
    first.substring(first.indexOf('#') + 1).stripSuffix("()")
  }

  /** Every effect site outside the adapters and the composition roots, by path and line (one a line and called name).
    */
  def sites(sources: Seq[Source], rules: Rules): Seq[Site] = {
    val index = new Index(sources, rules)
    val reach = reaching(index, isIo)
    val adapters = skippedTypes(sources, rules.isAdapter)
    // the methods reaching IO other than the clock: an adapter method among them stamps its OWN operation
    val reachesOther = reaching(index, c => (isIo(c) || runsDynamicQuery(c)) && !isClockCall(c))
    def evaluated(owner: String, method: String): Option[String] =
      index.evaluators.getOrElse(s"$owner#$method", Nil).find(reach.contains).map(t => s"$t -> ${path(t, reach)}")
    def how(owner: String, m: ClassReferences.Method, call: String): Option[String] =
      if (isIo(call)) Some(call)
      else if (call == "scala.Function0#apply" || call == "scala.Function0#apply()") evaluated(owner, m.name)
      else index.targets(call).find(reach.contains).map(t => s"$t -> ${path(t, reach)}")
    val found = for {
      s <- sources if !rules.isAdapter(s.path) && !rules.isRoot(s.path)
      c <- s.classes
      handedOn = index.deferredIn(c.name)
      m <- c.shape.methods if !handedOn(m.name)
      (call, line) <- m.sites if line > 0
      reaches <- how(c.name, m, call)
      entry = entryOf(reaches, adapters)
    } yield Site(
      s.path,
      line,
      s"${c.name}#${m.name}",
      reaches,
      entry,
      stamping = adapters(topOf(entry.takeWhile(_ != '#'))) && reachesOther.contains(entry),
      task = {
        val steps = reaches.split(" -> ").toSeq.map(_.stripSuffix("()")).init
        val method = s"${c.name}#${m.name}"
        taskOf(method, steps, index.taskBodies) match {
          case ""   => requestOf(method, steps, index.requestHandlers, rules.routeBuilderPrefixes)
          case task => task
        }
      },
      operands = m.operands.getOrElse((call, line), "")
    )
    // one a line and called method: a pure decision's call on a line is told from an effect's by the names there
    found
      .groupBy(s => (s.path, s.line, calledName(s.reaches)))
      .values
      .map(_.minBy(s => (s.reaches.length, s.reaches)))
      .toSeq
      .sortBy(s => (s.path, s.line, s.reaches))
  }

  /** THE `effect` RULE's touches (movies' design lint `effect`, for Scala): the clock, a process or the environment
    * touched directly -- no injected handle -- outside an adapter or composition root. `kind`: `clock` (a no-argument
    * `java.time` `now()`, `System.currentTimeMillis`, the system `java.time.Clock` made), `process` (`ProcessBuilder`,
    * `Runtime.exec`, `scala.sys.process`) or `environment` (`System.getenv` / `getProperty`, `sys.env`, `sys.props`,
    * `scala.util.Properties`' env and prop readers, a configuration loaded from the environment: `ConfigFactory.load`,
    * PureConfig's `ConfigSource.default`). `java.time.Instant.now(clock)` reads an injected clock: no touch. A
    * monotonic `System.nanoTime` times a duration: no touch.
    */
  final case class Touch(path: String, line: Int, kind: String, call: String) {
    def row: String = s"$path\t$line\t$kind\t$call"
  }

  /** Which of the three a direct call touches, if any. */
  def touchOf(call: String): Option[String] =
    if (
      call == "java.lang.System#currentTimeMillis" || call.startsWith("java.time.Clock#system") ||
      call.startsWith("java.time.") && call.endsWith("#now()")
    ) Some("clock")
    else if (
      call.startsWith("java.lang.ProcessBuilder#") || call.startsWith("java.lang.Runtime#exec") ||
      call.startsWith("scala.sys.process.")
    ) Some("process")
    else if (
      Seq(
        "java.lang.System#getenv",
        "java.lang.System#getProperty",
        "java.lang.System#getProperties",
        "scala.sys.package$#env",
        "scala.sys.package$#props",
        "scala.util.Properties$#env",
        "scala.util.Properties$#prop",
        "com.typesafe.config.ConfigFactory#load",
        "pureconfig.ConfigSource$#default"
      ).exists(call.startsWith)
    ) Some("environment")
    else None

  /** Every direct touch outside the adapters and composition roots, one a source line and kind. */
  def touches(sources: Seq[Source], rules: Rules): Seq[Touch] =
    (for {
      s <- sources if !rules.isAdapter(s.path) && !rules.isRoot(s.path)
      c <- s.classes
      m <- c.shape.methods
      (call, line) <- m.sites if line > 0
      kind <- touchOf(call)
    } yield Touch(s.path, line, kind, call.stripSuffix("()")))
      .groupBy(t => (t.path, t.line, t.kind))
      .values
      .map(_.minBy(_.call))
      .toSeq
      .sortBy(t => (t.path, t.line, t.kind))
}
