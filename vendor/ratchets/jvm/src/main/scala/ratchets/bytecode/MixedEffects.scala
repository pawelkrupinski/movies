package ratchets.bytecode

import ratchets.config.Knowledge

/** THE EFFECT SITES of the Scala `mixed`, `clock-reads` and `repeat-reads` measures and THE EFFECT TOUCHES of the
  * `effect` rule (`sbt effectSites`, bin/quality-report), read from the
  * production class files. Ported from the earlier standalone tool (2026-12-17); the
  * quality module's ratchets.quality.MixedMethods joins the sites with each method's decisions.
  *
  * A call PERFORMS AN EFFECT when it is
  *   - an IO call of its own ([[Judge]]): the static entry points the profiles' `effect-call` rows list (the
  *     system clock, the environment, files, processes, threads, the JDBC and Hikari pools, an HTTP client) and a call
  *     on a handle of one the caller was given ([[HandleCalls]]: an injected `java.time.Clock`, a `Random`, an
  *     executor), a database or HTTP request run (a `driver-run` row of a profile: a Quill context's `execute*` and `transaction`, a
  *     JDBC statement run, an HTTP request sent), or a vendor SDK's request (a `client-call` row) -- but never logging,
  *     metrics or error reporting (a `log-call` row) and never the hand-over of a task to an executor ([[HandOvers]]: the
  *     task's lambda body is the effect, charged at that body); or
  *   - a call of a production method that reaches one: through its own calls, its lambdas' (`run$$anonfun$1`, read as
  *     the method's), and virtual dispatch -- a call on a trait reaches every implementation's method of that name
  *     (`repository.find(id)` on an `OrderRepo` reaches `QuillOrderRepo.find`'s Quill call).
  *
  * Building a ZIO effect is a description, not a run, but IO written as ZIO descriptions: a method composing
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

  /** What counts as IO for one repository: the calls the [[Knowledge]] of its profiles name, and the JDK's handles. */
  final class Judge(val knowledge: Knowledge) {

    /** Every IO call but the drivers': the `effect-call` rows but logging and metrics, the handles' and the vendor SDKs'
      * (`client-call`).
      */
    private val ioCalls: Seq[String] =
      knowledge.effectCalls
        .filterNot(c => (knowledge.logCalls ++ knowledge.driverOwners).exists(l => c.startsWith(l) || l.startsWith(c))) ++
        HandleCalls ++ knowledge.clientCalls

    /** Whether a call performs IO: a direct touch of the clock, a process or the environment ([[touchOf]]) always does. */
    def isIo(call: String): Boolean =
      !any(knowledge.logCalls)(call) && !any(HandOvers)(call) &&
        (any(ioCalls)(call) || knowledge.isDriverRun(call) || touchOf(call).nonEmpty)

    /** A dynamic statement's run (a `dynamic-run` row): IO the sites do not see yet (making it a site is a re-measure of
      * every effect measure). It counts only where an adapter method is asked whether it does IO of its own besides the
      * clock (`stamping`): a repository method's query window read the clock as its callers' second read (lane r-rd,
      * 2026-12-17).
      */
    def runsDynamicQuery(call: String): Boolean = knowledge.dynamicRuns.exists(call.startsWith)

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
        (Seq(
          "java.lang.System#getenv",
          "java.lang.System#getProperty",
          "java.lang.System#getProperties",
          "scala.sys.package$#env",
          "scala.sys.package$#props",
          "scala.util.Properties$#env",
          "scala.util.Properties$#prop") ++ knowledge.environmentTouches).exists(call.startsWith)
      ) Some("environment")
      else None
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
    * `route-builder` prefixes, rows of the effect rules) and Tapir's `serverLogic*`. The handler runs once a request, a unit of work of its own (a Play action is one method
    * per request; a Tapir controller's `routes` value builds every endpoint's handler in one member), and the route
    * built runs the interpreter's own reads (authentication) per request too, never while the route is built.
    */
  def isRouteBuilder(call: String, ownPrefixes: Seq[String]): Boolean = {
    val hash = call.indexOf('#')
    hash > 0 && ownPrefixes.exists(call.startsWith) && {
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
      .getOrElse(steps.lastOption.getOrElse(reaches))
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
      routeBuilderPrefixes: Seq[String] = Nil,
      knowledge: Knowledge = Knowledge.Base,
      adapterShapes: Set[AdapterShape] = Set.empty,
      siteRules: Set[SiteRule] = Set.empty) {

    /** What counts as IO here: the JDK's and the enabled profiles' calls. */
    lazy val judge: Judge = new Judge(knowledge)

    /** The prefixes whose `toRoute*` / `serverLogic*` calls build a route: the repository's own and the profiles'. */
    def routeBuilders: Seq[String] = routeBuilderPrefixes ++ knowledge.routeBuilders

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

  /** A type that is an ADAPTER by its shape, wherever its source is (the effect rules' `adapter-by-shape` rows; none by
    * default): `PortWithIo` (`port-with-io`), a top-level type implementing a production PORT -- an abstract type
    * declaring, itself or by inheritance, an operation beyond the [[LifecycleMethods]] -- and making an IO call itself.
    */
  enum AdapterShape(val name: String) {
    case PortWithIo extends AdapterShape("port-with-io")
  }

  /** How precisely the effect sites follow a call (the effect rules' `site-rule` rows; none by default, the sites as the
    * library read them before 2026-12-20). Each one only takes away a site that is not the unit of work's IO, or marks a
    * task's body as one:
    *   - `TypedThunks` (`typed-thunks`): a `Function0` applied on a field evaluates only the constructor thunks whose
    *     result is that field's type (an applied `interval`, never the `run` thunk handed beside it);
    *   - `BridgedTaskBodies` (`bridged-task-bodies`): the lambda an `$anonfun$adapted$N` boxing bridge handed as a task
    *     runs is the task's body too;
    *   - `BuiltLambdas` (`built-lambdas`): a bare lambda a method builds is that method's code, never a constructor's whose
    *     lines span it.
    */
  enum SiteRule(val name: String) {
    case TypedThunks extends SiteRule("typed-thunks")
    case BridgedTaskBodies extends SiteRule("bridged-task-bodies")
    case BuiltLambdas extends SiteRule("built-lambdas")
  }

  /** The lifecycle methods: a trait declaring only these (a `Stoppable`) is no port, it says nothing about what its
    * implementation does.
    */
  val LifecycleMethods: Set[String] = Set("start", "stop", "stopWithin", "close", "drain")

  /** The names of a class file's constructor, static initialiser and trait initialiser. */
  val Constructors: Set[String] = Set("<init>", "<clinit>", "$init$")

  object Rules {

    /** The table's `adapter<TAB><glob><TAB><why>`, `repository` (the repository layer: an adapter too),
      * `root<TAB><glob><TAB><why>`, `adapter-by-shape<TAB><shape><TAB><why>` ([[AdapterShape]]) and
      * `site-rule<TAB><rule><TAB><why>` ([[SiteRule]]) rows; a row without its
      * why is refused, as is a table naming no adapter (an empty table would count every repository as mixed) and an
      * unknown shape.
      */
    def parse(lines: Seq[String]): Rules = {
      val rows = lines.filterNot(l => l.trim.isEmpty || l.startsWith("#")).map(_.split("\t", -1).toSeq)
      def valuesOf(kinds: String*): Seq[String] = rows.collect { case r if r.headOption.exists(kinds.contains) => r(1) }
      val bad = rows.filter(r =>
        r.headOption.exists(Set("adapter", "repository", "root", "task-armer", "route-builder", "adapter-by-shape", "site-rule")) &&
          (r.size < 3 || r(2).trim.length < 20))
      if (bad.nonEmpty)
        throw new IllegalArgumentException(s"effect-rules.tsv: rows without a reason: ${bad.map(_.mkString(" "))}")
      val rules = Rules(
        valuesOf("adapter", "repository"),
        valuesOf("root"), valuesOf("task-armer").toSet,
        valuesOf("route-builder"),
        adapterShapes = rows.collect { case r if r.headOption.contains("adapter-by-shape") =>
          AdapterShape.values
            .find(_.name == r(1))
            .getOrElse(throw new IllegalArgumentException(s"effect-rules.tsv: no adapter shape `${r(1)}`"))
        }.toSet,
        siteRules = rows.collect { case r if r.headOption.contains("site-rule") =>
          SiteRule.values
            .find(_.name == r(1))
            .getOrElse(throw new IllegalArgumentException(s"effect-rules.tsv: no site rule `${r(1)}`"))
        }.toSet
      )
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
      * ([[arms]]), the `run` or `call` of a class implementing one, and (`site-rule bridged-task-bodies`) the lambda an
      * `$anonfun$adapted$N` boxing bridge among them runs (the bridge only casts the erased arguments: the body is the
      * `$anonfun$M` it calls).
      */
    val taskBodies: Set[String] = classes.flatMap { case (owner, c) =>
      c.shape.methods
        .flatMap(m => m.tasks ++ m.handedTo.collect { case (lambda, callee) if arms(callee) => lambda })
        .flatMap(t => s"$owner#$t" +: (if (rules.siteRules(SiteRule.BridgedTaskBodies)) bridgedTo(owner, t) else Nil)) ++
        c.shape.interfaces.collect {
          case "java.lang.Runnable"            => s"$owner#run"
          case "java.util.concurrent.Callable" => s"$owner#call"
        }
    }.toSet

    /** Whether a call (`owner#name`) is a task armer's of the rules: the member itself, or the same method called on a
      * production subtype of its owner (a repository's watch, where the armer is its port's).
      */
    def arms(callee: String): Boolean = {
      val call = callee.stripSuffix("()")
      val hash = call.indexOf('#')
      rules.taskArmers(call) || hash > 0 && rules.taskArmers.exists { armer =>
        val at = armer.indexOf('#')
        armer.substring(at) == call.substring(hash) && closure(call.substring(0, hash), supertypes).contains(armer.substring(0, at))
      }
    }

    /** Every request handler's body (`owner#name`): a lambda handed to a [[isRouteBuilder]] call, and the lambda an
      * `$anonfun$adapted$N` bridge calls (the bridge only casts the erased arguments; the handler's own body, which a
      * method reference makes a call of the method, is the `$anonfun$M` it calls: M is no N, the two are counted
      * apart).
      */
    val requestHandlers: Set[String] = classes.flatMap { case (owner, c) =>
      c.shape.methods.flatMap(_.handedTo.collect { case (lambda, callee) if isRouteBuilder(callee, rules.routeBuilders) => lambda }).flatMap {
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
    lazy val supertypes: Map[String, Seq[String]] = classes.map { case (n, c) => n -> parents(c) }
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

    /** The thunks a `scala.Function0#apply` call of `owner`'s method `m` on `line` may evaluate: every one of
      * [[evaluators]], or (`site-rule typed-thunks`) those whose result is the type of the field it applies (`this.interval`, a `=> FiniteDuration`: never the
      * `() => Enqueued` handed beside it, which the method only keeps). Every one when the applied field, its type or a
      * thunk's result is not resolved.
      */
    def evaluatedAt(owner: String, m: ClassReferences.Method, call: String, line: Int): Seq[String] = {
      val all = evaluators.getOrElse(s"$owner#${m.name}", Nil)
      if (!rules.siteRules(SiteRule.TypedThunks)) return all
      val applied = m.operands.get((call, line)).collect { case AppliedField(name) => name }
      val results = applied
        .flatMap(f => classes(owner).shape.fields.find(x => x.name == f || x.name.endsWith("$$" + f)))
        .map(_.types.filterNot(_ == "scala.Function0"))
        .filter(ts => ts.nonEmpty && !ts.contains("java.lang.Object"))
      results.fold(all)(types => all.filter(thunk => resultOf(thunk).forall(types.contains)))
    }

    /** A field of the method's own object, applied: `L:this.interval`. */
    private val AppliedField = "L:this\\.([^.,]+)".r

    /** A lambda's (`owner#name`) result class, when it returns an object. */
    private def resultOf(lambda: String): Option[String] = {
      val hash = lambda.indexOf('#')
      methods
        .get(lambda.substring(0, hash))
        .flatMap(_.get(lambda.substring(hash + 1)))
        .flatMap(_.headOption)
        .map(m => m.descriptor.substring(m.descriptor.indexOf(')') + 1))
        .collect { case r if r.startsWith("L") => r.drop(1).stripSuffix(";").replace('/', '.') }
    }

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

    /** The methods (no lambda) that build each bare lambda of a class (`$anonfun$3`, or the one its `$anonfun$adapted$`
      * bridge runs): the method whose body names it, or, for one a lambda builds, that lambda's method (a named
      * `run$$anonfun$1` is `run`'s).
      */
    private def bareBuilders(owner: String): Map[String, Set[String]] = buildersMemo.getOrElseUpdate(
      owner, {
        val direct: Map[String, Set[String]] = methods(owner).values.flatten.toSeq
          .flatMap(m =>
            m.lambdaTypes.keys
              .flatMap(l => l +: bridgedTo(owner, l).map(_.stripPrefix(owner + "#")))
              .filter(_.startsWith("$anonfun$"))
              .map(_ -> m.name))
          .groupBy(_._1)
          .map { case (k, v) => k -> v.map(_._2).toSet }
        def roots(lambda: String, seen: Set[String]): Set[String] = direct.getOrElse(lambda, Set.empty).flatMap { builder =>
          if (builder.startsWith("$anonfun$")) { if (seen(builder)) Set.empty[String] else roots(builder, seen + builder) }
          else Set(if (builder.contains("$$anonfun$")) builder.substring(0, builder.indexOf("$$anonfun$")) else builder)
        }
        direct.keys.map(l => l -> roots(l, Set(l))).toMap
      }
    )
    private val buildersMemo = scala.collection.mutable.Map.empty[String, Map[String, Set[String]]]

    /** A method's lambdas and the by-name or local bodies the compiler lifted into its class (`run$$anonfun$1`, and a
      * bare `$anonfun$1` on its lines -- with `site-rule built-lambdas`, one it builds, or, when no method names it, one on
      * its lines: a constructor's lines span the members initialised after a method, never making that method's lambdas
      * its own): its own code, but the thunks it hands to production code.
      */
    def lifted(owner: String, method: ClassReferences.Method): Seq[String] = {
      val handedOn = deferredIn(owner)
      val keptHere = keptLambdas(owner, method)
      val (first, last) = method.lines
      // a default argument's getter only builds its lambda: it runs nothing
      if (method.name.contains("$default$")) return Nil
      lazy val builders = bareBuilders(owner)
      def builtHere(lambda: String): Boolean = !rules.siteRules(SiteRule.BuiltLambdas) ||
        builders.get(lambda).filter(_.nonEmpty).fold(true)(_.contains(method.name))
      methods(owner).values.flatten.toSeq
        .filter { m =>
          isLambda(m.name) && m.name != method.name && (m.name.startsWith(method.name + "$$anonfun$") ||
            m.name.startsWith("$anonfun$") && !isLambda(method.name) && first > 0 && m.lines._1 >= first &&
            m.lines._1 <= last && builtHere(m.name))
        }
        .filterNot(m => handedOn(m.name) || keptHere.exists(k => m.name == k || m.name.startsWith(k + "$$anonfun$")))
        .map(m => s"$owner#${m.name}")
        .distinct
    }

    /** The lambdas (`owner#name`) a method RUNS itself, read for construction ([[constructionSites]]): one level down,
      * each nested lambda being run (or not) by the lambda holding it. A method runs a lambda it hands to a call that runs
      * it: a Scala or `java.util.function` function handed to a library combinator (`map`, `foreach`, `Try`, `fold`), a
      * `Runnable` or `Callable` handed to an executor (work started). It runs none it KEEPS ([[kept]]), none it returns or
      * hands nowhere, and no callback of another interface (a cache's `Ticker`, a listener: the library keeps it). An
      * `$anonfun$adapted$N` bridge runs its `$anonfun$N`.
      */
    def runs(owner: String, m: ClassReferences.Method): Seq[String] = {
      val keptHere = kept(owner, m)
      val own = m.handedTo.toSeq.collect {
        case (lambda, callee) if runsAtOnce(m.lambdaTypes.getOrElse(lambda, ""), callee.stripSuffix("()")) =>
          s"$owner#$lambda"
      }
      val bridged =
        if (m.name.contains("$anonfun$adapted$")) Seq(s"$owner#${m.name.replace("$anonfun$adapted$", "$anonfun$")}")
        else Nil
      (own.filterNot(keptHere) ++ bridged)
        .filter(l => methods(owner).contains(l.substring(l.indexOf('#') + 1)))
        .distinct
        .sorted
    }

    /** Whether a lambda of the functional interface `lambdaType` handed to `callee` runs there and then: a library's (a
      * production method may keep it -- a by-name passed on to a client -- so it is read as kept: an undercount, never a
      * false row).
      */
    private def runsAtOnce(lambdaType: String, callee: String): Boolean =
      !classes.contains(callee.takeWhile(_ != '#')) &&
        (Seq("scala.Function", "scala.runtime.function.", "java.util.function.").exists(lambdaType.startsWith) ||
          (lambdaType == "java.lang.Runnable" || lambdaType == "java.util.concurrent.Callable") && any(HandOvers)(callee))

    /** Whether a lambda is one of `roots` or nested in one; an `$anonfun$adapted$N` stands for its `$anonfun$N`. */
    private def within(roots: Set[String])(lambda: String): Boolean = {
      def plain(name: String): String = name.replace("$anonfun$adapted$", "$anonfun$")
      roots.exists(r => lambda == r || plain(lambda) == plain(r) || plain(lambda).startsWith(plain(r) + "$$anonfun$"))
    }

    /** Whether a call keeps the lambda handed to it, to run later: a production constructor's, a task armer's. */
    private def keeps(callee: String): Boolean = {
      val call = callee.stripSuffix("()")
      arms(call) || call.endsWith("#<init>") && classes.contains(call.takeWhile(_ != '#'))
    }

    /** The lambdas (`owner#name`) a method KEEPS: writes to a field or hands to a call keeping it, with those nested in them. */
    def kept(owner: String, m: ClassReferences.Method): Set[String] = {
      val roots = m.stored.toSet ++ m.handedTo.collect { case (lambda, callee) if keeps(callee) => lambda }
      methods(owner).keys.filter(within(roots)).map(l => s"$owner#$l").toSet
    }
  }

  /** Each production method (`binary#name`, overloads as one) that reaches an IO call -> how: the IO call, or the
    * production method it calls on the way.
    */
  private def reaching(
      index: Index,
      io: String => Boolean,
      constructing: Option[Set[String]] = None): Map[String, String] = {
    val calls: Map[String, Seq[String]] = index.classes.toSeq.flatMap { case (owner, c) =>
      c.shape.methods.groupBy(_.name).map { case (name, ms) =>
        // a lambda a lazy val's initializer only hands on is named by its call (the indy's method handle) too
        val keptCalls = ms.flatMap(m => index.keptLambdas(owner, m)).map(l => s"$owner#$l").toSet
        s"$owner#$name" -> (constructing match {
          case None => ms.flatMap(_.calls).filterNot(keptCalls) ++ ms.flatMap(index.lifted(owner, _))
          // read for construction: a method's own lambdas are those it runs ([[Index.runs]]), never one by its handle alone
          case Some(_) =>
            val ran = ms.flatMap(index.runs(owner, _)).toSet
            ms.flatMap(_.calls)
              .filterNot(call => call.takeWhile(_ != '#') == owner && isLambda(call) && !ran(call.stripSuffix("()"))) ++ ran
        }).distinct
      }
    }.toMap
    // read for construction, an adapter's constructor is its own (it may build its resource): no IO of its builder's
    val opaque: String => Boolean = constructing match {
      case Some(adapters) => target => target.endsWith("#<init>") && adapters(topOf(target.takeWhile(_ != '#')))
      case None           => _ => false
    }
    val reach = scala.collection.mutable.Map.empty[String, String]
    calls.foreach { case (m, cs) => cs.find(io).foreach(call => reach(m) = call) }
    // each call's production targets, once
    val edges: Map[String, Seq[String]] = calls.map { case (m, cs) =>
      m -> cs.flatMap(index.targets).distinct.filter(t => t != m && !opaque(t))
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

  /** The top-level types that are adapters by their shape ([[AdapterShape]]), for the shapes `rules` names. */
  def shapedAdapters(sources: Seq[Source], rules: Rules): Set[String] =
    if (!rules.adapterShapes(AdapterShape.PortWithIo)) Set.empty
    else {
      val all = sources.flatMap(_.classes).map(c => c.name -> c).toMap
      def declares(c: ClassReferences.Compiled, seen: Set[String]): Boolean =
        c.shape.methods.exists(m =>
          !LifecycleMethods(m.name) && !Constructors(m.name) && !isLambda(m.name) && !m.name.contains("$")) ||
          (c.shape.superName +: c.shape.interfaces).filterNot(seen).flatMap(all.get).exists(declares(_, seen + c.name))
      def isPort(c: ClassReferences.Compiled): Boolean =
        (c.shape.isInterface || c.shape.isAbstract) && declares(c, Set.empty)
      sources.flatMap { s =>
        s.classes.groupBy(c => topOf(c.name)).collect {
          case (top, classes)
              if classes.exists(_.shape.methods.exists(_.calls.exists(rules.judge.isIo))) &&
                classes.exists(c =>
                  (c.shape.superName +: c.shape.interfaces).exists(p => all.get(p).exists(isPort) && topOf(p) != top)) =>
            top
        }
      }.toSet
    }

  /** The top-level types of the sources `of` names (the adapters: each in a source an `adapter` row names). */
  def skippedTypes(sources: Seq[Source], of: String => Boolean): Set[String] =
    sources.filter(s => of(s.path)).flatMap(_.classes.map(c => topOf(c.name))).toSet

  /** The method a site's path starts with: `a.Stamps#now -> java.time.Clock#instant` is `now`. */
  def calledName(reaches: String): String = {
    val first = reaches.split(" -> ").headOption.getOrElse(reaches)
    first.substring(first.indexOf('#') + 1).stripSuffix("()")
  }

  /** Every effect site outside the adapters and the composition roots, by path and line (one a line and called name).
    */
  def sites(sources: Seq[Source], rules: Rules): Seq[Site] = {
    val index = new Index(sources, rules)
    val reach = reaching(index, rules.judge.isIo)
    val shaped = shapedAdapters(sources, rules)
    val adapters = skippedTypes(sources, rules.isAdapter) ++ shaped
    // the methods reaching IO other than the clock: an adapter method among them stamps its OWN operation
    val reachesOther = reaching(index, c => (rules.judge.isIo(c) || rules.judge.runsDynamicQuery(c)) && !isClockCall(c))
    def how(owner: String, m: ClassReferences.Method, call: String, line: Int): Option[String] =
      if (rules.judge.isIo(call)) Some(call)
      else if (call == "scala.Function0#apply" || call == "scala.Function0#apply()")
        index.evaluatedAt(owner, m, call, line).find(reach.contains).map(t => s"$t -> ${path(t, reach)}")
      else index.targets(call).find(reach.contains).map(t => s"$t -> ${path(t, reach)}")
    val found = for {
      s <- sources if !rules.isAdapter(s.path) && !rules.isRoot(s.path)
      c <- s.classes if !shaped(topOf(c.name))
      handedOn = index.deferredIn(c.name)
      m <- c.shape.methods if !handedOn(m.name)
      (call, line) <- m.sites if line > 0
      reaches <- how(c.name, m, call, line)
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
          case ""   => requestOf(method, steps, index.requestHandlers, rules.routeBuilders)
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

  /** A warning or an error logged (a `log-call` of the enabled profiles whose method is `warn` or `error`): no effect for
    * the `mixed` measure, but one at construction (a boot-time surprise).
    */
  def isLoudLog(call: String, knowledge: Knowledge): Boolean = {
    val hash = call.indexOf('#')
    hash > 0 && any(knowledge.logCalls)(call) && Set("warn", "error")(call.substring(hash + 1).stripSuffix("()"))
  }

  /** One construction site: building `typeName` (a binary name: `a.Foo`, an object `a.Foo$`) reaches IO at `path:line`,
    * in its body's `method`, through `reaches`.
    */
  final case class Construction(typeName: String, path: String, line: Int, method: String, reaches: String) {
    def row: String = s"$path\t$typeName\t$line\t$method\t$reaches"
  }

  /** THE CONSTRUCTION SITES (the `construction-io` measure, quality.ConstructionIo; `effectSites`' optional third output):
    * every call of a production type's body -- its constructor, static initialiser or trait body -- outside the adapters
    * and composition roots that reaches IO (the effect sites' IO, a thread pool made, a warning or error logged), directly
    * or through any production method (a private method, a forced lazy val, another type built), and each lambda the body
    * hands to a call that runs it (a library combinator's `map`, an executor): never one it only keeps (a field, a by-name
    * a production constructor keeps, a task armer's). A type's own super constructor and trait bodies are theirs, charged
    * once there; an anonymous class is its creator's doing; an adapter's constructor is its own (it may build its resource).
    */
  def constructionSites(sources: Seq[Source], rules: Rules): Seq[Construction] = {
    val index = new Index(sources, rules)
    val shaped = shapedAdapters(sources, rules)
    val skipped = skippedTypes(sources, rules.isAdapter) ++ shaped
    def effect(call: String): Boolean = rules.judge.isIo(call) || isLoudLog(call, rules.knowledge)
    val reach = reaching(index, effect, constructing = Some(skipped))
    def how(owner: String, m: ClassReferences.Method, call: String, line: Int): Option[String] =
      if (effect(call)) Some(call)
      else if (call == "scala.Function0#apply" || call == "scala.Function0#apply()")
        index.evaluatedAt(owner, m, call, line).find(reach.contains).map(t => s"$t -> ${path(t, reach)}")
      else
        index
          .targets(call)
          .filterNot(t => t.endsWith("#<init>") && skipped(topOf(t.takeWhile(_ != '#'))))
          .find(reach.contains)
          .map(t => s"$t -> ${path(t, reach)}")
    def own(c: ClassReferences.Compiled)(call: String): Boolean = {
      val hash = call.indexOf('#')
      val (owner, name) = (call.substring(0, math.max(hash, 0)), call.substring(hash + 1).stripSuffix("()"))
      name == "<init>" && (owner == c.name || owner == c.shape.superName) ||
      name == "$init$" && c.shape.interfaces.contains(owner)
    }
    // a body and every lambda it runs, transitively
    def running(owner: String, body: ClassReferences.Method): Seq[ClassReferences.Method] = {
      val seen = scala.collection.mutable.LinkedHashMap(body.name -> Seq(body))
      var frontier = Seq(body)
      while (frontier.nonEmpty) {
        frontier = frontier
          .flatMap(index.runs(owner, _))
          .map(_.stripPrefix(owner + "#"))
          .distinct
          .filterNot(seen.contains)
          .flatMap { name =>
            val ms = index.methods(owner)(name)
            seen(name) = ms
            ms
          }
      }
      seen.values.flatten.toSeq
    }
    val found = for {
      s <- sources if !rules.isRoot(s.path)
      c <- s.classes if !skipped(topOf(c.name)) && !c.name.contains("$anon")
      body <- c.shape.methods if Constructors(body.name)
      m <- running(c.name, body)
      (call, line) <- m.sites if line > 0 && !own(c)(call)
      reaches <- how(c.name, m, call, line)
    } yield Construction(c.name, s.path, line, s"${c.name}#${m.name}", reaches)
    found
      .groupBy(s => (s.typeName, s.line))
      .values
      .map(_.minBy(s => (s.reaches.length, s.reaches)))
      .toSeq
      .sortBy(s => (s.path, s.typeName, s.line))
  }

  /** THE `effect` RULE's touches (the design lint's `effect`, for Scala): the clock, a process or the environment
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

  /** Every direct touch outside the adapters and composition roots, one a source line and kind. */
  def touches(sources: Seq[Source], rules: Rules): Seq[Touch] = {
    val shaped = shapedAdapters(sources, rules)
    (for {
      s <- sources if !rules.isAdapter(s.path) && !rules.isRoot(s.path)
      c <- s.classes if !shaped(topOf(c.name))
      m <- c.shape.methods
      (call, line) <- m.sites if line > 0
      kind <- rules.judge.touchOf(call)
    } yield Touch(s.path, line, kind, call.stripSuffix("()")))
      .groupBy(t => (t.path, t.line, t.kind))
      .values
      .map(_.minBy(_.call))
      .toSeq
      .sortBy(t => (t.path, t.line, t.kind))
  }
}
