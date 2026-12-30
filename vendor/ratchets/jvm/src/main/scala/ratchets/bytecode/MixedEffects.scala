package ratchets.bytecode

import ratchets.config.TsvRows
import ratchets.config.Knowledge

/** THE EFFECT SITES of the Scala `mixed`, `clock-reads` and `repeat-reads` measures and THE EFFECT TOUCHES of the
  * `effect` rule (`sbt effectSites`, bin/quality-report), read from the
  * production class files. Ported from the earlier standalone tool (2026-12-17); the
  * quality module's ratchets.quality.MixedMethods joins the sites with each method's decisions.
  *
  * A call PERFORMS AN EFFECT when it is
  *   - an IO call of its own ([[EffectCalls.Judge]]): the static entry points the profiles' `effect-call` rows list (the
  *     system clock, the environment, files, processes, threads, the JDBC and Hikari pools, an HTTP client) and a call
  *     on a handle of one the caller was given ([[EffectCalls.HandleCalls]]: an injected `java.time.Clock`, a `Random`, an
  *     executor), a database or HTTP request run (a `driver-run` row of a profile: a Quill context's `execute*` and `transaction`, a
  *     JDBC statement run, an HTTP request sent), or a vendor SDK's request (a `client-call` row) -- but never logging,
  *     metrics or error reporting (a `log-call` row) and never the hand-over of a task to an executor ([[EffectCalls.HandOvers]]: the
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

  import EffectCalls.{Judge, any}

  /** One production source: its path from the repository root and its class files. */
  final case class Source(path: String, classes: Seq[ClassReferences.Compiled])

  /** What the entry of a site is: `Stamping` when it is an adapter's method that also performs other IO. */
  enum EntryRole derives CanEqual { case Plain, Stamping }

  /** A site call's production implementations ([[EffectIndex.implementations]]): `Polymorphic` two or more, else `Single`. */
  enum Dispatch derives CanEqual { case Single, Polymorphic }

  /** An effect performed at `path:line`, by the class file method `method` (`binary#name`), through `reaches`: the IO
    * call itself, or `<production method> -> ... -> <IO call>`. `entry`: the source it reads or writes ([[entryOf]]).
    * `entryRole`: `Stamping` when the entry is an adapter's method that performs other IO too. `task`: `body` or `through`
    * ([[taskOf]]), else `request:<handler>` or `serving` ([[requestOf]]). `operands`: what the call in `method` reads as
    * receiver and arguments (ClassReferences.Operands; empty when none is resolved). `dispatch`: [[Dispatch]], `reaches`
    * following one implementation of a polymorphic call. `callee`: [[SiteCallees]]. `branches`: [[SiteBranches]].
    */
  final case class Site(
      path: String,
      line: Int,
      method: String,
      reaches: String,
      entry: String = "",
      entryRole: EntryRole = EntryRole.Plain,
      task: String = "",
      operands: String = "",
      dispatch: Dispatch = Dispatch.Single,
      callee: String = "",
      branches: Seq[SiteBranches.Branch] = Nil) {
    def row: String =
      s"$path\t$line\t$method\t$reaches\t$entry\t${if (entryRole == EntryRole.Stamping) "stamping" else ""}\t$task\t$operands" +
        s"\t${if (dispatch == Dispatch.Polymorphic) "polymorphic" else ""}\t$callee\t${branches.map(_.text).mkString(";")}"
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
  val RequestPrefix: String = "request:"

  /** The `task` of a site that only BUILDS a route: its path runs into a [[isRouteBuilder]] call, whose reads run per
    * request, in the interpreter, never in the method building the route.
    */
  val Serving: String = "serving"

  /** How a site relates to a REQUEST HANDLER: `request:<handler>` when its own method is a handler's lambda (or the
    * `$anonfun$adapted$N` bridge calling it, [[EffectIndex]]'s requestHandlers) or nested in one, [[Serving]] when its
    * path runs into a route builder or a handler (a method building routes, called by the member serving them), else "".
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
      siteRules: Set[SiteRule] = Set.empty) derives CanEqual {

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
  enum AdapterShape(val name: String) derives CanEqual {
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
  enum SiteRule(val name: String) derives CanEqual {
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
      val rows = TsvRows.of(lines)
      def valuesOf(kinds: String*): Seq[String] = rows.collect { case r if r.headOption.exists(kinds.contains) => r(1) }
      val bad = rows.filter(isWithoutReason)
      if (bad.nonEmpty)
        throw new IllegalArgumentException(s"effect-rules.tsv: rows without a reason: ${bad.map(_.mkString(" "))}")
      val rules = Rules(
        valuesOf("adapter", "repository"),
        valuesOf("root"), valuesOf("task-armer").toSet,
        valuesOf("route-builder"),
        adapterShapes = valuesOf("adapter-by-shape").map(named(AdapterShape.values, _, "adapter shape")(_.name)).toSet,
        siteRules = valuesOf("site-rule").map(named(SiteRule.values, _, "site rule")(_.name)).toSet
      )
      if (rules.adapters.isEmpty) throw new IllegalArgumentException("effect-rules.tsv names no adapter")
      rules
    }

    private val ReasonedKinds = Set("adapter", "repository", "root", "task-armer", "route-builder", "adapter-by-shape", "site-rule")

    private def isWithoutReason(row: Seq[String]): Boolean =
      row.headOption.exists(ReasonedKinds) && (row.size < 3 || row(2).trim.length < 20)

    private def named[A](all: Iterable[A], key: String, what: String)(name: A => String): A =
      all.find(name(_) == key).getOrElse(throw new IllegalArgumentException(s"effect-rules.tsv: no $what `$key`"))
  }

  private[bytecode] def isLambda(name: String): Boolean = name.contains("$anonfun$")

  /** Each production method (`binary#name`, overloads as one) that reaches an IO call -> how: the IO call, or the
    * production method it calls on the way.
    */
  private def reaching(
      index: EffectIndex,
      calls: Map[String, Seq[String]],
      io: String => Boolean,
      constructing: Option[Set[String]] = None): Map[String, String] = {
    // read for construction, an adapter's constructor is its own (it may build its resource): no IO of its builder's
    def opaque(target: String): Boolean =
      target.endsWith("#<init>") && constructing.exists(adapters => adapters(topOf(target.takeWhile(_ != '#'))))
    val reach = scala.collection.mutable.Map.empty[String, String]
    calls.foreach { case (m, cs) => cs.find(io).foreach(call => reach(m) = call) }
    // each call's production targets, once
    val edges: Map[String, Seq[String]] = calls.map { case (m, cs) =>
      m -> cs.flatMap(index.targets).distinct.filter(t => t != m && !opaque(t))
    }
    while (reachThroughTargets(edges, reach)) ()
    reach.toMap
  }

  /** Each production method (`binary#name`, overloads as one) -> the calls it makes. */
  private def callsByMethod(index: EffectIndex, constructing: Option[Set[String]]): Map[String, Seq[String]] =
    index.classes.toSeq.flatMap { case (owner, c) =>
      c.shape.methods.groupBy(_.name).map { case (name, ms) => s"$owner#$name" -> callsOf(index, owner, ms, constructing) }
    }.toMap

  private def callsOf(
      index: EffectIndex,
      owner: String,
      ms: Seq[ClassReferences.Method],
      constructing: Option[Set[String]]): Seq[String] =
    (constructing match {
      // a lambda a lazy val's initializer only hands on is named by its call (the indy's method handle) too
      case None =>
        val keptCalls = ms.flatMap(m => index.keptLambdas(owner, m)).map(l => s"$owner#$l").toSet
        ms.flatMap(_.calls).filterNot(keptCalls) ++ ms.flatMap(index.lifted(owner, _))
      // read for construction: a method's own lambdas are those it runs ([[EffectIndex.runs]]), never one by its handle alone
      case Some(_) =>
        val ran = ms.flatMap(index.runs(owner, _)).toSet
        ms.flatMap(_.calls)
          .filterNot(call => call.takeWhile(_ != '#') == owner && isLambda(call) && !ran(call.stripSuffix("()"))) ++ ran
    }).distinct

  /** One pass over the methods not yet reaching IO that call one that does; whether any now does. */
  private def reachThroughTargets(edges: Map[String, Seq[String]], reach: scala.collection.mutable.Map[String, String]): Boolean = {
    var changed = false
    edges.foreach { case (m, targets) =>
      if (!reach.contains(m)) targets.find(reach.contains).foreach { t => reach(m) = t; changed = true }
    }
    changed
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
      sources.flatMap { s =>
        s.classes.groupBy(c => topOf(c.name)).collect {
          case (top, classes) if classes.exists(callsIo(_, rules)) && classes.exists(implementsPortOutside(_, top, all)) => top
        }
      }.toSet
    }

  private def callsIo(c: ClassReferences.Compiled, rules: Rules): Boolean =
    c.shape.methods.exists(_.calls.exists(rules.judge.isIo))

  /** Whether `c` implements a port of another top-level type than `top`. */
  private def implementsPortOutside(c: ClassReferences.Compiled, top: String, all: Map[String, ClassReferences.Compiled]): Boolean =
    (c.shape.superName +: c.shape.interfaces).exists(p => all.get(p).exists(isPort(_, all)) && topOf(p) != top)

  /** An interface or abstract class declaring an operation of its own (here or in a parent). */
  private def isPort(c: ClassReferences.Compiled, all: Map[String, ClassReferences.Compiled]): Boolean =
    (c.shape.isInterface || c.shape.isAbstract) && declares(c, Set.empty, all)

  private def declares(c: ClassReferences.Compiled, seen: Set[String], all: Map[String, ClassReferences.Compiled]): Boolean =
    c.shape.methods.exists(m =>
      !LifecycleMethods(m.name) && !Constructors(m.name) && !isLambda(m.name) && !m.name.contains("$")) ||
      (c.shape.superName +: c.shape.interfaces).filterNot(seen).flatMap(all.get).exists(declares(_, seen + c.name, all))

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
    val index = new EffectIndex(sources, rules)
    val calls = callsByMethod(index, None)
    val reach = reaching(index, calls, index.isIo)
    val shaped = shapedAdapters(sources, rules)
    val adapters = skippedTypes(sources, rules.isAdapter) ++ shaped
    // the methods reaching IO other than the clock: an adapter method among them stamps its OWN operation
    val reachesOther = reaching(index, calls, c => (index.isIo(c) || rules.judge.runsDynamicQuery(c)) && !isClockCall(c))
    def how(owner: String, m: ClassReferences.Method, call: String, line: Int): Option[String] =
      reachesVia(index, reach, index.isIo, _ => true)(CallSite(owner, m, call, line))
    val pathOf = sources.flatMap(s => s.classes.map(_.name -> s.path)).toMap
    val found = for {
      (s, c) <- JudgedClasses.of(sources, rules, shaped)
      handedOn = index.deferredIn(c.name)
      m <- c.shape.methods if !handedOn(m.name)
      (call, line) <- m.sites if line > 0
      reaches <- how(c.name, m, call, line).toSeq
      entry = entryOf(reaches, adapters)
      descriptors = SiteCallees.descriptorsOf(m, call, line)
      callee <- SiteCallees.at(index, pathOf, reaches, descriptors)
    } yield Site(
      s.path,
      line,
      s"${c.name}#${m.name}",
      reaches,
      entry,
      entryRoleOf(entry, adapters, reachesOther),
      taskFor(index, rules, s"${c.name}#${m.name}", reaches),
      operands = m.operands.getOrElse((call, line), ""),
      dispatch = if (reaches != call && index.implementations(call, descriptors).size >= 2) Dispatch.Polymorphic else Dispatch.Single,
      callee = callee,
      branches = SiteBranches.of(c, m.name, line)
    )
    // one a line, called method and overload: a pure decision's call on a line is told from an effect's by the names there
    found
      .groupBy(s => (s.path, s.line, calledName(s.reaches), s.callee))
      .values
      .map(_.minBy(s => (s.reaches.length, s.reaches)))
      .toSeq
      .sortBy(s => (s.path, s.line, s.reaches))
  }

  /** How a call at `line` of `owner`'s method `m` reaches IO: the IO call itself (`io`), or the production method it
    * calls (`kept`) that reaches it, with the path from there.
    */
  private def reachesVia(index: EffectIndex, reach: Map[String, String], io: String => Boolean, kept: String => Boolean)(
      site: CallSite): Option[String] =
    if (io(site.call)) Some(site.call)
    else {
      val targets =
        if (site.call == "scala.Function0#apply" || site.call == "scala.Function0#apply()")
          index.evaluatedAt(site.owner, site.method, site.call, site.line)
        else index.targets(site.call).filter(kept)
      targets.find(reach.contains).map(t => s"$t -> ${path(t, reach)}")
    }

  /** A call at `line` of the class file method `method` of `owner`. */
  final private case class CallSite(owner: String, method: ClassReferences.Method, call: String, line: Int)

  /** `Stamping` when the entry is an adapter's method that also reaches IO other than the clock. */
  private def entryRoleOf(entry: String, adapters: Set[String], reachesOther: Map[String, ?]): EntryRole =
    if (adapters(topOf(entry.takeWhile(_ != '#'))) && reachesOther.contains(entry)) EntryRole.Stamping
    else EntryRole.Plain

  /** The task or request handler `method` runs in, reaching IO through `reaches` (`taskOf`, else `requestOf`). */
  private def taskFor(index: EffectIndex, rules: Rules, method: String, reaches: String): String = {
    val steps = reaches.split(" -> ").toSeq.map(_.stripSuffix("()")).init
    taskOf(method, steps, index.taskBodies) match {
      case ""   => requestOf(method, steps, index.requestHandlers, rules.routeBuilders)
      case task => task
    }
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
    val index = new EffectIndex(sources, rules)
    val shaped = shapedAdapters(sources, rules)
    val skipped = skippedTypes(sources, rules.isAdapter) ++ shaped
    val effect: String => Boolean = call => rules.judge.isIo(call) || isLoudLog(call, rules.knowledge)
    val reach = reaching(index, callsByMethod(index, Some(skipped)), effect, constructing = Some(skipped))
    val kept: String => Boolean = target => !(target.endsWith("#<init>") && skipped(topOf(target.takeWhile(_ != '#'))))
    val found = for {
      (s, c, body) <- constructorBodies(sources, rules, skipped)
      m <- running(index, c.name, body)
      (call, line) <- m.sites if line > 0 && !isOwnConstruction(c, call)
      reaches <- reachesVia(index, reach, effect, kept)(CallSite(c.name, m, call, line))
    } yield Construction(c.name, s.path, line, s"${c.name}#${m.name}", reaches)
    found
      .groupBy(s => (s.typeName, s.line))
      .values
      .map(_.minBy(s => (s.reaches.length, s.reaches)))
      .toSeq
      .sortBy(s => (s.path, s.typeName, s.line))
  }

  /** Every constructor, static initialiser and trait body of a production type outside the roots and `skipped` types
    * (an anonymous class is its creator's doing), with its class and source.
    */
  private def constructorBodies(
      sources: Seq[Source],
      rules: Rules,
      skipped: Set[String]): Seq[(Source, ClassReferences.Compiled, ClassReferences.Method)] =
    for {
      s <- sources if !rules.isRoot(s.path)
      c <- s.classes if !skipped(topOf(c.name)) && !c.name.contains("$anon")
      body <- c.shape.methods if Constructors(body.name)
    } yield (s, c, body)

  /** Whether `call` is a type's own super constructor or trait body: charged where it is written. */
  private def isOwnConstruction(c: ClassReferences.Compiled, call: String): Boolean = {
    val hash = call.indexOf('#')
    val (owner, name) = (call.substring(0, math.max(hash, 0)), call.substring(hash + 1).stripSuffix("()"))
    name == "<init>" && (owner == c.name || owner == c.shape.superName) ||
    name == "$init$" && c.shape.interfaces.contains(owner)
  }

  // a body and every lambda it runs, transitively
  private def running(index: EffectIndex, owner: String, body: ClassReferences.Method): Seq[ClassReferences.Method] = {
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
}
