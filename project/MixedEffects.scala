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
 *    never logging or metrics ([[LogCalls]]: a method whose only effect is to log or count is not mixed) and never the
 *    hand-over of a task to an executor ([[HandOvers]]: the task's lambda body is the effect, charged at that body); or
 *  - a call of a production method that reaches one: through its own calls, its lambdas' (`run$$anonfun$1`, read as
 *    the method's), a nested def's, and virtual dispatch -- a call on a trait reaches every implementation's method of
 *    that name (`movies.find(id)` on a `MovieRepository` reaches `MongoMovieRepository.find`'s driver calls).
 *
 * An ADAPTER's calls are no sites (its methods ARE the leaves): a top-level type that implements a production trait or
 * abstract class declaring an operation beyond start / stop / close (a port, [[isPort]]) and makes an IO call itself, a type of the `clients` package (the clients layer,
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

  /** The calls that hand a task (a lambda, a Runnable, a by-name body) to another thread or queue: an executor's `execute`,
   *  `submit`, `invoke*` and `schedule*`, `CompletableFuture`'s `*Async` starters, a `scala.concurrent.Future { ... }`. They
   *  run nothing themselves: the TASK's body is the effect, charged where the lambda is defined (its `$$anonfun$` is its
   *  definer's code, as for any lambda), so the hand-over is no site -- a method that merely submits is not the one doing
   *  the IO, and a task is never charged twice, here and at its body. (A `tools.concurrent.SerialRunner` or `ExpiringSnapshot` holds
   *  no IO call of its own, so a task handed to one is charged at its body by the same rule.) */
  val HandOvers: Seq[String] = Seq("java.util.concurrent.Executor#execute", "java.util.concurrent.ExecutorService#submit",
    "java.util.concurrent.ExecutorService#invoke", "java.util.concurrent.ScheduledExecutorService#schedule",
    "java.util.concurrent.CompletableFuture#supplyAsync", "java.util.concurrent.CompletableFuture#runAsync", "scala.concurrent.Future$#apply")

  /** The project's own methods that keep a function value to run later, on a thread of their own: the schedulers that run it on a
   *  scheduler they arm (`tools.PeriodicLoop`'s two constructors, whose `run: () => TickRun` is no `Runnable` in the class file), and
   *  the change feed's watches, which call their callbacks once per change, on the stream's thread. A lambda handed to one is a task,
   *  a unit of work of its own, as the `Runnable` a scheduler is handed is. Listed once and by name, never by the lambda's shape; a
   *  call on a production subtype of a member's owner (a `MovieRepository`'s watch) is that member. */
  val TaskArmers: Set[String] = Set("tools.PeriodicLoop$#repeating", "tools.PeriodicLoop$#rereading",
    "services.movies.MovieChangeFeed#watchChanges", "services.movies.MovieChangeFeed#watchChangesFenced",
    "services.movies.MovieChangeFeed#watchChangesWithVenues", "services.movies.MovieChangeFeed#watchChangesFencedWithVenues",
    "services.movies.MovieChangeFeed#attachChangesWithVenues", "services.movies.MovieChangeStream#watch",
    "services.movies.MovieChangeStream#watchFenced", "services.movies.MovieChangeStream#attachFenced")

  private def isApply(call: String): Boolean = call == "scala.Function0#apply" || call == "scala.Function0#apply()"
  private def any(prefixes: Seq[String])(call: String): Boolean = prefixes.exists(p => call == p || call.startsWith(p))
  def isIo(call: String): Boolean = !any(LogCalls)(call) && !any(HandOvers)(call) && (any(IoCalls)(call) || isDriverIo(call))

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
   *  call itself, or `<production method> -> ... -> <IO call>`. `operands`: what the call in `method` itself reads as its receiver
   *  and arguments (ClassReferences.Operands; empty when none is resolved). */
  final case class Site(path: String, line: Int, method: String, reaches: String, entry: String = "", stamping: Boolean = false, task: String = "", operands: String = "") {
    def row: String = s"$path\t$line\t$method\t$reaches\t$entry\t${if (stamping) "stamping" else ""}\t$task\t$operands"
  }

  /** How a site relates to a TASK handed to a scheduler or executor (a `Runnable` or `Callable` lambda): `body` when its
   *  own method is a task's, `through` when its path runs into one (the call that arms a task reaches the task's reads, which
   *  run later, on another thread, as a unit of work of their own), else empty. */
  def taskOf(method: String, steps: Seq[String], taskBodies: Set[String]): String = {
    def within(name: String): Boolean = taskBodies.exists(t => name == t || name.startsWith(t + "$$anonfun$"))
    if (within(method)) "body" else if (steps.exists(within)) "through" else ""
  }

  /** The wall-clock reads: an injected clock's calls, `System.currentTimeMillis`, a `java.time` type's `now`. */
  def isClockCall(call: String): Boolean =
    call.startsWith("java.time.Clock#") || call.startsWith("java.time.InstantSource#") || call.startsWith("java.lang.System#currentTimeMillis") ||
      call.startsWith("java.time.") && call.stripSuffix("()").endsWith("#now")

  /** The source a site reads or writes (the repeated-read measure's unit): the first method of its path in an adapter's
   *  type (`a.MongoMovieRepository#find`), else the last production method before the IO call, else the IO call itself. */
  def entryOf(reaches: String, adapter: String => Boolean): String = {
    val steps = reaches.split(" -> ").map(_.stripSuffix("()")).toSeq
    steps.init.find(step => adapter(topOf(step.takeWhile(_ != '#')))).orElse(steps.init.lastOption).getOrElse(steps.last)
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

  /** The lifecycle methods: a trait declaring only these (a `Stoppable`) is no port, it says nothing about what its
   *  implementation does. */
  val LifecycleMethods: Set[String] = Set("start", "stop", "stopWithin", "close", "drain")

  /** A PORT: an abstract type with at least one declared method, its own or inherited, that is not a lifecycle method
   *  (a constructor, a trait body, a lambda or a compiler-made method declares nothing). */
  private def isPort(all: Map[String, ClassReferences.Compiled])(c: ClassReferences.Compiled): Boolean = {
    def declares(c: ClassReferences.Compiled, seen: Set[String]): Boolean =
      c.shape.methods.exists(m => !LifecycleMethods(m.name) && !Constructors(m.name) && !isLambda(m.name) && !m.name.contains("$")) ||
        (c.shape.superName +: c.shape.interfaces).filterNot(seen).flatMap(all.get).exists(declares(_, seen + c.name))
    isAbstractType(c) && declares(c, Set.empty)
  }
  private def isLambda(name: String): Boolean = name.contains("$anonfun$")

  /** The production class files, indexed: each class's methods by name, its subtypes, its supertypes. */
  private final class Index(sources: Seq[Source]) {
    val classes: Map[String, ClassReferences.Compiled] = sources.flatMap(_.classes).map(c => c.name -> c).toMap
    val methods: Map[String, Map[String, Seq[ClassReferences.Method]]] =
      classes.map { case (n, c) => n -> c.shape.methods.groupBy(_.name) }
    private def parents(c: ClassReferences.Compiled): Seq[String] = (c.shape.superName +: c.shape.interfaces).filter(classes.contains)
    /** Every task's body (`owner#name`): a lambda built as a `Runnable` or `Callable` or handed to a [[TaskArmers]] member, the `run` or
     *  `call` of a class implementing one. */
    val taskBodies: Set[String] = classes.flatMap { case (owner, c) =>
      c.shape.methods.flatMap(m => m.tasks ++ m.handedTo.collect { case (lambda, callee) if arms(callee) => lambda }).map(t => s"$owner#$t") ++
        c.shape.interfaces.collect { case "java.lang.Runnable" => s"$owner#run"; case "java.util.concurrent.Callable" => s"$owner#call" }
    }.toSet.flatMap((t: String) => t +: bridgedBy(t.takeWhile(_ != '#'), t.substring(t.indexOf('#') + 1)).map(b => s"${t.takeWhile(_ != '#')}#$b"))

    /** The lambda an `$anonfun$adapted$N` boxing bridge of `owner` runs, read from its calls (its number need not be N); none
     *  for any other method. */
    private def bridgedBy(owner: String, name: String): Seq[String] =
      if (!name.contains("$anonfun$adapted$")) Nil
      else methods.get(owner).flatMap(_.get(name)).toSeq.flatten.flatMap(_.calls).map(_.stripSuffix("()"))
        .collect { case c if c.startsWith(owner + "#") && isLambda(c) && !c.contains("$anonfun$adapted$") => c.substring(owner.length + 1) }.distinct
    lazy val supertypes: Map[String, Seq[String]] = classes.map { case (n, c) => n -> parents(c) }

    /** Whether a call (`owner#name`) is a [[TaskArmers]] member's: on its owner or on a production subtype of it. */
    def arms(callee: String): Boolean = {
      val call = callee.stripSuffix("()")
      val hash = call.indexOf('#')
      TaskArmers(call) || hash > 0 && TaskArmers.exists { armer =>
        armer.substring(armer.indexOf('#')) == call.substring(hash) && closure(call.substring(0, hash), supertypes).contains(armer.substring(0, armer.indexOf('#')))
      }
    }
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

    /** The production methods a call `owner#name` may run (`owner#name()` read as `owner#name`): a method of the receiver's
     *  static type -- its own, else the nearest ancestors' that it inherits -- and every subtype's override. A constructor,
     *  a lambda and a private method are never virtual: they run in the one class that declares them (a subclass's
     *  `$anonfun$1` is not its trait's, `Mid#reading` that overrides its parent's is not the parent's). */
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

    /** Whether a call `owner#<init>` builds a production class taking a `scala.Function0` (a by-name parameter, a thunk). */
    private def takesThunk(call: String): Boolean = {
      val hash = call.indexOf('#')
      // only a constructor keeps a thunk (an injected `today`); a by-name argument of a method runs at once, like a
      // library combinator's (`getOrElse`, `Try`), and stays its caller's
      hash > 0 && call.substring(hash + 1).stripSuffix("()") == "<init>" && methods.get(call.substring(0, hash)).flatMap(_.get(call.substring(hash + 1).stripSuffix("()")))
        .exists(_.exists(m => m.descriptor.takeWhile(_ != ')').contains("Lscala/Function0;")))
    }

    /** The lambdas a method hands to production code as a by-name argument or thunk (`Client(today = LocalDate.now(c))`):
     *  kept and evaluated by the built object, not here -- its `Function0#apply` is where their effect is charged. */
    def deferred(method: ClassReferences.Method): Seq[String] =
      if (method.thunks.nonEmpty && method.calls.exists(takesThunk)) method.thunks else Nil

    /** Every deferred thunk of a class, with the lambdas nested in it. */
    def deferredIn(owner: String): Set[String] = deferredMemo.getOrElseUpdate(owner, deferredOf(owner))
    private val deferredMemo = scala.collection.mutable.Map.empty[String, Set[String]]
    private def deferredOf(owner: String): Set[String] = {
      val roots = methods(owner).values.flatten.flatMap(deferred).toSet
      methods(owner).keys.filter(n => roots.exists(r => n == r || n.startsWith(r + "$$anonfun$"))).toSet
    }

    /** Each method (`owner#name`) evaluating a thunk handed to its class's constructor -> the thunks (`owner#lambda`) it
     *  may evaluate: each method of the class applying one. */
    lazy val evaluators: Map[String, Seq[String]] = {
      val pairs = for {
        (owner, byName) <- methods.toSeq
        method <- byName.values.flatten
        thunk <- deferred(method)
        call <- method.calls.filter(takesThunk).toSeq
        hash = call.indexOf('#')
        target = call.substring(0, hash)
        evaluating <- methods(target).keys.filter(applies(target, _)).toSeq
      } yield s"$target#$evaluating" -> s"$owner#$thunk"
      pairs.groupBy(_._1).map { case (k, v) => k -> v.map(_._2).distinct }
    }
    private def applies(owner: String, name: String): Boolean =
      methods(owner)(name).exists(_.calls.exists(isApply))

    /** The thunks a `scala.Function0#apply` call of `owner`'s method `m` on `line` may evaluate: those of [[evaluators]] whose
     *  result is the type of the field it applies (`this.interval`, a `=> FiniteDuration`: never the `() => Enqueued` handed beside
     *  it, which the method only keeps). Every one when the applied field, its type or a thunk's result is not resolved. */
    def evaluatedAt(owner: String, m: ClassReferences.Method, call: String, line: Int): Seq[String] = {
      val all = evaluators.getOrElse(s"$owner#${m.name}", Nil)
      val applied = m.operands.get((call, line)).collect { case AppliedField(name) => name }
      val results = applied.flatMap(f => classes(owner).shape.fields.find(x => x.name == f || x.name.endsWith("$$" + f)))
        .map(_.types.filterNot(_ == "scala.Function0")).filter(ts => ts.nonEmpty && !ts.contains("java.lang.Object"))
      results.fold(all)(types => all.filter(thunk => resultOf(thunk).forall(types.contains)))
    }
    /** A field of the method's own object, applied: `L:this.interval`. */
    private val AppliedField = "L:this\\.([^.,]+)".r
    /** A lambda's (`owner#name`) result class, when it returns an object. */
    private def resultOf(lambda: String): Option[String] = {
      val hash = lambda.indexOf('#')
      methods.get(lambda.substring(0, hash)).flatMap(_.get(lambda.substring(hash + 1))).flatMap(_.headOption)
        .map(m => m.descriptor.substring(m.descriptor.indexOf(')') + 1)).collect { case r if r.startsWith("L") => r.drop(1).stripSuffix(";").replace('/', '.') }
    }

    /** A lazy val's initializer: a class's `x$lzyINITn`, or a trait's `x` that a subtype's `x$lzyINITn` runs (the trait holds
     *  the body, its implementors the once-only machinery). */
    private def isLazyInit(owner: String, method: ClassReferences.Method): Boolean =
      method.name.contains("$lzyINIT") || classes(owner).shape.isInterface && lazyInitNames(owner).contains(method.name)
    private def lazyInitNames(owner: String): Set[String] = lazyMemo.getOrElseUpdate(owner,
      closure(owner, subtypes).flatMap(c => methods(c).keys).collect { case name if name.contains("$lzyINIT") => name.substring(0, name.indexOf("$lzyINIT")) }.toSet)
    private val lazyMemo = scala.collection.mutable.Map.empty[String, Set[String]]

    /** The lambdas a LAZY VAL's initializer hands to a production method or constructor (`new Stage(ask = ...)`): the built
     *  object keeps them, the initializer runs none, so they are not its code -- reading the val is no effect. A lambda handed
     *  to a library combinator (`map`, `foreach`) runs at once and stays the initializer's. */
    def keptLambdas(owner: String, method: ClassReferences.Method): Set[String] =
      if (!isLazyInit(owner, method)) Set.empty
      else method.handedTo.collect { case (lambda, callee) if classes.contains(callee.takeWhile(_ != '#')) => lambda }.toSet

    /** The lambdas (`owner#name`) a method RUNS itself, read for construction: one level down, each nested lambda being run
     *  (or not) by the lambda holding it. A method runs a lambda it hands to a call that runs it: a Scala or `java.util.function`
     *  function handed to a library combinator (`map`, `foreach`, `Try`, `fold`), a `Runnable` or
     *  `Callable` handed to an executor (work started). It runs none it KEEPS ([[kept]]: a field's, a production
     *  constructor's, a task armer's), none it returns or hands nowhere, and no callback of another interface (a cache's
     *  `Ticker`, a listener: the library keeps it). An `$anonfun$adapted$N` bridge runs its `$anonfun$N`. */
    def runs(owner: String, m: ClassReferences.Method): Seq[String] = {
      val keptHere = kept(owner, m)
      val own = m.handedTo.toSeq.collect { case (lambda, callee) if runsAtOnce(m.lambdaTypes.getOrElse(lambda, ""), callee.stripSuffix("()")) => s"$owner#$lambda" }
      val bridged = if (m.name.contains("$anonfun$adapted$")) Seq(s"$owner#${m.name.replace("$anonfun$adapted$", "$anonfun$")}") else Nil
      (own.filterNot(keptHere) ++ bridged).filter(l => methods(owner).contains(l.substring(l.indexOf('#') + 1))).distinct.sorted
    }

    /** Whether a lambda of the functional interface `type` handed to `callee` runs there and then: a library's (a production
     *  method may keep it -- a by-name `today` passed on to a client -- so it is read as kept: an undercount, never a false row). */
    private def runsAtOnce(lambdaType: String, callee: String): Boolean =
      !classes.contains(callee.takeWhile(_ != '#')) && (Seq("scala.Function", "scala.runtime.function.", "java.util.function.").exists(lambdaType.startsWith) ||
        (lambdaType == "java.lang.Runnable" || lambdaType == "java.util.concurrent.Callable") && any(HandOvers)(callee))

    /** Whether a lambda is one of `roots` or nested in one; an `$anonfun$adapted$N` (the boxing bridge a Unit- or
     *  primitive-typed lambda is built as) stands for its `$anonfun$N`. */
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

    /** The methods (no lambda) that build each bare lambda of a class (`$anonfun$3`, or the one its `$anonfun$adapted$` bridge
     *  runs): the method whose body names it, or, for one a lambda builds, that lambda's method (a named `run$$anonfun$1` is `run`'s). */
    private def bareBuilders(owner: String): Map[String, Set[String]] = buildersMemo.getOrElseUpdate(owner, {
      val direct: Map[String, Set[String]] = methods(owner).values.flatten.toSeq
        .flatMap(m => m.lambdaTypes.keys.flatMap(l => l +: bridgedBy(owner, l)).filter(_.startsWith("$anonfun$")).map(_ -> m.name))
        .groupBy(_._1).map { case (k, v) => k -> v.map(_._2).toSet }
      def roots(lambda: String, seen: Set[String]): Set[String] = direct.getOrElse(lambda, Set.empty).flatMap { builder =>
        if (builder.startsWith("$anonfun$")) { if (seen(builder)) Set.empty[String] else roots(builder, seen + builder) }
        else Set(if (builder.contains("$$anonfun$")) builder.substring(0, builder.indexOf("$$anonfun$")) else builder)
      }
      direct.keys.map(l => l -> roots(l, Set(l))).toMap
    })
    private val buildersMemo = scala.collection.mutable.Map.empty[String, Map[String, Set[String]]]

    /** A method's lambdas and the by-name or local bodies the compiler lifted into its class (`run$$anonfun$1`, and a
     *  bare `$anonfun$1` it builds -- or, when no method names it, one on its lines: a constructor's lines span the members
     *  initialised after a method, never making that method's lambdas its own): its own code, but the thunks it hands to
     *  production code. */
    def lifted(owner: String, method: ClassReferences.Method): Seq[String] = {
      val handedOn = deferredIn(owner)
      val keptHere = keptLambdas(owner, method)
      val (first, last) = method.lines
      // a default argument's getter only builds its lambda: it runs nothing
      if (method.name.contains("$default$")) return Nil
      val builders = bareBuilders(owner)
      def builtHere(lambda: String): Boolean = builders.get(lambda).filter(_.nonEmpty).fold(true)(_.contains(method.name))
      methods(owner).values.flatten.toSeq.filter { m =>
        isLambda(m.name) && m.name != method.name && (m.name.startsWith(method.name + "$$anonfun$") ||
          m.name.startsWith("$anonfun$") && !isLambda(method.name) && first > 0 && m.lines._1 >= first && m.lines._1 <= last && builtHere(m.name))
      }.filterNot(m => handedOn(m.name) || keptHere.exists(k => m.name == k || m.name.startsWith(k + "$$anonfun$"))).map(m => s"$owner#${m.name}").distinct
    }
  }

  /** Each production method (`binary#name`, overloads as one) that reaches an IO call -> how: the IO call, or the
   *  production method it calls on the way. */
  private def reaching(index: Index, io: String => Boolean = isIo, constructing: Option[Set[String]] = None): Map[String, String] = {
    val calls: Map[String, Seq[String]] = index.classes.toSeq.flatMap { case (owner, c) =>
      c.shape.methods.groupBy(_.name).map { case (name, ms) =>
        // a lambda a lazy val's initializer only hands on is named by its call (the indy's method handle) too: not its to run
        val keptCalls = ms.flatMap(m => index.keptLambdas(owner, m)).map(l => s"$owner#$l").toSet
        s"$owner#$name" -> (constructing match {
          case None => ms.flatMap(_.calls).filterNot(keptCalls) ++ ms.flatMap(index.lifted(owner, _))
          // read for construction: a method's own lambdas are those it runs -- a body's those [[Index.ran]] names, any other
          // method's those it does not keep (a field, a production constructor, a task armer); never one by its handle alone
          case Some(_) =>
            val ran = ms.flatMap(index.runs(owner, _)).toSet
            ms.flatMap(_.calls).filterNot(call => call.takeWhile(_ != '#') == owner && isLambda(call) && !ran(call.stripSuffix("()"))) ++ ran
        }).distinct
      }
    }.toMap
    // read for construction, an adapter's constructor is its own (it may build its resource): no IO of its builder's
    val opaque: String => Boolean = constructing match {
      case Some(adapters) => target => target.endsWith("#<init>") && adapters(topOf(target.takeWhile(_ != '#')))
      case None => _ => false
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
            classes.exists(c => (c.shape.superName +: c.shape.interfaces).exists(p => all.get(p).exists(isPort(all)) && topOf(p) != top)) => top
      }
    }.toSet
  }

  /** The method a site's path starts with: `a.Stamps#now -> java.time.Clock#instant` is `now`. */
  def calledName(reaches: String): String = {
    val first = reaches.split(" -> ").head
    first.substring(first.indexOf('#') + 1).stripSuffix("()")
  }

  /** A warning or an error logged: no effect for the `mixed` measure, but one at construction (a boot-time surprise). */
  def isLoudLog(call: String): Boolean = {
    val hash = call.indexOf('#')
    hash > 0 && any(Seq("org.slf4j.", "play.api.Logger"))(call) && Set("warn", "error")(call.substring(hash + 1).stripSuffix("()"))
  }

  /** The class file methods that BUILD a type: a class's constructor, an object's (or a class's) static initialiser, a
   *  trait's body (`$init$`). */
  val Constructors: Set[String] = Set("<init>", "<clinit>", "$init$")

  /** One construction site (CLAUDE.md, "No IO at construction"): building `typeName` (a binary name: `a.Foo`, an object
   *  `a.Foo$`) reaches IO at `path:line`, in its body's `method`, through `reaches`. */
  final case class Construction(typeName: String, path: String, line: Int, method: String, reaches: String) {
    def row: String = s"$path\t$typeName\t$line\t$method\t$reaches"
  }

  /** Every construction site of the production types outside the adapters and the composition roots: each call of a type's
   *  body (its constructor, static initialiser or trait body) that reaches IO -- the effect sites' IO, a thread pool made, a
   *  warning or error logged -- directly or through any production method (a private method, a forced lazy val, another
   *  type built), and each lambda the body hands to a call that runs it (a library combinator's `map`, an executor):
   *  never one it only keeps (a field, a by-name a production constructor keeps, a `tools.PeriodicLoop` run). A type's
   *  own super constructor and trait bodies are theirs, charged once there; an anonymous class is its creator's doing. */
  def constructionSites(sources: Seq[Source], adapterPaths: Seq[String]): Seq[Construction] = {
    val index = new Index(sources)
    val skipped = adapters(sources, adapterPaths)
    val reach = reaching(index, c => isIo(c) || isLoudLog(c), constructing = Some(skipped))
    def how(owner: String, m: ClassReferences.Method, call: String, line: Int): Option[String] =
      if (isIo(call) || isLoudLog(call)) Some(call)
      else if (isApply(call)) index.evaluatedAt(owner, m, call, line).find(reach.contains).map(t => s"$t -> ${path(t, reach)}")
      else index.targets(call).filterNot(t => t.endsWith("#<init>") && skipped(topOf(t.takeWhile(_ != '#')))).find(reach.contains).map(t => s"$t -> ${path(t, reach)}")
    def own(c: ClassReferences.Compiled)(call: String): Boolean = {
      val hash = call.indexOf('#')
      val (owner, name) = (call.substring(0, math.max(hash, 0)), call.substring(hash + 1).stripSuffix("()"))
      name == "<init>" && (owner == c.name || owner == c.shape.superName) || name == "$init$" && c.shape.interfaces.contains(owner)
    }
    // a body and every lambda it runs, transitively
    def running(owner: String, body: ClassReferences.Method): Seq[ClassReferences.Method] = {
      val seen = scala.collection.mutable.LinkedHashMap(body.name -> Seq(body))
      var frontier = Seq(body)
      while (frontier.nonEmpty) {
        frontier = frontier.flatMap(index.runs(owner, _)).map(_.stripPrefix(owner + "#")).distinct.filterNot(seen.contains)
          .flatMap { name => val ms = index.methods(owner)(name); seen(name) = ms; ms }
      }
      seen.values.flatten.toSeq
    }
    val found = for {
      s <- sources
      c <- s.classes if !skipped(topOf(c.name)) && !isRoot(topOf(c.name)) && !c.name.contains("$anon")
      body <- c.shape.methods if Constructors(body.name)
      m <- running(c.name, body)
      (call, line) <- m.sites if line > 0 && !own(c)(call)
      reaches <- how(c.name, m, call, line)
    } yield Construction(c.name, s.path, line, s"${c.name}#${m.name}", reaches)
    found.groupBy(s => (s.typeName, s.line)).values.map(_.minBy(s => (s.reaches.length, s.reaches))).toSeq.sortBy(s => (s.path, s.typeName, s.line))
  }

  /** Every effect site outside the adapters and the composition roots, by path and line (one a line). */
  def sites(sources: Seq[Source], adapterPaths: Seq[String]): Seq[Site] = {
    val index = new Index(sources)
    val reach = reaching(index)
    val skipped = adapters(sources, adapterPaths)
    // the methods reaching IO other than the clock: an adapter method among them stamps its OWN operation, not a caller's
    val reachesOther = reaching(index, c => isIo(c) && !isClockCall(c))
    def how(owner: String, m: ClassReferences.Method, call: String, line: Int): Option[String] =
      if (isIo(call)) Some(call)
      else if (isApply(call)) index.evaluatedAt(owner, m, call, line).find(reach.contains).map(t => s"$t -> ${path(t, reach)}")
      else index.targets(call).find(reach.contains).map(t => s"$t -> ${path(t, reach)}")
    val found = for {
      s <- sources
      c <- s.classes if !skipped(topOf(c.name)) && !isRoot(topOf(c.name))
      handedOn = index.deferredIn(c.name)
      m <- c.shape.methods if !handedOn(m.name)
      (call, line) <- m.sites if line > 0
      reaches <- how(c.name, m, call, line)
          entry = entryOf(reaches, skipped)
    } yield Site(s.path, line, s"${c.name}#${m.name}", reaches, entry, stamping = skipped(topOf(entry.takeWhile(_ != '#'))) && reachesOther.contains(entry),
      task = taskOf(s"${c.name}#${m.name}", reaches.split(" -> ").toSeq.map(_.stripSuffix("()")).init, index.taskBodies),
      operands = m.operands.getOrElse((call, line), ""))
    // one a line and called method: a pure decision's call on a line is told from an effect's by the names there
    found.groupBy(s => (s.path, s.line, calledName(s.reaches))).values.map(_.minBy(s => (s.reaches.length, s.reaches))).toSeq.sortBy(s => (s.path, s.line, s.reaches))
  }
}
