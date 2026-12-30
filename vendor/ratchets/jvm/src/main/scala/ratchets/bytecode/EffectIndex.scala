package ratchets.bytecode

/** The production class files, indexed: each class's methods by name, its subtypes, its supertypes. */
private[bytecode] final class EffectIndex(sources: Seq[MixedEffects.Source], rules: MixedEffects.Rules) {
  import MixedEffects.*
  import EffectCalls.{HandOvers, any}
  val classes: Map[String, ClassReferences.Compiled] = sources.flatMap(_.classes).map(c => c.name -> c).toMap
  val methods: Map[String, Map[String, Seq[ClassReferences.Method]]] =
    classes.map { case (n, c) => n -> c.shape.methods.groupBy(_.name) }

  /** The rules' verdict on a call, given once: thousands of methods make the same few calls. */
  def isIo(call: String): Boolean = judged.getOrElseUpdate(call, rules.judge.isIo(call))
  private val judged = scala.collection.mutable.Map.empty[String, Boolean]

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

  /** The production classes holding a BODY a call `owner#name` may run ([[targets]]' classes whose method of that name is
    * not abstract), told by the call's `descriptors` when there are any (an override's bridge takes the erased descriptor:
    * it counts for its class; a mixin forwarder for the trait it forwards to). Two or more: the call dispatches among
    * implementations, and which one runs is the caller's receiver's, chosen where it was built.
    */
  def implementations(call: String, descriptors: Set[String]): Seq[String] =
    targets(call).flatMap { target =>
      val hash = target.indexOf('#')
      val (owner, name) = (target.substring(0, hash), target.substring(hash + 1))
      methods(owner)
        .getOrElse(name, Nil)
        .filter(m => (m.flags & AbstractFlag) == 0 && (descriptors.isEmpty || descriptors(m.descriptor)))
        .map(m => mixedFrom(m, name).getOrElse(owner))
    }.distinct

  /** The trait whose own method a class's method of `name` only forwards to (a mixin forwarder calls the trait's static
    * `name$`): every class mixing the trait in runs that one body.
    */
  private def mixedFrom(m: ClassReferences.Method, name: String): Option[String] =
    m.calls.collectFirst { case call if call.endsWith(s"#$name$$") => call.takeWhile(_ != '#') }

  /** The class file's ACC_ABSTRACT method flag: a declaration with no body. */
  private val AbstractFlag = 0x0400

  /** The ACC_BRIDGE method flag: the compiler's forwarder taking an override's erased descriptor. */
  private val BridgeFlag = 0x0040

  /** The overload of `owner#name` a call with `descriptors` runs, when `owner` declares two or more methods of that name
    * (bridges aside): the one whose descriptor is the call's, or for a bridge's the methods of its arity it may forward to;
    * none for a name with one method.
    */
  def overload(owner: String, name: String, descriptors: Set[String]): Seq[ClassReferences.Method] = {
    val declared = methods.get(owner).flatMap(_.get(name)).getOrElse(Nil)
    val own = declared.filter(m => (m.flags & BridgeFlag) == 0)
    if (own.map(_.descriptor).distinct.size < 2) Nil
    else
      declared.filter(m => descriptors(m.descriptor)).flatMap { m =>
        if ((m.flags & BridgeFlag) == 0) Seq(m)
        else own.filter(o => arity(o.descriptor) == arity(m.descriptor))
      }.distinct
  }

  /** The number of parameters a method descriptor takes. */
  private def arity(descriptor: String): Int =
    "\\[*(?:L[^;]*;|[ZBCSIJFD])".r.findAllIn(descriptor.substring(1, descriptor.indexOf(')'))).size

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
      val direct = directBuilders(owner)
      direct.keys.map(l => l -> builderRoots(direct, l, Set(l))).toMap
    }
  )

  /** Each bare lambda of a class -> the methods (or lambdas) whose body names it, or the one its bridge runs. */
  private def directBuilders(owner: String): Map[String, Set[String]] =
    methods(owner).values.flatten.toSeq
      .flatMap(m =>
        m.lambdaTypes.keys
          .flatMap(l => l +: bridgedTo(owner, l).map(_.stripPrefix(owner + "#")))
          .filter(_.startsWith("$anonfun$"))
          .map(_ -> m.name))
      .groupBy(_._1)
      .map { case (k, v) => k -> v.map(_._2).toSet }

  /** The methods that build `lambda`, through the lambdas that build it (`seen`: those already followed). */
  private[bytecode] def builderRoots(direct: Map[String, Set[String]], lambda: String, seen: Set[String]): Set[String] =
    direct.getOrElse(lambda, Set.empty).flatMap { builder =>
      if (!builder.startsWith("$anonfun$")) Set(methodOfLifted(builder))
      else if (seen(builder)) Set.empty[String]
      else builderRoots(direct, builder, seen + builder)
    }

  /** The method a lifted body belongs to (`run$$anonfun$1` is `run`'s). */
  private def methodOfLifted(builder: String): String =
    if (builder.contains("$$anonfun$")) builder.substring(0, builder.indexOf("$$anonfun$")) else builder

  private val buildersMemo = scala.collection.mutable.Map.empty[String, Map[String, Set[String]]]

  /** A method's lambdas and the by-name or local bodies the compiler lifted into its class (`run$$anonfun$1`, and a
    * bare `$anonfun$1` on its lines -- with `site-rule built-lambdas`, one it builds, or, when no method names it, one on
    * its lines: a constructor's lines span the members initialised after a method, never making that method's lambdas
    * its own): its own code, but the thunks it hands to production code.
    */
  def lifted(owner: String, method: ClassReferences.Method): Seq[String] =
    // a default argument's getter only builds its lambda: it runs nothing
    if (method.name.contains("$default$")) Nil
    else {
      val handedOn = deferredIn(owner)
      val keptHere = keptLambdas(owner, method)
      methods(owner).values.flatten.toSeq
        .filter(isLiftedFrom(owner, method, _))
        .filterNot(m => handedOn(m.name) || keptHere.exists(k => m.name == k || m.name.startsWith(k + "$$anonfun$")))
        .map(m => s"$owner#${m.name}")
        .distinct
    }

  private def isLiftedFrom(owner: String, method: ClassReferences.Method, m: ClassReferences.Method): Boolean =
    isLambda(m.name) && m.name != method.name &&
      (m.name.startsWith(method.name + "$$anonfun$") || bareOnLinesOf(owner, method, m))

  /** A bare `$anonfun$N` on the lines of a method that is no lambda itself, one it builds. */
  private def bareOnLinesOf(owner: String, method: ClassReferences.Method, m: ClassReferences.Method): Boolean = {
    val (first, last) = method.lines
    m.name.startsWith("$anonfun$") && !isLambda(method.name) && first > 0 && m.lines._1 >= first &&
    m.lines._1 <= last && builtHere(owner, method, m.name)
  }

  private def builtHere(owner: String, method: ClassReferences.Method, lambda: String): Boolean =
    !rules.siteRules(SiteRule.BuiltLambdas) ||
      bareBuilders(owner).get(lambda).filter(_.nonEmpty).fold(true)(_.contains(method.name))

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
