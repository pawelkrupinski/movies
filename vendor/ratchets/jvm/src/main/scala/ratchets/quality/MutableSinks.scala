package ratchets.quality

import java.nio.file.Path

import scala.quoted.Quotes

import ListAppends.{Hit, Result}

/** THE `mutable-sink` KIND (opt-in: the measure rules' `opt-in<TAB>mutable-sink` row): a method's parameter whose job is to be
  * written to, so the method reports into it instead of returning what it found. One hit per parameter, in production
  * sources, read from the compiled code: an alias or an opaque type hides a function from a reader of the text.
  *
  * COUNTED, when the body does it:
  *   - a callback told of failures: a function answering Unit that takes a Throwable, called;
  *   - a callback with a type of its own: an alias of, or an opaque type over, a function of ONE argument answering Unit,
  *     called, directly or through an extension method of its type;
  *   - a collection only ever added to (a mutable buffer, set, queue or builder, a java.util.Collection): each use in the
  *     body adds to it or hands it to another method, and at least one adds.
  *
  * NOT COUNTED, because nothing in the code tells them from an effect or from state: any other callback (`String => Unit`,
  * a page's consumer, a pause), a collection the body also reads, a map (a memo, held state), a text builder or a writer, an array, a
  * java.util.concurrent type (a hand-over between threads). Nor a constructor's parameter (wiring), an override's (the
  * interface's signature), or the receiver of an extension method. Nor a callback passed on uncalled.
  */
object MutableSinks {

  val Kind: String = "mutable-sink"

  /** The members that only add, by the names the Scala and Java collections share. */
  private val Adders = Set(
    "+=", "++=", "+=:", "++=:", "addOne", "addAll", "append", "appendAll", "prepend", "prependAll", "add", "addFirst", "addLast",
    "offer", "offerFirst", "offerLast", "enqueue", "enqueueAll", "push", "pushAll", "insert", "insertAll")

  private val Growable = "scala.collection.mutable.Growable"
  private val JavaCollection = "java.util.Collection"
  /** Collections that grow but are state or text, not a place to report. */
  private val NotSinks = Set("scala.collection.mutable.Map", "scala.collection.mutable.StringBuilder")

  /** What a parameter's type makes of it. */
  private enum Sink(val remedy: String) derives CanEqual {
    case FailureCallback extends Sink("a callback told of failures; return them beside the result")
    case NamedCallback extends Sink("a callback the method reports into; return what it is told beside the result")
    case Collection extends Sink("a collection the method only adds to; return what it adds")
  }

  /** What the body does with one parameter. */
  final private case class Uses(calls: Int, adds: Int, others: Int) {
    def ++(more: Uses): Uses = Uses(calls + more.calls, adds + more.adds, others + more.others)

    def are(sink: Sink): Boolean = sink match {
      case Sink.Collection => adds > 0 && calls == 0 && others == 0
      case _               => calls > 0
    }
  }

  private val Called = Uses(1, 0, 0)
  private val Added = Uses(0, 1, 0)
  private val Other = Uses(0, 0, 1)
  private val Unused = Uses(0, 0, 0)

  /** The kind's rows over the `production` sources: the floor's count, the limit, then a row per source holding a hit. */
  def rows(result: Result, production: Set[String]): Seq[String] = TastyRules.rows(Kind, in(result, production))

  /** One line a hit, naming the parameter and what to do instead. */
  def explained(result: Result, production: Set[String]): Seq[String] =
    TastyRules.explained(Kind, in(result, production))(_.call)

  private def in(result: Result, production: Set[String]): Result =
    result.copy(hits = result.hits.filter(hit => production(hit.path)))

  /** The sinks one compilation unit's methods take; [[TastyRules]] reads it beside the other rules in one pass. */
  private[quality] def hits(using quotes: Quotes)(root: Path, unit: quotes.reflect.Tree): Vector[Hit] = {
    import quotes.reflect.*
    val path = ListAppends.relative(root, unit.pos.sourceFile.path)
    val found = Vector.newBuilder[Hit]
    val methods = new TreeTraverser {
      override def traverseTree(tree: Tree)(owner: Symbol): Unit = {
        tree match {
          case method: DefDef => method.rhs.foreach(body => found ++= sinksOf(path, method, body))
          case _              => ()
        }
        super.traverseTree(tree)(owner)
      }
    }
    methods.traverseTree(unit)(Symbol.spliceOwner)
    found.result()
  }

  private def sinksOf(using quotes: Quotes)(path: String, method: quotes.reflect.DefDef, body: quotes.reflect.Term): Seq[Hit] = {
    import quotes.reflect.*
    val symbol = method.symbol
    val given_ = symbol.isClassConstructor || symbol.flags.is(Flags.Synthetic) || symbol.allOverriddenSymbols.nonEmpty
    val parameters = method.termParamss.flatMap(_.params).drop(if (symbol.flags.is(Flags.ExtensionMethod)) 1 else 0)
    for {
      parameter <- if (given_) Nil else parameters
      sink <- sinkOf(parameter.tpt.tpe)
      if usesOf(parameter.symbol, body).are(sink)
    } yield Hit(path, parameter.pos.startLine + 1, s"${parameter.name}: ${parameter.tpt.tpe.show(using Printer.TypeReprShortCode)}: ${sink.remedy}")
  }

  private def sinkOf(using quotes: Quotes)(written: quotes.reflect.TypeRepr): Option[Sink] = {
    import quotes.reflect.*
    val meant = underlying(written)
    val isCallback = meant.isFunctionType && !meant.isContextFunctionType && meant.typeArgs.lastOption.exists(_ =:= TypeRepr.of[Unit])
    if (!isCallback) Option.when(isCollector(meant))(Sink.Collection)
    else if (written.typeSymbol.fullName != meant.typeSymbol.fullName)
      Option.when(meant.typeArgs.size == 2)(Sink.NamedCallback)
    else Option.when(meant.typeArgs.init.exists(isThrowable))(Sink.FailureCallback)
  }

  private def isThrowable(using quotes: Quotes)(argument: quotes.reflect.TypeRepr): Boolean =
    !(argument =:= quotes.reflect.TypeRepr.of[Nothing]) && argument <:< quotes.reflect.TypeRepr.of[Throwable]

  private def isCollector(using quotes: Quotes)(meant: quotes.reflect.TypeRepr): Boolean = {
    val bases = meant.classSymbol.toSeq.flatMap(_ => meant.baseClasses.map(_.fullName))
    bases.exists(name => name == Growable || name == JavaCollection) && !bases.exists(NotSinks) &&
    !bases.headOption.exists(_.startsWith("java.util.concurrent."))
  }

  /** The type behind an alias and behind an opaque type, which the compiler keeps closed outside its own scope. */
  @annotation.tailrec
  private def underlying(using quotes: Quotes)(written: quotes.reflect.TypeRepr): quotes.reflect.TypeRepr = {
    import quotes.reflect.*
    written.dealias match {
      case named: TypeRef if named.isOpaqueAlias                      => underlying(named.translucentSuperType)
      case AppliedType(named: TypeRef, arguments) if named.isOpaqueAlias =>
        underlying(named.translucentSuperType.appliedTo(arguments))
      case other                                                      => other
    }
  }

  /** Everything `body` does with `parameter`; handing it to a method as an argument is neither a write nor a read. */
  private def usesOf(using quotes: Quotes)(parameter: quotes.reflect.Symbol, body: quotes.reflect.Term): Uses =
    new BodyReader[quotes.type](quotes)(parameter).read(body)

  /** Reads what one method's body does with one of its parameters. */
  final private class BodyReader[Q <: Quotes](val quotes: Q)(parameter: quotes.reflect.Symbol) {
    import quotes.reflect.*
    private given quotes.type = quotes
    private given CanEqual[Symbol, Symbol] = CanEqual.derived

    def read(body: Term): Uses = Folding.foldTree(Unused, body)(parameter.owner)

    private def isIt(tree: Tree): Boolean = tree match {
      case name: Ident    => name.symbol == parameter
      case Typed(term, _) => isIt(term)
      case _              => false
    }

    private object Folding extends TreeAccumulator[Uses] {
      def foldTree(before: Uses, tree: Tree)(owner: Symbol): Uses = tree match {
        case Block(statements, result) =>
          foldTree(statements.foldLeft(before)((sofar, each) => discarded(sofar, each, owner)), result)(owner)
        case call: Apply               => applied(before, call, owner)
        case name if isIt(name)        => before ++ Other
        case other                     => foldOverTree(before, other)(owner)
      }
    }

    /** `xs.add(x)` answers whether it added: an add only where nothing reads the answer. */
    private def discarded(before: Uses, statement: Tree, owner: Symbol): Uses = statement match {
      case Apply(Select(receiver, name), arguments) if isIt(receiver) && Adders(name) =>
        Folding.foldTrees(before ++ Added, arguments)(owner)
      case other => Folding.foldTree(before, other)(owner)
    }

    private def applied(before: Uses, call: Apply, owner: Symbol): Uses = {
      val (function, written) = TastyCalls.flattened(call)
      val arguments = written.map(bare)
      val (own, rest) = arguments.partition(isIt)
      val called = before ++ kept(function, own) ++ onReceiver(function, arguments, call)
      val through = if (isReceiver(function)) called else Folding.foldTree(called, function)(owner)
      if (function.symbol.name == "foreach") rest.foldLeft(through)((sofar, argument) => ofEach(sofar, argument, owner))
      else Folding.foldTrees(through, rest)(owner)
    }

    private def isReceiver(function: Term): Boolean = function match {
      case Select(receiver, _) => isIt(receiver)
      case _                   => false
    }

    /** A call of the parameter's own member, or of an extension method on it. */
    private def onReceiver(function: Term, arguments: List[Term], call: Apply): Uses = function match {
      case Select(receiver, name) if isIt(receiver) => memberUse(name, call.tpe)
      case _ if function.symbol.flags.is(Flags.ExtensionMethod) && arguments.headOption.exists(isIt) => Called
      case _ => Unused
    }

    /** Building a value with the parameter keeps it. */
    private def kept(function: Term, own: List[Term]): Uses =
      if (own.nonEmpty && builds(function.symbol)) Other else Unused

    /** What a `foreach` runs: its answer is discarded. */
    private def ofEach(before: Uses, argument: Tree, owner: Symbol): Uses = argument match {
      case Lambda(_, run) => discarded(before, run, owner)
      case other          => Folding.foldTree(before, other)(owner)
    }
  }

  private def memberUse(using quotes: Quotes)(name: String, answer: quotes.reflect.TypeRepr): Uses =
    if (name == "apply") Called
    else if (Adders(name) && !(answer.widen =:= quotes.reflect.TypeRepr.of[Boolean])) Added
    else Other

  /** Building a value keeps the parameter: a constructor, or a companion's `apply`. */
  private def builds(using quotes: Quotes)(function: quotes.reflect.Symbol): Boolean =
    function.isClassConstructor ||
      (function.name == "apply" && function.owner.flags.is(quotes.reflect.Flags.Module) && function.owner.companionClass.exists)

  private def bare(using quotes: Quotes)(argument: quotes.reflect.Term): quotes.reflect.Term = argument match {
    case quotes.reflect.NamedArg(_, value) => value
    case value                             => value
  }
}
