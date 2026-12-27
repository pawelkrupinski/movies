package ratchets.quality

import java.nio.file.{Path, Paths}

import scala.quoted.Quotes

/** The appends to an immutable `List` (Paweł, 2026-12-13: "don't append to List, prepend then reverse"): appending
  * copies the whole list, O(n), so a loop that appends is O(n²), and `x :: xs` then one `.reverse` (or a `Vector`) says
  * the same thing idiomatically. The rule needs the receiver's STATIC type, which source text does not carry (`acc :+
  * x` is fine on a Vector), so it reads the compiled code: the TASTy every Scala 3 compile writes beside its classes,
  * typed by the compiler itself (`scala.tasty.inspector`), never a guess from names.
  *
  * AN APPEND is a call on a receiver whose static type is a `List` (`Nil` and `::` included): `:+` and `appended` (`xs
  * :+= x` is `xs = xs :+ x`, so it is one too), and `++`, `:++`, `appendedAll` or `concat` whose one argument is a
  * collection built from ONE element (`xs ++ List(x)`, `xs ++ Seq(x)`, `xs ++ Some(x)`). Concatenating two lists (`xs
  * ++ ys`) and prepending (`x :: xs`, `x +: xs`, `List(x) ++ xs`) are not appends.
  *
  * WHAT IT READS: each `.tasty` file of the class directories it is given, typed against that module's classpath. A hit
  * counts only at a position in the compilation unit's own source, so a library's inline expansion (an assertion
  * macro's body, a derivation) never counts, while a caller's own code inside one (`assert(xs :+ x == ys)`) does. WHAT
  * IT CANNOT SEE: a source that is not compiled into the directories it is given (bin/quality-report and CI's unit row
  * give every main source, and the test sources of the modules `sbt unit` and `sbt postdeploy` compile; the
  * it/e2e/smoke test sources compile in their own CI rows and are not read here).
  */
object ListAppends {

  /** One append: where it is, and which call. */
  final case class Hit(path: String, line: Int, call: String) derives CanEqual

  /** One module's compiled code to read: its class directories (`.tasty` files under them) and the classpath that types
    * them.
    */
  final case class Module(name: String, classDirectories: Seq[Path], classpath: Seq[Path]) derives CanEqual

  /** The hits, in path and line order, and how many `.tasty` files were read (the vacuity floor's input). */
  final case class Result(hits: Seq[Hit], tastyFiles: Int)

  /** The calls that append their one argument to a List receiver. */
  val AppendCalls: Set[String] = Set(":+", "appended")

  /** The calls that append a collection: an append when that collection is built from one element. */
  val ConcatenateCalls: Set[String] = Set("++", ":++", "appendedAll", "concat")

  /** The appends in `modules`' compiled code, each source path relative to `root`; `excluded` paths are not read (the
    * fixture holding the shapes on purpose). A module whose TASTy the inspector cannot read fails, naming it: a module
    * left out would be a hole in the ratchet.
    */
  def of(root: Path, modules: Seq[Module], excluded: Set[String]): Result =
    TastyRules.read(root, modules, excluded).listAppends

  /** The appends in one compilation unit's TASTy; [[TastyRules]] reads it beside the other rules in one pass. */
  private[quality] def hits(using quotes: Quotes)(root: Path, unit: quotes.reflect.Tree): Vector[Hit] = {
    import quotes.reflect.*
    unitHits(root, unit, Symbol.requiredClass("scala.collection.immutable.List"), Symbol.requiredClass("scala.collection.IterableOnce"))
  }

  /** The rows bin/quality_ratchet.py holds: the vacuity floor's count, the limit, then a row per source holding an
    * append (its count).
    */
  def rows(result: Result): Seq[String] = TastyRules.rows("list-append", result)

  /** One line an append for bin/ratchet-explain: `list-append<TAB><path><TAB>finding<TAB><path>:<line><TAB><call>`. */
  def explained(result: Result): Seq[String] = TastyRules.explained("list-append", result)(_.call)

  /** The module inputs `sbt qualityTastyInputs` writes: `<module><TAB><class dirs, ':'-joined><TAB><classpath>`. */
  def parseModules(lines: Seq[String]): Seq[Module] = TastyRules.parseModules(lines)

  /** The appends at a position in the unit's own source: a library's inline expansion never counts, while a caller's
    * own code inside one does.
    */
  private def unitHits(using quotes: Quotes)(
      root: Path,
      unit: quotes.reflect.Tree,
      listClass: quotes.reflect.Symbol,
      iterableOnceClass: quotes.reflect.Symbol): Vector[Hit] = {
    import quotes.reflect.*
    val unitSource = unit.pos.sourceFile.path
    val found = Vector.newBuilder[Hit]
    val traverser = new TreeTraverser {
      override def traverseTree(tree: Tree)(owner: Symbol): Unit = {
        tree match {
          case Apply(function, arguments) =>
            appendCall(function, arguments, listClass, iterableOnceClass)
              .filter(_ => tree.pos.sourceFile.path == unitSource)
              .foreach(call => found += Hit(relative(root, unitSource), tree.pos.startLine + 1, call))
          case _ => ()
        }
        super.traverseTree(tree)(owner)
      }
    }
    traverser.traverseTree(unit)(Symbol.spliceOwner)
    found.result()
  }

  private def isList(using quotes: Quotes)(receiver: quotes.reflect.Term, listClass: quotes.reflect.Symbol): Boolean = {
    import quotes.reflect.*
    val receiverType = receiver.tpe.widen.dealias
    !(receiverType =:= TypeRepr.of[Nothing]) && !(receiverType =:= TypeRepr.of[Null]) &&
    receiverType.derivesFrom(listClass)
  }

  private def elements(using quotes: Quotes)(arguments: List[quotes.reflect.Term]): Option[Int] = {
    import quotes.reflect.*
    arguments match {
      case List(Typed(Repeated(values, _), _)) => Some(values.size)
      case List(Typed(_, _))                   => None // `xs*`: a spread, its size unknown
      case values                              => Some(values.size)
    }
  }

  private def isOneElement(using quotes: Quotes)(
      argument: quotes.reflect.Term,
      iterableOnceClass: quotes.reflect.Symbol): Boolean = {
    import quotes.reflect.*
    argument match {
      case Inlined(_, Nil, expansion) => isOneElement(expansion, iterableOnceClass)
      case Apply(factory, arguments)  =>
        factory.symbol.name == "apply" && argument.tpe.widen.derivesFrom(iterableOnceClass) &&
        elements(arguments).contains(1)
      case _ => false
    }
  }

  private def appendCall(using quotes: Quotes)(
      function: quotes.reflect.Term,
      arguments: List[quotes.reflect.Term],
      listClass: quotes.reflect.Symbol,
      iterableOnceClass: quotes.reflect.Symbol): Option[String] = {
    import quotes.reflect.*
    val selected = function match {
      case TypeApply(selection, _) => selection
      case selection               => selection
    }
    selected match {
      case Select(receiver, name) => appendName(name, arguments, iterableOnceClass).filter(_ => isList(receiver, listClass))
      case _                      => None
    }
  }

  /** The call's name when its name and arguments append (to a List receiver, which is judged last): an append, or a
    * concatenation of one element.
    */
  private def appendName(using quotes: Quotes)(
      name: String,
      arguments: List[quotes.reflect.Term],
      iterableOnceClass: quotes.reflect.Symbol): Option[String] =
    if (AppendCalls.contains(name)) Some(name)
    else if (ConcatenateCalls.contains(name) && arguments.size == 1 && arguments.headOption.exists(isOneElement(_, iterableOnceClass)))
      Some(s"$name of one element")
    else None

  private[quality] def relative(root: Path, sourcePath: String): String = {
    val path = Paths.get(sourcePath)
    (if (path.isAbsolute) root.toAbsolutePath.normalize.relativize(path.normalize) else path).toString
  }
}
