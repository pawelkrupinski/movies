package ratchets.quality

import java.nio.file.{Files, Path, Paths}

import scala.collection.immutable.VectorBuilder
import scala.quoted.Quotes
import scala.tasty.inspector.{Inspector, Tasty, TastyInspector}
import scala.util.Try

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
  def of(root: Path, modules: Seq[Module], excluded: Set[String]): Result = {
    val read = modules.map(inspectModule(root, _))
    val hits = read.flatMap(_._1).filterNot(hit => excluded.contains(hit.path))
    Result(hits.distinct.sortBy(hit => (hit.path, hit.line, hit.call)), read.map(_._2).sum)
  }

  /** One module's hits and the count of its TASTy files; a module whose TASTy cannot be read fails, naming it. */
  private def inspectModule(root: Path, module: Module): (Vector[Hit], Int) = {
    val tastyFiles = module.classDirectories.filter(Files.isDirectory(_)).flatMap(tastyUnder)
    val collector = new Collector(root)
    inspectAll(tastyFiles, module, collector)
    (collector.result, tastyFiles.size)
  }

  /** The inspector throws on a TASTy it cannot unpickle (a newer compiler's, a truncated file) and answers false when
    * the compile it runs reports errors; either way the module fails, named, with that as the cause.
    */
  private def inspectAll(tastyFiles: Seq[Path], module: Module, collector: Collector): Unit =
    if (tastyFiles.nonEmpty)
      Try(
        TastyInspector.inspectAllTastyFiles(
          tastyFiles.map(_.toString).toList,
          Nil,
          module.classpath.map(_.toString).toList
        )(collector)
      )
        .filter(identity)
        .failed
        .foreach(cause =>
          throw new IllegalStateException(s"list-append: the TASTy of module ${module.name} could not be read", cause))

  /** The rows bin/quality_ratchet.py holds: the vacuity floor's count, the limit, then a row per source holding an
    * append (its count).
    */
  def rows(result: Result): Seq[String] =
    Seq(s"scanned\tlist-append-tasty-files\t${result.tastyFiles}", "limit\tlist-append\t0") ++
      result.hits.groupBy(_.path).toSeq.sortBy(_._1).map((path, hits) => s"list-append\t$path\t${hits.size}")

  /** One line an append for bin/ratchet-explain: `list-append<TAB><path><TAB>finding<TAB><path>:<line><TAB><call>`. */
  def explained(result: Result): Seq[String] =
    result.hits.map(hit => s"list-append\t${hit.path}\tfinding\t${hit.path}:${hit.line}\t${hit.call}")

  /** The module inputs `sbt qualityTastyInputs` writes: `<module><TAB><class dirs, ':'-joined><TAB><classpath>`. */
  def parseModules(lines: Seq[String]): Seq[Module] =
    lines.filter(_.trim.nonEmpty).map { line =>
      line.split('\t') match {
        case Array(name, directories, classpath) =>
          Module(name, split(directories), split(classpath))
        case _ => throw new IllegalArgumentException(s"list-append: not a module input line: $line")
      }
    }

  private def split(paths: String): Seq[Path] =
    paths.split(java.io.File.pathSeparatorChar).toSeq.filter(_.nonEmpty).map(Paths.get(_))

  private def tastyUnder(directory: Path): Seq[Path] = QualityReport.filesEnding(directory, ".tasty").sorted

  /** Reads one module's TASTy; `result` is complete once the inspector returns. Used by one thread. */
  final private class Collector(root: Path) extends Inspector {
    private val found = new VectorBuilder[Hit]

    def result: Vector[Hit] = found.result()

    def inspect(using quotes: Quotes)(tastys: List[Tasty[quotes.type]]): Unit = {
      import quotes.reflect.*
      val listClass = Symbol.requiredClass("scala.collection.immutable.List")
      val iterableOnceClass = Symbol.requiredClass("scala.collection.IterableOnce")
      tastys.foreach(tasty => found ++= unitHits(root, tasty.ast, listClass, iterableOnceClass))
    }
  }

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
