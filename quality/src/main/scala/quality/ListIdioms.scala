package quality

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.util.concurrent.Executors

import scala.jdk.CollectionConverters.*
import scala.meta.*
import scala.meta.inputs.Input
import scala.meta.parsers.{Parse, Parsed}
import scala.meta.transversers.XtensionCollectionLikeUI

import quality.QualityReport.SourceFile

/**
 * THE LIST IDIOMS (the owner, 2026-12-13: "don't use List.empty, use Nil, it's idiomatic Scala, also don't append to List,
 * prepend then reverse (if reversed is not okay), drop this to zero"; CLAUDE.md, "Lists: Nil, and prepend"), over EVERY
 * Scala source -- each module's `src/<any>/scala`, the kits, the build's `project/` sources -- read from its scalameta tree, per source:
 *
 *   list-empty   `List.empty` (`List.empty[T]`) and an empty `List()` / `List[T]()`: write `Nil` (typed where inference
 *                needs it: `var seen: List[String] = Nil`, `foldLeft[List[T]](Nil)`)
 *   list-append  `xs :+ x`, `xs :+= x`, `xs.appended(x)` and `xs ++ List(...)` / `xs ++= List(...)` whose left side is
 *                CERTAINLY a List: prepend and reverse once, or grow a `Vector` / builder
 *
 * Both limit 0, held by scripts/ci/quality_ratchet.py's `safety` ratchet in test/resources/scala-safety-baseline.tsv.
 *
 * THE LIMIT OF `list-append`: the measure has no types (no SemanticDB), so a left side counts only when its text proves it
 * a List -- a `List(...)` literal, `Nil`, a `.toList`, a `::` / `:::` cons, a `List.empty`, an ascription to `List[...]`,
 * or a NAME the source declares a List: a val, var or parameter typed `List[...]`, a val or var initialised with one of
 * those shapes, or the accumulator of a `foldLeft` / `fold` (`foldRight`: its second parameter) seeded with one. A name
 * is the source's, not its scope's: a List-typed `acc` in one method makes `acc :+ x` count in another of the file, even
 * where that `acc` is a Vector (rename one). A List whose type is only inferred from a call (`val xs = rows.map(f)`) does
 * not count; the bytecode does know it (`invokevirtual scala/collection/immutable/List.$colon$plus`), which is how the
 * sweep that brought this to 0 found every site on 2026-12-13. `Vector`, `Seq`, `Array` and `ListBuffer` appends are
 * fine and never count.
 *
 * The measures' own fixtures (common's tools.measurefixture, which holds every kind's positive twin) are not measured.
 */
object ListIdioms {

  val Kinds: Seq[String] = Seq("list-empty", "list-append")

  /** The measures' fixture tree: its positive twins count by design (quality's MeasureFixturesSpec holds them). */
  val FixtureTree: String = "common/src/test/scala/tools/measurefixture/"

  /** Every `List.empty` and empty `List()` of a tree, in source order. */
  def empties(tree: Tree): Seq[Safety.Finding] =
    tree.collect {
      case s @ Term.Select(list, Term.Name("empty")) if isList(list) => Safety.Finding(line(s), "List.empty")
      case a: Term.Apply if a.argClause.values.isEmpty && isListConstructor(a.fun) => Safety.Finding(line(a), "List()")
    }.sortBy(_.line)

  /** Every append to a certain List of a tree, in source order. */
  def appends(tree: Tree): Seq[Safety.Finding] = {
    val lists = listNames(tree)
    def certain(t: Term): Boolean = certainList(t, lists)
    tree.collect {
      case i: Term.ApplyInfix if Set(":+", ":+=")(i.op.value) && certain(i.lhs) => Safety.Finding(line(i), s"List ${i.op.value}")
      case i: Term.ApplyInfix if Set("++", "++=", ":++")(i.op.value) && certain(i.lhs) && singleListLiteral(i.argClause.values) =>
        Safety.Finding(line(i), s"List ${i.op.value} List(...)")
      case a @ Term.Apply.After_4_6_0(Term.Select(lhs, Term.Name(name @ (":+" | "appended"))), _) if certain(lhs) =>
        Safety.Finding(line(a), s"List .$name")
    }.sortBy(_.line)
  }

  /** The rows: the limits, then one row a source and kind with any instance (its count). */
  def rows(found: Seq[(String, Seq[Safety.Finding], Seq[Safety.Finding])]): Seq[String] =
    Kinds.map(kind => s"limit\t$kind\t0") ++ counted(found).map { case (kind, path, fs) => s"$kind\t$path\t${fs.size}" }

  /** One line an instance (scripts/ratchet-explain): `<kind><TAB><path><TAB>finding<TAB><path>:<line><TAB><what>`. */
  def explained(found: Seq[(String, Seq[Safety.Finding], Seq[Safety.Finding])]): Seq[String] =
    counted(found).flatMap { case (kind, path, fs) => fs.map(f => s"$kind\t$path\tfinding\t$path:${f.line}\t${f.what}") }

  private def counted(found: Seq[(String, Seq[Safety.Finding], Seq[Safety.Finding])]): Seq[(String, String, Seq[Safety.Finding])] =
    found.flatMap { case (path, empty, append) => Seq(("list-empty", path, empty), ("list-append", path, append)) }
      .filter(_._3.nonEmpty).sortBy(c => (c._1, c._2))

  /** Every source measured, each parsed (Scala 3, or the build's Scala 2 for `project/`): (path, empties, appends). A
   *  source neither dialect reads fails the measure, naming it (a source left out would be a hole in the ratchet). */
  def measure(sources: Seq[SourceFile]): Seq[(String, Seq[Safety.Finding], Seq[Safety.Finding])] = measureParsed(parseAll(sources))

  /** The list idioms of sources already parsed (path, tree). */
  def measureParsed(trees: Seq[(String, Source)]): Seq[(String, Seq[Safety.Finding], Seq[Safety.Finding])] =
    trees.map { case (path, tree) => (path, empties(tree), appends(tree)) }

  /** Every source parsed once (Scala 3, or the build's Scala 2 for `project/`), for every measure over all the Scala sources
   *  (the list idioms, the value-class lambdas). A source neither dialect reads fails, naming it. */
  def parseAll(sources: Seq[SourceFile]): Seq[(String, Source)] = {
    val pool = Executors.newFixedThreadPool(Runtime.getRuntime.availableProcessors) // parsing is the whole cost
    val parsed =
      try sources.map(s => pool.submit(() => s.path -> parse(s))).map(_.get)
      finally pool.shutdown()
    val errors = parsed.collect { case (_, Left(error)) => error }
    if (errors.nonEmpty) throw new IllegalStateException(s"scala sources: cannot parse ${errors.size} source(s):\n${errors.mkString("\n")}")
    parsed.collect { case (path, Right(tree)) => path -> tree }
  }

  private def parse(s: SourceFile): Either[String, Source] =
    MethodMeasures.parse(s.path, s.text).left.flatMap { scala3 =>
      Parse.parseSource(Input.VirtualFile(s.path, s.text), dialects.Sbt1) match {
        case Parsed.Success(source) => Right(source)
        case _: Parsed.Error        => Left(scala3)
      }
    }

  /** Every Scala source of the repository: each top-level directory's `src/<tree>/scala`, and the build's `project/` sources; the
   *  measures' fixtures aside. Sorted by path. */
  def sources(root: Path): Seq[SourceFile] = {
    val tops = list(root).filter(p => Files.isDirectory(p) && !p.getFileName.toString.startsWith("."))
    val trees = tops.flatMap(top => list(top.resolve("src")).map(_.resolve("scala"))).filter(Files.isDirectory(_))
    val nested = trees.flatMap { tree =>
      val walk = Files.walk(tree)
      try walk.iterator.asScala.filter(scalaFile).toList
      finally walk.close()
    }
    val build = list(root.resolve("project")).filter(scalaFile)
    (nested ++ build).map(p => SourceFile(root.relativize(p).toString, new String(Files.readAllBytes(p), StandardCharsets.UTF_8)))
      .filterNot(_.path.startsWith(FixtureTree)).sortBy(_.path)
  }

  private def list(dir: Path): List[Path] =
    if (!Files.isDirectory(dir)) Nil
    else {
      val stream = Files.list(dir)
      try stream.iterator.asScala.toList
      finally stream.close()
    }

  private def scalaFile(p: Path): Boolean = Files.isRegularFile(p) && p.toString.endsWith(".scala")

  private def line(t: Tree): Int = t.pos.startLine + 1

  private def isList(t: Tree): Boolean = t match {
    case Term.Name("List")                                       => true
    case Term.Select(_, Term.Name("List"))                       => true
    case _                                                       => false
  }

  private def isListConstructor(fun: Term): Boolean = fun match {
    case Term.ApplyType.After_4_6_0(list, _) => isList(list)
    case other                               => isList(other)
  }

  private def isListType(t: Type): Boolean = t match {
    case Type.Apply.After_4_6_0(Type.Name("List") | Type.Select(_, Type.Name("List")), _) => true
    case _                                                                                 => false
  }

  /** `List(...)`, one argument list of one or more elements: the appended part of `xs ++ List(x)`. */
  private def singleListLiteral(args: Seq[Term]): Boolean = args match {
    case Seq(a: Term.Apply) => isListConstructor(a.fun) && a.argClause.values.nonEmpty
    case _                  => false
  }

  /** Whether a term's text proves it a List, given the names the source declares one. */
  private def certainList(t: Term, names: Set[String]): Boolean = t match {
    case Term.Name("Nil")                                            => true
    case Term.Name(name)                                             => names(name)
    case Term.Select(_: Term.This, Term.Name(name))                  => names(name)
    case Term.Select(_, Term.Name("toList"))                         => true
    case Term.Select(list, Term.Name("empty"))                       => isList(list)
    case i: Term.ApplyInfix                                          => i.op.value == "::" || i.op.value == ":::"
    case a: Term.Apply                                               => isListConstructor(a.fun)
    case Term.Ascribe(_, tpe)                                        => isListType(tpe)
    case Term.ApplyType.After_4_6_0(inner, _)                        => certainList(inner, names) // `List.empty[T]`
    case _                                                           => false
  }

  /** The names a source declares a List: typed `List[...]`, initialised with a certain List, or a fold's accumulator
   *  seeded with one. */
  private def listNames(tree: Tree): Set[String] = {
    def names(pats: Seq[Pat]): Seq[String] = pats.collect { case v: Pat.Var => v.name.value }
    val declared = tree.collect {
      case v: Defn.Val if v.decltpe.exists(isListType) || (v.decltpe.isEmpty && certainList(v.rhs, Set.empty)) => names(v.pats)
      case v: Defn.Var if v.decltpe.exists(isListType) || (v.decltpe.isEmpty && certainList(v.body, Set.empty)) => names(v.pats)
      case v: Decl.Val if isListType(v.decltpe) => names(v.pats)
      case v: Decl.Var if isListType(v.decltpe) => names(v.pats)
      case p: Term.Param if p.decltpe.exists(isListType) => Seq(p.name.value)
    }.flatten
    (declared ++ foldAccumulators(tree)).toSet
  }

  /** The accumulator of every `foldLeft` / `fold` (first parameter) and `foldRight` (second) seeded with a certain List. */
  private def foldAccumulators(tree: Tree): Seq[String] = tree.collect {
    case Term.Apply.After_4_6_0(Term.Apply.After_4_6_0(fold, seed), body) if seed.values.sizeIs == 1 && certainList(seed.values.head, Set.empty) =>
      val position = fold match {
        case Term.Select(_, Term.Name("foldLeft" | "fold"))                                        => Some(0)
        case Term.ApplyType.After_4_6_0(Term.Select(_, Term.Name("foldLeft" | "fold")), _)        => Some(0)
        case Term.Select(_, Term.Name("foldRight"))                                                => Some(1)
        case Term.ApplyType.After_4_6_0(Term.Select(_, Term.Name("foldRight")), _)                => Some(1)
        case _                                                                                     => None
      }
      position.toSeq.flatMap(at => body.values.flatMap(functionParameter(_, at)))
  }.flatten

  private def functionParameter(t: Term, at: Int): Option[String] = t match {
    case f: Term.Function                => f.paramClause.values.lift(at).map(_.name.value)
    case Term.Block(List(f: Term.Function)) => f.paramClause.values.lift(at).map(_.name.value)
    case _                               => None
  }
}
