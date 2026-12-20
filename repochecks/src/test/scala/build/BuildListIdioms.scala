package build

import scala.meta.*
import scala.meta.inputs.Input
import scala.meta.parsers.{Parse, Parsed}
import scala.meta.transversers.XtensionCollectionLikeUI

/** The list rule ("Lists: Nil, and prepend") over the build's own Scala sources under `project/`. sbt 1 compiles them with Scala 2.12,
 *  so they leave no TASTy for the shared library's ListAppends, and its ListEmpties walks only the modules' `src/` trees: both
 *  rules are read here from the text instead, parsed in the build's own dialect. Ported from movies' ListIdioms, retired on the
 *  move to the library (669663a5a3): an empty List written other than `Nil`, and an append to a term whose text proves it a List
 *  (a literal, `Nil`, `.toList`, a cons, a name the source declares a List, a fold seeded with one); a List known only by
 *  inference is not seen. */
object BuildListIdioms {

  /** One instance: its line (1-based) and which shape. */
  final case class Finding(line: Int, shape: String)

  /** The source parsed in sbt 1's dialect, or why it could not be. */
  def parse(path: String, text: String): Either[String, Source] =
    Parse.parseSource(Input.VirtualFile(path, text), dialects.Sbt1) match {
      case Parsed.Success(source) => Right(source)
      case error: Parsed.Error    => Left(s"$path: ${error.message}")
    }

  /** Every `List.empty` and empty `List()` of a tree, in source order. */
  def empties(tree: Tree): Seq[Finding] =
    tree.collect {
      case s @ Term.Select(list, Term.Name("empty")) if isList(list)                  => Finding(line(s), "List.empty")
      case a: Term.Apply if a.argClause.values.isEmpty && isListConstructor(a.fun)   => Finding(line(a), "List()")
    }.sortBy(_.line)

  /** Every append to a certain List of a tree, in source order. */
  def appends(tree: Tree): Seq[Finding] = {
    val lists = listNames(tree)
    def certain(t: Term): Boolean = certainList(t, lists)
    tree.collect {
      case i: Term.ApplyInfix if Set(":+", ":+=")(i.op.value) && certain(i.lhs) => Finding(line(i), s"List ${i.op.value}")
      case i: Term.ApplyInfix if Set("++", "++=", ":++")(i.op.value) && certain(i.lhs) && singleListLiteral(i.argClause.values) =>
        Finding(line(i), s"List ${i.op.value} List(...)")
      case a @ Term.Apply.After_4_6_0(Term.Select(lhs, Term.Name(name @ (":+" | "appended"))), _) if certain(lhs) =>
        Finding(line(a), s"List .$name")
    }.sortBy(_.line)
  }

  private def line(t: Tree): Int = t.pos.startLine + 1

  private def isList(t: Tree): Boolean = t match {
    case Term.Name("List")                 => true
    case Term.Select(_, Term.Name("List")) => true
    case _                                 => false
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
    case Term.Name("Nil")                           => true
    case Term.Name(name)                            => names(name)
    case Term.Select(_: Term.This, Term.Name(name)) => names(name)
    case Term.Select(_, Term.Name("toList"))        => true
    case Term.Select(list, Term.Name("empty"))      => isList(list)
    case i: Term.ApplyInfix                         => i.op.value == "::" || i.op.value == ":::"
    case a: Term.Apply                              => isListConstructor(a.fun)
    case Term.Ascribe(_, tpe)                       => isListType(tpe)
    case Term.ApplyType.After_4_6_0(inner, _)       => certainList(inner, names) // `List.empty[T]`
    case _                                          => false
  }

  /** The names a source declares a List: typed `List[...]`, initialised with a certain List, or a fold's accumulator seeded
   *  with one. */
  private def listNames(tree: Tree): Set[String] = {
    def names(pats: Seq[Pat]): Seq[String] = pats.collect { case v: Pat.Var => v.name.value }
    val declared = tree.collect {
      case v: Defn.Val if v.decltpe.exists(isListType) || (v.decltpe.isEmpty && certainList(v.rhs, Set.empty)) => names(v.pats)
      case v: Defn.Var if v.decltpe.exists(isListType) || (v.decltpe.isEmpty && certainList(v.body, Set.empty)) => names(v.pats)
      case v: Decl.Val if isListType(v.decltpe)                                                              => names(v.pats)
      case v: Decl.Var if isListType(v.decltpe)                                                              => names(v.pats)
      case p: Term.Param if p.decltpe.exists(isListType)                                                     => Seq(p.name.value)
    }.flatten
    (declared ++ foldAccumulators(tree)).toSet
  }

  /** The accumulator of every `foldLeft` / `fold` (first parameter) and `foldRight` (second) seeded with a certain List. */
  private def foldAccumulators(tree: Tree): Seq[String] = tree.collect {
    case Term.Apply.After_4_6_0(Term.Apply.After_4_6_0(fold, seed), body) if seed.values.sizeIs == 1 && certainList(seed.values.head, Set.empty) =>
      val position = fold match {
        case Term.Select(_, Term.Name("foldLeft" | "fold"))                                 => Some(0)
        case Term.ApplyType.After_4_6_0(Term.Select(_, Term.Name("foldLeft" | "fold")), _) => Some(0)
        case Term.Select(_, Term.Name("foldRight"))                                         => Some(1)
        case Term.ApplyType.After_4_6_0(Term.Select(_, Term.Name("foldRight")), _)         => Some(1)
        case _                                                                              => None
      }
      position.toSeq.flatMap(at => body.values.flatMap(functionParameter(_, at)))
  }.flatten

  private def functionParameter(t: Term, at: Int): Option[String] = t match {
    case f: Term.Function                   => f.paramClause.values.lift(at).map(_.name.value)
    case Term.Block(List(f: Term.Function)) => f.paramClause.values.lift(at).map(_.name.value)
    case _                                  => None
  }
}
