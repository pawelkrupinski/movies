package ratchets.quality

import scala.meta.*
import scala.meta.prettyprinters.XtensionSyntax
import scala.meta.transversers.XtensionCollectionLikeUI

/** The empty Lists not written `Nil` (Paweł, 2026-12-13: "don't use List.empty, use Nil, it's idiomatic Scala"):
  * `List.empty`, `List.empty[A]`, `List()`, `List[A]()` and the pattern `case List() =>`, in any main or test source
  * (also spelled through a package, `scala.List.empty`). Read from the parsed source, so a comment or a string never
  * counts. Where `Nil` alone leaves an accumulator's type to inference (`foldLeft(List.empty[A])`), the fix is
  * `foldLeft[List[A]](Nil)` or an ascription (`Nil: List[A]`), never `List.empty`.
  */
object ListEmpties {

  /** One empty List: where it is, and how it was written. */
  final case class Hit(path: String, line: Int, written: String)

  /** The hits of `sources` (path -> text), in path and line order; a source scalameta cannot parse fails, naming it. */
  def of(sources: Seq[(String, String)]): Seq[Hit] =
    sources.flatMap { (path, text) =>
      MethodMeasures.parse(path, text) match {
        case Left(error) => throw new IllegalStateException(s"list-empty: cannot parse $path: $error")
        case Right(tree) => hitsIn(path, tree)
      }
    }

  /** The rows bin/quality_ratchet.py holds: the vacuity floor's count, the limit, then a row per source holding an
    * empty List (its count).
    */
  def rows(sources: Int, hits: Seq[Hit]): Seq[String] =
    Seq(s"scanned\tlist-empty-sources\t$sources", "limit\tlist-empty\t0") ++
      hits.groupBy(_.path).toSeq.sortBy(_._1).map((path, found) => s"list-empty\t$path\t${found.size}")

  /** One line an empty List for bin/ratchet-explain:
    * `list-empty<TAB><path><TAB>finding<TAB><path>:<line><TAB><as written>`.
    */
  def explained(hits: Seq[Hit]): Seq[String] =
    hits.map(hit => s"list-empty\t${hit.path}\tfinding\t${hit.path}:${hit.line}\t${hit.written}")

  private def hitsIn(path: String, tree: Tree): Seq[Hit] =
    tree
      .collect {
        case select @ Term.Select(list, Term.Name("empty")) if isList(list) => select
        case apply @ Term.Apply.After_4_6_0(list, arguments) if arguments.values.isEmpty && isListConstructor(list) =>
          apply
        case pattern @ Pat.Extract.After_4_6_0(list, arguments) if arguments.values.isEmpty && isList(list) => pattern
      }
      .map(found => Hit(path, found.pos.startLine + 1, found.syntax))
      .sortBy(_.line)

  private def isListConstructor(term: Term): Boolean = term match {
    case Term.ApplyType.After_4_6_0(list, _) => isList(list)
    case list                                => isList(list)
  }

  private def isList(term: Term): Boolean = term match {
    case Term.Name("List")                 => true
    case Term.Select(_, Term.Name("List")) => true
    case _                                 => false
  }
}
