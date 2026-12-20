package ratchets.quality

import scala.meta.*
import scala.meta.prettyprinters.XtensionSyntax
import scala.meta.transversers.XtensionCollectionLikeUI

/** THE OPTIONAL BOOLEANS (core standards lane a3, 2026-12-17, adopted from movies' optional_booleans.py; the owner,
  * 2026-12-05: "no optional booleans if possible (unless for serialization / wire format) - use enums"): a three-state
  * value (yes / no / unknown) is a named type whose cases say what they mean, never a Boolean that may be absent.
  * Counted, in any main or test source, each type `Option[Boolean]`, also spelled `scala.Option[...]`,
  * `Option[java.lang.Boolean]` or `Option[scala.Boolean]`. Read from the parsed source, so a comment or a string never
  * counts. A wire shape (a JSON field, a Tapir query parameter) keeps its name and is parsed into a domain type once,
  * at the boundary: the fix, not an exemption.
  */
object OptionalBooleans {

  /** One three-state Boolean: where it is, and how it was written. */
  final case class Hit(path: String, line: Int, written: String)

  /** The hits of `sources` (path -> text), in path and line order; a source scalameta cannot parse fails, naming it. */
  def of(sources: Seq[(String, String)]): Seq[Hit] =
    sources.flatMap { (path, text) =>
      MethodMeasures.parse(path, text) match {
        case Left(error) => throw new IllegalStateException(s"optional-boolean: cannot parse $path: $error")
        case Right(tree) => hitsIn(path, tree)
      }
    }

  /** The rows bin/quality_ratchet.py holds: the limit, then a row per source holding one (its count). */
  def rows(hits: Seq[Hit]): Seq[String] =
    "limit\toptional-boolean\t0" +:
      hits.groupBy(_.path).toSeq.sortBy(_._1).map((path, found) => s"optional-boolean\t$path\t${found.size}")

  /** One line a three-state Boolean for bin/ratchet-explain:
    * `optional-boolean<TAB><path><TAB>finding<TAB><path>:<line><TAB><as written>`.
    */
  def explained(hits: Seq[Hit]): Seq[String] =
    hits.map(hit => s"optional-boolean\t${hit.path}\tfinding\t${hit.path}:${hit.line}\t${hit.written}")

  private def hitsIn(path: String, tree: Tree): Seq[Hit] =
    tree
      .collect {
        case applied @ Type.Apply.After_4_6_0(option, arguments) if isOption(option) && isBoolean(arguments.values) =>
          Hit(path, applied.pos.startLine + 1, applied.syntax)
      }
      .sortBy(_.line)

  private def isOption(tpe: Type): Boolean = tpe match {
    case Type.Name("Option")                 => true
    case Type.Select(_, Type.Name("Option")) => true
    case _                                   => false
  }

  private def isBoolean(arguments: List[Type]): Boolean = arguments match {
    case List(Type.Name("Boolean"))                 => true
    case List(Type.Select(_, Type.Name("Boolean"))) => true
    case _                                          => false
  }
}
