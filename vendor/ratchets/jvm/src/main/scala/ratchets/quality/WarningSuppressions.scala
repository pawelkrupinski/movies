package ratchets.quality

import scala.meta.*
import scala.meta.prettyprinters.XtensionSyntax
import scala.meta.transversers.XtensionCollectionLikeUI

/** The `suppress-warnings` kind (the repo owner, 2026-12-25: `@SuppressWarnings` is refused outright): every
  * `@SuppressWarnings(...)` and `@nowarn` annotation, on a class, a def, a val or an expression (`(e: @nowarn)`), in any
  * main or test Scala source, qualified or not (`@scala.annotation.nowarn`). One kind for both: they silence the same
  * thing (a compiler warning at its site), so one row a source holds either. Read from the parsed source, so a comment or
  * a string never counts, nor the `import scala.annotation.nowarn`. Java sources are not read (scalameta parses Scala
  * alone).
  *
  * The remedy is in the explanation of each hit: fix the warning, or keep it as a dated row, with its reason, of the
  * `scala-warnings-exceptions` table; an annotation a fatal-warnings compile needs is a dated row of the
  * `suppress-warnings-exceptions` table, held to its file's count.
  */
object WarningSuppressions {

  import SourceHits.Hit

  val Kind: String = "suppress-warnings"

  private val Annotations = Set("SuppressWarnings", "nowarn")
  private val Remedy =
    "fix the warning, or add a dated row to the scala-warnings-exceptions table" +
      " (an annotation a fatal-warnings compile needs: the suppress-warnings-exceptions table)"

  /** The hits of `sources` (path -> text), in path and line order; a source scalameta cannot parse fails, naming it. */
  def of(sources: Seq[(String, String)]): Seq[Hit] = SourceHits.in(Kind, sources)(hitsIn)

  /** The rows bin/quality_ratchet.py holds: the vacuity floor's count, the limit, then a row per source holding one. */
  def rows(sources: Int, hits: Seq[Hit]): Seq[String] =
    Seq(s"scanned\t$Kind-sources\t$sources", s"limit\t$Kind\t0") ++ SourceHits.countRows(Kind, hits)

  /** One line an annotation for bin/ratchet-explain, naming the remedy. */
  def explained(hits: Seq[Hit]): Seq[String] =
    SourceHits.explained(Kind, hits.map(hit => hit.copy(written = s"${hit.written}: $Remedy")))

  private def hitsIn(path: String, tree: Tree): Seq[Hit] =
    tree
      .collect { case annotation: Mod.Annot if Annotations(SourceRules.baseName(annotation.init.tpe)) => annotation }
      .map(found => Hit(path, found.pos.startLine + 1, found.syntax))
      .sortBy(_.line)
}
