package ratchets.quality

import ratchets.config.Parallel

import scala.meta.Tree

/** What the measures that read a written construct from the parsed source (an empty List, an optional Boolean) share:
  * the hit, reading every source, and the rows and explanation of the hits. A comment or a string never counts, the
  * source being parsed.
  */
object SourceHits {

  /** One written construct: where it is, and how it was written. */
  final case class Hit(path: String, line: Int, written: String) derives CanEqual

  /** What `find` reads (the hits, or the hits with what a measure tells apart) from each of `sources` (path -> text), in path and line order; a source scalameta cannot
    * parse fails, naming it and the `measure`.
    */
  def in[A](measure: String, sources: Seq[(String, String)])(find: (String, Tree) => Seq[A]): Seq[A] =
    Parallel.map(sources) { (path, text) =>
      MethodMeasures.parse(path, text) match {
        case Left(error) => throw new IllegalStateException(s"$measure: cannot parse $path: $error")
        case Right(tree) => find(path, tree)
      }
    }.flatten

  /** A row per source holding a hit (its count): `<measure><TAB><path><TAB><count>`. */
  def countRows(measure: String, hits: Seq[Hit]): Seq[String] =
    hits.groupBy(_.path).toSeq.sortBy(_._1).map((path, found) => s"$measure\t$path\t${found.size}")

  /** A kind's rows with its vacuity floor: the sources it read, its limit 0, then a row per source holding a hit. */
  private[quality] def flooredRows(measure: String, sources: Int, hits: Seq[Hit]): Seq[String] =
    Seq(s"scanned\t$measure-sources\t$sources", s"limit\t$measure\t0") ++ countRows(measure, hits)

  /** [[explained]], each line ending in what to do about it. */
  private[quality] def remedied(measure: String, hits: Seq[Hit], remedy: String): Seq[String] =
    explained(measure, hits.map(hit => hit.copy(written = s"${hit.written}: $remedy")))

  /** One line a hit for bin/ratchet-explain: `<measure><TAB><path><TAB>finding<TAB><path>:<line><TAB><as written>`. */
  def explained(measure: String, hits: Seq[Hit]): Seq[String] =
    hits.map(hit => s"$measure\t${hit.path}\tfinding\t${hit.path}:${hit.line}\t${hit.written}")
}
