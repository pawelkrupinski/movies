package services.identity

import org.openjdk.jol.info.GraphLayout

/** What a graph of objects takes on the heap, as JOL lays it out: the specs' footprint bounds (a model holds one record per
 *  candidate film, docs/design/identity-model-memory.md). The test JVM sets `jol.magicFieldOffset` (build.sbt). */
object Footprint {
  /** Everything reachable from `roots`. */
  def of(roots: AnyRef*): GraphLayout = GraphLayout.parseInstance(roots*)

  /** What `second`, a record equal to `first`, holds beyond it, in bytes. */
  def beside(first: AnyRef, second: AnyRef): Long = of(first, second).totalSize - of(first).totalSize

  /** How many instances of `kind` `roots` hold beyond what `others` reach: a difference of two totals taken in one parse
   *  each, never a layout's `subtract`, which keys objects by ADDRESS (a collection between two layouts moves them). */
  def instancesBeside(roots: Seq[AnyRef], others: Seq[AnyRef], kind: Class[?]): Long =
    of(roots ++ others*).getClassCounts.count(kind) - of(others*).getClassCounts.count(kind)

  /** The small values ([[services.identity.measures.RecordValues]]) two equal records hold as two instances: the names of
   *  the fields whose values are equal but not one -- a country list by its codes. */
  def unsharedSmallValues(a: services.identity.measures.Film, b: services.identity.measures.Film): Seq[String] =
    (Seq[(String, (Any, Any))]("year" -> (a.year, b.year), "runtime" -> (a.runtime, b.runtime), "originalLanguage" -> (a.originalLanguage, b.originalLanguage)) ++
      a.countries.toSeq.flatten.zip(b.countries.toSeq.flatten).map(codes => "countries" -> codes))
      .collect { case (name, (x, y)) if x == y && !(x.asInstanceOf[AnyRef] eq y.asInstanceOf[AnyRef]) => name }.distinct
}
