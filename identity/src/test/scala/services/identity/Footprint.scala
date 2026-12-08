package services.identity

import org.openjdk.jol.info.GraphLayout

/** What a graph of objects takes on the heap, as JOL lays it out: the specs' footprint bounds (a model holds one record per
 *  candidate film, docs/design/identity-model-memory.md). The test JVM sets `jol.magicFieldOffset` (build.sbt). */
object Footprint {
  /** Everything reachable from `roots`. */
  def of(roots: AnyRef*): GraphLayout = GraphLayout.parseInstance(roots*)
}
