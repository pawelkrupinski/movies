package services.identity

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*

/**
 * THE FAMILY CHECK OVER EVERY DRIFT SLICE ([[FamilyConvergence]]): each committed drift slice's families walked over their
 * population lattice from the slice's own answers alone. A slice is cut over that lattice too
 * ([[scripts.IdentityDrift.cut]]), so a sub-population's question is the slice's answer, never a gap read as unknown:
 * the walk lacks nothing.
 *
 * IN TWO HALVES (2026-12-31): the walk is ~1,900 busy cpu-s, a quarter of what Main's unit rows ran, and on one row beside
 * drift shard 0 it was the pole (`test (worker-identity)` 14-19 min, Main 52912645660, 52933393999). `Part1Spec` and
 * `Part2Spec` each walk half the slices, cut by [[SliceParts]]' measured cost (parts 1-2 and parts 3-4), so two rows carry it.
 */
abstract class FamilyConvergenceSlicesSpec(half: Int) extends AnyFlatSpec with Matchers {
  import FamilyConvergenceSlicesSpec.*

  private val slices = slicesOf(half)

  slices.foreach { dir =>
    "A drift slice" should s"answer every question its families' lattice asks: ${root.relativize(dir)}" in {
      val run = FamilyConvergence.check(FamilyConvergence.sliceCorpus(dir, "slices"), Map.empty, FamilyConvergence.Options())
      withClue("cut it again (scripts/identity-slice --emit-drift-slice): ")(run.lacking shouldBe empty)
    }
  }
}

object FamilyConvergenceSlicesSpec {
  val Halves = 2

  private val root = Path.of("test", "resources", "fixtures", "drift-slices")

  val All: Seq[Path] = Files.list(root).iterator.asScala.filter(Files.isDirectory(_)).flatMap(cc => Files.list(cc).iterator.asScala)
    .filter(d => Files.exists(d.resolve("slice.json.gz"))).toSeq.sortBy(_.toString)

  /** The slices half `half` (1 or 2) walks: [[SliceParts]]' parts 1-2, or 3-4. */
  def slicesOf(half: Int): Seq[Path] = {
    require((1 to Halves).contains(half), s"half $half: not 1 to $Halves")
    val perHalf = SliceParts.Count / Halves
    ((half - 1) * perHalf + 1 to half * perHalf).flatMap(SliceParts.of(_, All))
  }
}

class FamilyConvergenceSlicesPart1Spec extends FamilyConvergenceSlicesSpec(1)
class FamilyConvergenceSlicesPart2Spec extends FamilyConvergenceSlicesSpec(2)
