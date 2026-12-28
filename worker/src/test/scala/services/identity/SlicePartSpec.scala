package services.identity

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.SpecPool

import java.nio.file.Path

/**
 * A real-family spec in parts ([[SliceParts]]): the committed slices of its part, each resolved on its own and side by
 * side, a test of a slice outside the change's countries cancelled before it reads its slice's result.
 */
abstract class SlicePartSpec(part: Int) extends AnyFlatSpec with Matchers with tools.CountryScope {

  override protected def countriesOf(testName: String): Seq[String] =
    if testName.contains("slices/") then Seq(PopulationMonotonicitySpec.countryOf(Path.of(testName.split(' ').last))) else Nil

  // this part's slices ([[SliceParts]]): the spec is <Spec>Part<k>Spec, k = 1 to SliceParts.Count
  protected val slices: Seq[Path] = SliceParts.of(part, PopulationMonotonicitySpec.sliceDirs)

  /** `read` of every one of `dirs`, the slices side by side: each reads its own answers and shares nothing with another. */
  protected def sideBySide[A](dirs: Seq[Path])(read: Path => A): Map[Path, A] =
    SpecPool.usingContext(math.max(1, Runtime.getRuntime.availableProcessors / 2)) { ec =>
      dirs.zip(scripts.ParallelTasks.all(dirs)(read)(using ec)).toMap
    }
}
