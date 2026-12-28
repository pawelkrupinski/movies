package testsupport

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.nio.file.Files

/** The list-append rule ("Lists: Nil, and prepend") holds every Scala source -- production, tests, it, page, fixtures, the
 *  kits -- but the shared library's ListAppends reads only the compiled trees coupling.sbt's `qualityTastyInputs` lists.
 *  On the move to the library (669663a5a3) it listed each module's Compile and Test code alone, and every `it`, `page`,
 *  `fixtures` and e2e source left the rule unseen. Every source tree the walk finds must have its input line. */
class ListAppendInputsSpec extends AnyFlatSpec with Matchers {

  private val listed: Set[String] =
    """tastyLine\("([^"]+)"""".r.findAllMatchIn(Files.readString(ModuleSources.root.resolve("coupling.sbt"))).map(_.group(1)).toSet

  /** The input line a `<module>/src/<config>/scala` tree is read through: its module's for main and test code, its own else. */
  private def lineFor(module: String, config: String): String =
    if config == "main" || config == "test" then module else s"$module-$config"

  "the list-append rule's inputs" should "list every Scala source tree the build compiles" in {
    val trees = ModuleSources.scalaDirectories().map(dir => (ModuleSources.named(dir).takeWhile(_ != '/'), dir.getParent.getFileName.toString))
    trees.map((module, config) => lineFor(module, config)).toSet.diff(listed) shouldBe empty
  }
}
