package testsupport

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.nio.file.Files

class ModuleSourcesSpec extends AnyFlatSpec with Matchers {

  private val declared: Set[String] =
    """\(project in file\("([^".]+)"\)\)""".r.findAllMatchIn(Files.readString(ModuleSources.root.resolve("build.sbt"))).map(_.group(1)).toSet

  // `quality` compiles the vendored ratchets library's sources (build.sbt, "Code-quality and coupling measures"): no tree of its own
  // and `ratchets-test-support` the vendored library's ThePoint and Equivalence (build.sbt, `ratchetsTestSupport`): its sources are the library's, not a tree of the repository
  private val ownSources: Set[String] = declared - "quality" - "ratchets-test-support"

  "the source walk" should "reach every module build.sbt declares with sources of its own, and nothing else" in {
    ownSources should contain allOf ("geodata", "common", "identity", "scrapers", "testkit", "worker", "web", "e2e")
    declared should contain("quality")
    ModuleSources.scalaDirectories().map(dir => ModuleSources.named(dir).takeWhile(_ != '/')).toSet shouldBe ownSources
  }

  it should "leave the test-support modules out of production" in {
    val modules = ModuleSources.productionScalaFiles.map(file => ModuleSources.named(file).takeWhile(_ != '/')).toSet
    modules should contain allOf ("geodata", "common", "identity", "scrapers", "worker", "web")
    modules should not contain "testkit"
  }
}
