package testsupport

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.nio.file.Files

class ModuleSourcesSpec extends AnyFlatSpec with Matchers {

  private val declared: Set[String] =
    """\(project in file\("([^".]+)"\)\)""".r.findAllMatchIn(Files.readString(ModuleSources.root.resolve("build.sbt"))).map(_.group(1)).toSet

  // `quality` compiles the vendored ratchets library's sources (build.sbt points it at vendor/ratchets/jvm): no tree of its own
  private val ownSources: Set[String] = declared - "quality"

  "the source walk" should "reach every module build.sbt declares with sources of its own, and nothing else" in {
    ownSources should contain allOf ("geodata", "common", "identity", "scrapers", "testkit", "worker", "web", "e2e")
    declared should contain("quality")
    Files.readString(ModuleSources.root.resolve("build.sbt")) should include("vendor/ratchets/jvm")
    ModuleSources.scalaDirectories().map(dir => ModuleSources.named(dir).takeWhile(_ != '/')).toSet shouldBe ownSources
  }

  it should "leave the test-support modules out of production" in {
    val modules = ModuleSources.productionScalaFiles.map(file => ModuleSources.named(file).takeWhile(_ != '/')).toSet
    modules should contain allOf ("geodata", "common", "identity", "scrapers", "worker", "web")
    modules should not contain "testkit"
  }
}
