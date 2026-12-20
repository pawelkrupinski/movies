package testsupport

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.nio.file.Files

class ModuleSourcesSpec extends AnyFlatSpec with Matchers {

  private val declared: Set[String] =
    """\(project in file\("([^".]+)"\)\)""".r.findAllMatchIn(Files.readString(ModuleSources.root.resolve("build.sbt"))).map(_.group(1)).toSet

  // a module whose directory holds no `src` compiles sources kept elsewhere (`quality`: the vendored ratchets library's)
  private val ownSources: Set[String] = declared.filter(module => Files.isDirectory(ModuleSources.root.resolve(module).resolve("src")))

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
