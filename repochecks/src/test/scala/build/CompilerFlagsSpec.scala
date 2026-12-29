package build

import deploy.RepoFile
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The Scala 3.10.1 warning flags measured clean on every module's main AND test sources (2026-12-26) stay in the shared
 *  options of build.sbt: a flag dropped, or commented out, reopens the code to what it refuses. */
class CompilerFlagsSpec extends AnyFlatSpec with Matchers {

  /** build.sbt's shared `ThisBuild / scalacOptions` list, comments removed. */
  private lazy val sharedOptions: String = {
    val code  = RepoFile.withoutComments(RepoFile.read("build.sbt"))
    val start = code.indexOf("ThisBuild / scalacOptions ++= Seq(")
    start should be >= 0
    val block = code.drop(start)
    block.take(block.indexOf("ThisBuild / javacOptions"))
  }

  "the shared compiler options" should "refuse a pattern that can never match and a recursive call that silently takes a default" in {
    Seq("-Wimplausible-patterns", "-Wrecurse-with-default").foreach { flag =>
      withClue(s"$flag: ") { sharedOptions should include("\"" + flag + "\"") }
    }
  }

  "the lint compile's options" should "leave -Wunreasonable-catch out: 181 of its 182 findings were false positives on enum definitions" in {
    val lintCompile = RepoFile.withoutComments(RepoFile.read("project/LintCompile.scala"))
    lintCompile should not include "-Wunreasonable-catch"
  }

  "the shared compiler options" should "refuse a union inferred for a type argument in every compile configuration, tests included" in {
    sharedOptions should include("\"-Winfer-union\"")
    val mainOnly = RepoFile.withoutComments(RepoFile.read("project/MainSourceInitChecks.scala"))
    mainOnly should not include "-Winfer-union"
  }

  /** A module's `lazy val <module> = (project in file(...))` block of build.sbt, comments removed. */
  private def moduleBlock(module: String): String = {
    val code  = RepoFile.withoutComments(RepoFile.read("build.sbt"))
    val start = code.indexOf(s"lazy val $module = (project in file(")
    start should be >= 0
    val rest = code.drop(start + 1)
    val end  = rest.indexOf("\nlazy val ")
    rest.take(if end < 0 then rest.length else end)
  }

  /** The modules left out of `-source:future`: vendored library sources held byte-equal to it, written in the old syntax. */
  private val vendoredModules = Seq("ratchetsTestSupport", "quality")

  "-source:future" should "come from the shared options, so every compile of every module has it" in {
    sharedOptions should include("LintCompile.SourceFuture")
    RepoFile.withoutComments(RepoFile.read("project/LintCompile.scala")) should include("val SourceFuture   = \"-source:future\"")
  }

  it should "have no per-module copy: no module adds it back to one configuration" in {
    val settings = RepoFile.withoutComments(RepoFile.read("build.sbt"))
    settings should not include "sourceFuture"
    settings should not include "scalacOptions += LintCompile.SourceFuture"
  }

  it should "be taken off only by the vendored modules" in {
    vendoredModules.foreach { module =>
      withClue(s"$module: ") { moduleBlock(module) should include("LintCompile.SourceFuture") }
    }
    val settings = RepoFile.withoutComments(RepoFile.read("build.sbt"))
    settings.split("LintCompile.SourceFuture", -1).length - 1 shouldBe (vendoredModules.length + 1) // the shared option and one removal each
  }

  /** The modules whose main sources compile clean under `-Yexplicit-nulls` (the stricter-scalac plan's step 4, one module at a time). */
  private val explicitNullsModules = Seq("geodata", "base", "http", "common", "identity", "scrapers", "worker", "web")

  "-Yexplicit-nulls" should "be on in the main sources of every module measured clean, and off in the test configurations" in {
    RepoFile.withoutComments(RepoFile.read("project/LintCompile.scala")) should include("val ExplicitNulls  = \"-Yexplicit-nulls\"")
    val shared = RepoFile.withoutComments(RepoFile.read("build.sbt"))
    shared should include("Compile / scalacOptions += LintCompile.ExplicitNulls")
    shared should include("Test / scalacOptions -= LintCompile.ExplicitNulls")
    shared should include("Fixtures / scalacOptions -= LintCompile.ExplicitNulls")
    explicitNullsModules.foreach { module =>
      withClue(s"$module: ") { moduleBlock(module) should include(".settings(explicitNulls)") }
    }
    shared.split("\\.settings\\(explicitNulls\\)", -1).length - 1 shouldBe explicitNullsModules.length
  }
}
