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

  /** The modules whose main sources compile under `-source:future` (the owner's stricter-scalac plan, step 3), smallest first. */
  private val sourceFutureModules = Seq("geodata", "base", "http", "common", "testkit", "itkit", "identity", "scrapers", "worker", "web")

  /** The modules whose TEST sources compile under it too (step 3b: `.settings(sourceFutureTests)`), in the order they were converted. */
  private val sourceFutureTestModules = Seq("scrapers", "worker", "common", "identity", "web", "base", "http", "testkit", "repochecks", "e2e")

  /** A module's `lazy val <module> = (project in file(...))` block of build.sbt, comments removed. */
  private def moduleBlock(module: String): String = {
    val code  = RepoFile.withoutComments(RepoFile.read("build.sbt"))
    val start = code.indexOf(s"lazy val $module = (project in file(")
    start should be >= 0
    val rest = code.drop(start + 1)
    val end  = rest.indexOf("\nlazy val ")
    rest.take(if end < 0 then rest.length else end)
  }

  "the modules converted to -source:future" should "apply the sourceFuture settings, which add the flag to Compile only" in {
    val settings = RepoFile.withoutComments(RepoFile.read("build.sbt"))
    settings should include("Compile / scalacOptions += LintCompile.SourceFuture")
    settings should include("Test / scalacOptions -= LintCompile.SourceFuture")
    RepoFile.withoutComments(RepoFile.read("project/LintCompile.scala")) should include("val SourceFuture   = \"-source:future\"")
    sourceFutureModules.foreach { module =>
      withClue(s"$module: ") { moduleBlock(module) should include(".settings(sourceFuture)") }
    }
  }

  "the modules whose tests are converted" should "apply sourceFutureTests, which puts the flag back on Test and Fixtures" in {
    val settings = RepoFile.withoutComments(RepoFile.read("build.sbt"))
    settings should include("Test / scalacOptions += LintCompile.SourceFuture")
    settings should include("Fixtures / scalacOptions += LintCompile.SourceFuture")
    sourceFutureTestModules.foreach { module =>
      withClue(s"$module: ") { moduleBlock(module) should include(".settings(sourceFutureTests)") }
    }
  }
}
