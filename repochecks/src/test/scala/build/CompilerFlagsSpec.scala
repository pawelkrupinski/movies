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

  "the main-only compiler options" should "refuse a union inferred for a type argument in main sources" in {
    val mainOnly = RepoFile.withoutComments(RepoFile.read("project/MainSourceInitChecks.scala"))
    mainOnly should include("val inferUnion = \"-Winfer-union\"")
    mainOnly should include("MainOnlyFlags.inferUnion")
  }
}
