package deploy

import tools.ScratchDirectories
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.nio.file.{Files, Path}
import scala.sys.process.*

/**
 * The cases of [[ConvergenceReuseSpec]] that run the real `scripts/ci/convergence_reuse.py` (python3): the judgement
 * over the cases that must NOT reuse, and the rows main expects.
 */
class ConvergenceReuseIntegrationSpec extends AnyFlatSpec with Matchers with ScratchDirectories {

  private val Script = "scripts/ci/convergence_reuse.py"
  private def leg    = RepoFile.read(".github/workflows/country-convergence-leg.yml")

  // the two suites' rows (the owner, 2026-11-08: Identity takes runs the takes rows, Identity model convergence the rest)
  private lazy val rows: Seq[String]      = Seq("python3", Script, "expected-rows").!!.linesIterator.toSeq
  private lazy val takesRows: Seq[String] = Seq("python3", Script, "expected-rows", "--suite", "takes").!!.linesIterator.toSeq
  private val mainInputs =
    """{"profile": "false", "jvm-options": "", "runner": "", "takes-base": "", "takes-only": "false", "recording": "",
      |"takes-countries": "", "takes-no-store": "false", "takes-skip": "shadow"}""".stripMargin

  private def json(text: String): Path = {
    val file = tempFile("reuse", ".json")
    Files.writeString(file, text)
    file
  }

  private def jobs(names: Seq[String], failed: String): String = {
    val callers = names.map(n => "leg " + n.substring(n.indexOf('('))).distinct
    (Seq("preflight") ++ names ++ callers).map { n =>
      s"""{"name": "$n", "status": "completed", "conclusion": "${if n == failed then "failure" else "success"}"}"""
    }.mkString("[", ",", "]")
  }

  /** Why the source does not hold; empty when it does. */
  private def judge(conclusion: String = "success", sourceKey: String = "k1", orderPhases: String = "both",
                    takesOnly: String = "false", ran: Seq[String] = rows ++ takesRows, failed: String = "",
                    suite: String = "convergence"): Seq[String] = {
    val file  = if suite == "takes" then "identity-takes.yml" else "identity-model-convergence.yml"
    val run   = s"""{"id": 2821, "path": ".github/workflows/$file", "status": "completed",
                   |"conclusion": "$conclusion", "head_sha": "${"a" * 40}"}""".stripMargin
    val facts = s"""{"key": "$sourceKey", "pairs": {"pl": "573 x tree"}, "order_phases": "$orderPhases", "reused_from": "",
                   |"inputs": ${mainInputs.replace("\"takes-only\": \"false\"", s"\"takes-only\": \"$takesOnly\"")}}""".stripMargin
    val mine  = s"""{"key": "k1", "pairs": {"pl": "573 x tree"}, "order_phases": "both", "inputs": $mainInputs,
                   |"suite": "$suite", "expected_rows": [${(if suite == "takes" then takesRows else rows).map(r => s"\"$r\"").mkString(",")}],
                   |"takes_bases": {"pl": ["${"b" * 40}", "${"b" * 40}", true]}}""".stripMargin
    Seq("python3", Script, "judge", "--run", json(run).toString, "--jobs", json(jobs(ran, failed)).toString,
      "--facts", json(facts).toString, "--mine", json(mine).toString).!!.linesIterator.filter(_.nonEmpty).toSeq
  }

  "a source run" should "be reused when it ran every row main runs, green, over the same tree" in {
    judge() shouldBe empty
  }

  it should "not be reused over a different tree" in {
    judge(sourceKey = "k2").mkString should include("the tree differs")
  }

  // Off main, order-phases.sh may run p01 alone (two arrival orders compared, not three): never main's verdict.
  it should "not be reused when it ran one order-independence phase" in {
    judge(orderPhases = "one").mkString should include("order-independence phases 'one'")
    judge(ran = rows.filterNot(_.startsWith("order-independence-p12"))).mkString should
      include("`order-independence-p12 (germany)` did not run there")
  }

  it should "not be reused when it is red, or any row of it is" in {
    judge(conclusion = "failure").mkString should include("not a green completed run")
    judge(failed = "convergence (spain)").mkString should include("`convergence (spain)` ended completed/failure there")
    judge(failed = "takes (spain)", suite = "takes").mkString should include("`takes (spain)` ended completed/failure there")
  }

  it should "not be reused when it ran part of the suite" in {
    val partial = judge(takesOnly = "true", ran = takesRows.filter(r => r.startsWith("takes (") || r.startsWith("takes-base")),
      suite = "takes")
    partial.mkString should include("takes-only: only the takes rows ran")
    partial.mkString should include("`takes-drift (poland)` did not run there")
  }

  "the rows main expects" should "be the leg's own expansion of main's matrix" in {
    // The judgement models the leg's `phase:` expression; a change to it must change the model with it.
    RepoFile.block(leg, "matrix") should include("phase: " + Seq("python3", Script, "phases-expression").!!.trim)
    // 51 since 2026-11-06: Germany's seed 581 on a third drift row (drift_seeds.py rows_of)
    // 57 since 2026-11-08: Spain's four order pass rows and two comparisons; split the same day, 36 convergence's, 21 takes'
    // 51 since 2026-12-03: one takes-drift row a country, replaying a rotating group of its seeds (drift_seeds.py), 15 takes'
    (rows ++ takesRows) should have size 51
    rows should have size 36
    rows should contain allOf ("order-independence-p01 (germany)", "order-independence-p12 (germany)",
      "order-independence-p01-pass0 (germany)", "order-independence-p12-pass2 (united-states)",
      "order-independence-p01 (poland)", "next-day (united-states)",
      "convergence (spain)", "order-independence-p01-pass0 (spain)", "order-independence-p12 (spain)")
    takesRows should contain allOf ("takes-drift (germany)", "takes (poland)", "takes-base (poland)", "takes-drift (poland)")
  }
}
