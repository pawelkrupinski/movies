package deploy

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/**
 * NOTHING SHIPS AFTER A RED ci: once a Main test row or the tier gates fail, main.yml builds and publishes nothing
 * (2026-10-22). Both images are built inside ci, in its `e2e (corpus)` row, under their SHA tags only (2026-11-01: the
 * worker's was a job of its own, `image-worker`); nothing ships either until ci and gates are green.
 *
 * Every job but `gates` (t=0), `kick-convergence` and the `old-ref-compile` row needs `ci`
 * and `gates`, directly or through a job that does, and carries no status function in its `if:`, so the implicit
 * `success()` skips it. `kick-convergence` is the deliberate exception: it needs `ci` (and the plan, `gates`) and runs when ci ends, red
 * or not (`!cancelled()`), so a red ci still dispatches convergence and its rows never take ci's runners
 * (KickConvergenceWiringSpec). The old-ref
 * compile (2026-11-21) is a test row that ships nothing: it needs `gates` alone (its plan) and no publish needs it, so a
 * red there is a gate red that holds no deploy.
 */
class MainAfterRedCiSpec extends AnyFlatSpec with Matchers {
  private lazy val jobs = RepoFile.jobs(RepoFile.read(".github/workflows/main.yml"))

  private val Unconditional = Set("ci", "gates", "kick-convergence", "old-ref-compile")

  private def needs(block: String): Set[String] =
    block.linesIterator.map(_.trim).collectFirst {
      case l if l.startsWith("needs:") =>
        l.stripPrefix("needs:").trim.stripPrefix("[").stripSuffix("]").split(",").map(_.trim).filter(_.nonEmpty).toSet
    }.getOrElse(Set.empty)

  private def jobIf(name: String): Seq[String] =
    RepoFile
      .withoutComments(jobs(name))
      .linesIterator
      .takeWhile(!_.trim.startsWith("steps:"))
      .map(_.trim)
      .filter(_.startsWith("if:"))
      .toSeq

  "every shipping job in main.yml" should "need both ci and gates" in {
    val shipping = jobs.keySet -- Unconditional
    shipping should contain allOf ("publish-web", "publish-worker")
    for name <- shipping do withClue(s"$name: ") {
      needs(jobs(name)) should contain allOf ("ci", "gates")
    }
  }

  it should "run only when every job it needs succeeded" in {
    for name <- jobs.keySet -- Unconditional do withClue(s"$name: ") {
      // The job's own `if:`, above its steps; a step's `if:` does not decide whether the job starts.
      for cond <- jobIf(name) do {
        cond should not include "always()"
        cond should not include "cancelled()"
        cond should not include "failure()"
      }
    }
  }

  "the old-ref compile" should "ship nothing and hold no publish: it needs the plan alone, and nothing needs it" in {
    needs(jobs("old-ref-compile")) shouldBe Set("gates")
    jobs.keySet.filter(n => needs(jobs(n)).contains("old-ref-compile")) shouldBe empty
  }

  "kick-convergence" should "not be skipped by a red ci" in {
    needs(jobs("kick-convergence")) shouldBe Set("ci", "gates")
    jobIf("kick-convergence") shouldBe Seq("if: ${{ !cancelled() && needs.gates.outputs.ship == 'true' }}")
  }
}
